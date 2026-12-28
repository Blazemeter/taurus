"""End-of-run report. Grows with each phase.

Follows SKILL.md step 5's reporting rule: lead with what taurus can act on
("fixable detected -> fixed"), never the raw total, which appears only as a
parenthetical with at least critical/high.
"""
from __future__ import annotations

from prisma_graph.classify import table_order
from prisma_graph.deps import Deps
from prisma_graph import usage
from prisma_graph.nodes import prune
from prisma_graph.outcomes import (attempted_cves, blocked_rows, branch_copy, fixed_how, is_manual, not_landed_rows,
                                   outcome_by_cve, outcomes, reason_detail, reason_text, rebuild_how, rebuild_rows,
                                   scanned_build, scanner_key)
from prisma_graph.state import Bucket, Label, Pending, PrKind, RunState

PENDING_TEXT = {
    "r-gate": "rebuild-clearable gate (provenance + build-start date)",
    "npm-lockfile": "latest npm 11.x lockfile check",
    "dotnet-servicing": ".NET servicing release check",
    "ubuntu-feed": "Ubuntu CVE feed re-check",
    "osv": "OSV fixed-version lookup",
    "nodejs-upstream": "Node.js upstream release check (NodeSource)",
}


def _fix_type_column(c) -> str:
    """The step-5 table's Fix Type column."""
    if c is None:
        return "-"
    if c.bucket is Bucket.FIXABLE:
        if c.label is Label.REBUILD_CLEARABLE:
            return "rebuild-clearable"
        if c.scanner_lag:
            return "suppression candidate (fixed, scanner still flags it)"
        if c.scanner_no_fix:
            return "suppression candidate (Ubuntu fixed it, the scanner records no fix)"
        waiting = [p.value for p in c.pending if p in (Pending.R_GATE, Pending.NPM_LOCKFILE)]
        # not "auto-fix" until the rebuild-clearable / npm-lockfile evidence says a code change is needed
        return f"pending ({', '.join(waiting)})" if waiting else "auto-fix"
    if c.bucket is Bucket.UNCLASSIFIED:
        return "unclassified"
    if c.label is Label.JMETER_GATLING:
        return "jmeter-gatling (out of scope)"
    if c.label is Label.DOTNET_NO_SERVICING:
        return "manual"
    return "no fix available"


def report(state: RunState, deps: Deps) -> dict:
    if not deps.guard.dry_run:
        mode = "live run"
    elif deps.guard.allowed:
        mode = "dry-run, allowed: " + ", ".join(sorted(a.value for a in deps.guard.allowed))
    else:
        mode = "dry-run, all writes blocked"
    lines = [f"report: {mode}"]
    if state.stop_reason:
        lines.append(f"report: stopped early - {state.stop_reason}")
    if state.no_pr_note:
        lines.append(f"report: no_pr_note - {state.no_pr_note}")
    if state.scan:
        number = f"#{state.scan.build_number}" if state.scan.build_number else "(no build number yet)"
        lines.append(f"report: baseline scan {number} {state.scan.status.value} ({state.scan.image_url})"
                     + (" [re-baselined by digest]" if state.rebaselined else ""))
    lines.append(f"report: freshness {state.freshness.value}"
                 + ("" if state.findings else ", no findings loaded"))
    if state.master_build:
        lines.append(f"report: image built by master #{state.master_build.number}, "
                     f"started {state.master_build.started_at.isoformat()}")

    c = state.counts
    if c is not None:
        o = outcomes(state)
        lines += [f"report: {x}" for x in o.summary_lines()]
        lines.append(f"report: {o.not_fixable_line()}")
        lines += [f"report:   {n:4}  {why}" for why, n in o.not_fixable]
        if c.unclassified:
            lines.append(f"report: Unclassified (no rule matched, needs review): {c.unclassified}")
        sev = c.raw_by_severity
        lines.append(f"report: (raw scan rows, reconciliation only: {c.raw_total} "
                     f"[crit {sev.get('critical', 0)}, high {sev.get('high', 0)}])")
        if c.pending:
            waits = ", ".join(f"{PENDING_TEXT.get(k, k)} {v}" for k, v in c.pending.items())
            lines.append(f"report: findings waiting on evidence: {waits}")

    if state.fix_commit or state.applied:
        landed = [a for a in state.applied if a.outcome == "applied"]
        lines.append(f"report: fixes: {len(landed)} applied, {len(state.applied) - len(landed)} not applied"
                     + (f"; commit {state.fix_commit[:12]} on {state.fix_branch}" if state.fix_commit else ""))
    if state.review_note:
        lines.append(f"report: review: {state.review_note}")
        if state.review_summary:
            lines.append(f"report:   summary: {state.review_summary[:300]}")
        for c in state.review:
            lines.append(f"report:   {c.id} [{c.severity}] {c.file}{f':{c.line}' if c.line else ''}: {c.decision or '-'}"
                         + (f" - {c.outcome}" if c.outcome else "") + f" ({c.issue[:100]})")
    if state.fix_commit:
        lines.append("report: push: " + ("pushed" if state.pushed else "not pushed"))
    if state.branch_build and state.branch_build.number:
        lines.append(f"report: branch build: #{state.branch_build.number} {state.branch_build.result or '-'} "
                     f"({state.branch_build.image})")
    if state.gate:
        g = state.gate
        lines.append(f"report: decision gate: {g.outcome} - {g.reason}")
        for v in g.fixes:
            lines.append(f"report:   {v.verdict}: {v.package} {v.old_version} -> {v.target_version} "
                         f"({', '.join(v.cves)}): {v.reason}")
        for verdict, title in (("gate-failing", "NEW CVE"), ("drift", "drift"), ("moved", "moved, reported only")):
            items = g.new(verdict)
            for n in items[:10]:
                lines.append(f"report:   {title}: {n.cve} on {n.package} {n.version} - {n.cause}")
            if len(items) > 10:
                lines.append(f"report:   {title}: ... and {len(items) - 10} more")
        if g.aggregate:
            lines.append(f"report:   (raw scan, reconciliation only: {g.aggregate})")

    lines += [f"report: {x}" for x in out_of_scope(state.findings)]
    lines += [f"report: {x}" for x in manual_items(state.findings)]
    lines += [f"report: {x}" for x in prune.report_lines(state.prune_checks)]
    lines += [f"report: {x}" for x in usage.report_lines(state.usage, deps.config.prices)]
    lines += [f"report: {x}" for x in summary(state, deps)]

    for caveat in state.caveats:
        lines.append(f"report: CAVEAT - {caveat}")

    return {"log": lines}


SEV_ORDER = ["critical", "high", "medium", "low", "negligible"]
LIST_CAP = 40


def _distinct(findings, pred):
    """One row per (CVE, package), severity then CVE order."""
    seen, out = set(), []
    for f in findings:
        if f.classification and pred(f.classification) and (f.cve_id, f.package) not in seen:
            seen.add((f.cve_id, f.package))
            out.append(f)
    return sorted(out, key=lambda f: (SEV_ORDER.index(f.severity) if f.severity in SEV_ORDER else 9, f.cve_id))


def out_of_scope(findings) -> list:
    """SKILL.md step 18, first list: JMeter/Gatling, not fixed by policy. Counted per jar copy:
    the same CVE in two jars (Gatling's netty and a JMeter driver's) is two findings."""
    seen, rows = set(), []
    for f in findings:
        key = (f.cve_id, f.package, f.version, f.path)
        if f.classification and f.classification.label is Label.JMETER_GATLING and key not in seen:
            seen.add(key)
            rows.append(f)
    rows.sort(key=lambda f: (SEV_ORDER.index(f.severity) if f.severity in SEV_ORDER else 9, f.cve_id))
    if not rows:
        return []
    sev = {}
    for f in rows:
        sev[f.severity] = sev.get(f.severity, 0) + 1
    out = [f"JMETER / GATLING - NOT FIXED (out of scope, awareness only): {len(rows)} findings, "
           f"{len({f.cve_id for f in rows})} distinct CVE{'' if len({f.cve_id for f in rows}) == 1 else 's'} ("
           + ", ".join(f"{sev[s]} {s}" for s in SEV_ORDER if s in sev) + ")"]
    out += [f"  {f.cve_id}; {f.severity}; {f.package} {f.version}; {f.path}" for f in rows[:LIST_CAP]]
    if len(rows) > LIST_CAP:
        out.append(f"  ... and {len(rows) - LIST_CAP} more (full list: --table)")
    return out


WHAT_TO_DO = {
    "dotnet": ("bump the .NET SDK when a servicing release fixes it (re-check each run); otherwise a Prisma "
               "suppression is preferred when the binary is not vulnerable; a sed on the version string is a "
               "last resort only"),
    "suppression": ("the installed binary is not vulnerable: add a Prisma Cloud suppression with the "
                    "justification; never patch the version string"),
    # the image still runs the vulnerable version: suppressing now would hide a real CVE
    "scanner-no-fix": ("the image still runs the vulnerable version; Ubuntu's fix arrives with the next rebuild "
                       "of unstable (any merge to master). Suppress it in Prisma Cloud only once the image runs "
                       "the fixed version and Prisma still records no fix; never patch the version string"),
}


def manual_items(findings) -> list:
    """SKILL.md step 18, manual section: .NET rows no servicing SDK fixes, and the scanner's false
    positives (suppression candidates): Z rows, and fixable rows the rebuild installed at the fixed
    version that the scanner still flags (scanner_lag), and fixable rows the scanner records no fix for
    although Ubuntu released one (scanner_no_fix)."""
    rows = _distinct(findings, is_manual)
    if not rows:
        return []
    out = ["MANUAL INTERVENTION REQUIRED (not in any PR):"]
    for f in rows[:LIST_CAP]:
        c = f.classification
        kind = ("dotnet" if c.label is Label.DOTNET_NO_SERVICING else "scanner-no-fix" if c.scanner_no_fix
                else "suppression")
        why = scanner_key(f) or (c.label.value if c.label else "suppression candidate")
        cvss = "" if f.cvss is None else f"; CVSS {f.cvss:g}"
        out += [f"  {f.cve_id}; {f.severity}{cvss}; {f.package} {f.version}; {f.path}",
                f"    why manual: {why}" + (f" - {c.note[:200]}" if c.note else ""),
                f"    what to do: {WHAT_TO_DO[kind]}"]
    if len(rows) > LIST_CAP:
        out.append(f"  ... and {len(rows) - LIST_CAP} more")
    return out


def _by_cve(verdicts, keep) -> list:
    """(CVE, package, target, old versions) once per CVE and package: one edit can cover several copies."""
    grouped = {}
    for v in verdicts:
        for cve in v.cves:
            if keep(cve):
                grouped.setdefault((cve, v.package, v.target_version), set()).add(v.old_version)
    return [(cve, pkg, target, ", ".join(sorted(olds))) for (cve, pkg, target), olds in grouped.items()]


def _fixed_lines(state: RunState) -> list:
    """SKILL.md step 19's Fixed list: this run's changes, verified gone, and only when the decision
    gate passed (a CVE with another copy still open is not fixed). On a failed gate the fixes that
    landed in the rejected branch were attempted and ship in no PR."""
    g = state.gate
    if g is None or g.outcome not in ("passed", "failed") or not g.of("landed"):
        return []
    if g.outcome == "failed":
        b = state.branch_build
        where = f"the rejected branch build #{b.number}" if b and b.number else "the rejected branch"
        return (["  Fixed: none - the decision gate failed, so no fix ships",
                 f"  Attempted, did not ship (landed in {where}, not in any PR):"]
                + [f"    {cve}: {pkg} {olds} -> {target}" for cve, pkg, target, olds in _by_cve(g.of("landed"),
                                                                                              lambda cve: True)])
    fixed = {cve for cve, key in outcome_by_cve(state).items() if key == "fixed"}
    out = []
    for cve, pkg, target, olds in _by_cve(g.of("landed"), lambda cve: cve in fixed):
        rows = [f for f in state.findings if f.cve_id == cve and f.package == pkg]
        row = next((f for f in rows if branch_copy(state, f)), rows[0] if rows else None)
        out.append(f"    {cve}: {pkg} {olds} -> {target}" + (f": {fixed_how(state, row)}" if row else ""))
    return ["  Fixed (in PR, old version gone in the branch scan):"] + out if out else []


def summary(state: RunState, deps: Deps) -> list:
    """SKILL.md step 19. Jira is not part of the graph: it says so."""
    c = state.counts
    if c is None:
        return []
    o = outcomes(state)
    out = ["SUMMARY"] + [f"  {x}" for x in o.summary_lines()]
    b = state.branch_build
    if b and b.number:
        out.append(f"  Branch image scan (taurus-branch-builder #{b.number}): build {b.result or '-'}")
    elif state.delivery in (PrKind.R_ONLY, PrKind.NOTES_ONLY):
        out.append("  Branch image scan: none - no code change to verify")
    lesson = state.lesson
    if lesson and lesson.kind == "lesson" and not (lesson.applied and state.pr_number):
        # not delivered (a failed commit, push or notes-only PR, or a dry run): the full text goes to
        # the console, the only place it then survives (SKILL.md step 15)
        out.append(f"  Lesson recorded: {lesson.summary} (NOT delivered - its full text for "
                   "prisma_graph/lessons_learned.md follows)")
        out.append(f"    section: {lesson.heading or '(new)'}")
        if lesson.old_text:
            out += ["    replaces:"] + [f"      {line}" for line in lesson.old_text.rstrip().splitlines()]
        out += ["    text:"] + [f"      {line}" for line in lesson.new_text.rstrip().splitlines()]
    else:
        out.append("  Lesson recorded: " + (lesson.summary if lesson and lesson.kind == "lesson" else "none this run"))
    if lesson and lesson.kind == "process":
        out.append(f"  Code change needed (not a notes entry): {lesson.summary}")
        if lesson.new_text:
            out.append(f"    what to change: {' '.join(lesson.new_text.split())[:400]}")
    pr = (f"PR #{state.pr_number} {state.delivery.value} {state.pr_url}" if state.pr_number
          else f"no PR ({state.delivery_reason or state.no_pr_note or state.stop_reason or 'not reached'})")
    if state.delivery and not state.pr_number:
        pr = f"{state.delivery.value} PR not opened ({state.delivery_error or 'not reached'})"
    out.append(f"  Jira: not part of the graph yet; {pr}")
    out += _fixed_lines(state)
    outcome = outcome_by_cve(state)
    # only the CVEs the R count holds: a CVE with another copy still open is not cleared by a rebuild
    rebuilt = [f for f in rebuild_rows(state) if outcome.get(f.cve_id) == "rebuild"]
    if rebuilt:
        out.append("  Rebuild-clearable (no code change):")
        out += [f"    {f.cve_id}: {f.package} {f.version} -> {', '.join(f.classification.fixed_versions) or '-'}: "
                f"{rebuild_how(state, f)}" for f in rebuilt]
    tried = set(attempted_cves(state))
    missed = [f for f in not_landed_rows(state) if f.cve_id not in tried]      # listed as attempted above
    if missed:
        out.append("  Fixable now but did NOT land:")
        for f in missed[:LIST_CAP]:
            out.append(f"    {f.cve_id}: {f.package} - "
                       f"{f.classification.label.value if f.classification.label else 'unlabelled'}")
            detail = reason_detail(f)
            if detail:                              # SKILL.md step 19: label, then a one-line detail
                out.append(f"      {detail[:220]}")
        if len(missed) > LIST_CAP:
            out.append(f"    ... and {len(missed) - LIST_CAP} more")
    blocked = blocked_rows(state)
    if blocked:
        # per package: why it is not fixable now, and what would lift it (the plan step's reason)
        by_pkg = {}
        for f, label in blocked:
            by_pkg.setdefault((f.package, label), []).append(f)
        out.append(f"  Not fixable now - a fix exists but is blocked ({len({f.cve_id for f, _ in blocked})} CVEs):")
        for (pkg, label), rows in sorted(by_pkg.items(), key=lambda kv: (kv[0][1], kv[0][0])):
            why = rows[0].classification.note.rsplit("plan: ", 1)[-1] if "plan: " in rows[0].classification.note \
                else reason_text(label)
            out.append(f"    {pkg} ({len(rows)} CVE{'s' if len(rows) > 1 else ''}, {label}): {why[:220]}")
    # per copy, as the JMeter / Gatling list counts (the same CVE in two jars is two findings)
    crit = {(f.cve_id, f.package, f.version, f.path): f for f in state.findings if f.classification
            and f.classification.bucket is Bucket.NOT_ACTIONABLE and f.severity == "critical"}.values()
    crit_labels = sorted({f.classification.label.value for f in crit if f.classification.label})
    out.append(f"  Not fixable in this repo: {c.not_actionable} (monitor only); criticals this run: "
               + (f"{len(crit)} finding{'' if len(crit) == 1 else 's'} ({', '.join(crit_labels)})" if crit else "none"))
    out.append(f"  Slack: {state.slack_note or 'not reached'}")
    if state.republish_note:
        out.append(f"  Republish: {state.republish_note}")
    steps = []
    if state.delivery is PrKind.FIX and state.pr_number:
        total = (f"; total change: {len(state.findings)} -> {len(state.branch_findings)} scan rows"
                 if scanned_build(state) else "")
        steps.append(f"Review and merge PR #{state.pr_number} (fixed versions verified gone in branch scan "
                     f"#{b.number}{total})")
    elif state.delivery is PrKind.R_ONLY and state.pr_number:
        steps.append(f"Merge PR #{state.pr_number}: it republishes unstable, which is expected to clear "
                     f"the {c.rebuild_clearable} rebuild-clearable findings")
    elif state.delivery is PrKind.NOTES_ONLY and state.pr_number:
        steps.append(f"Merging PR #{state.pr_number} records the lesson; it fixes nothing and clears nothing")
    if state.pr_number:
        steps.append("After a merge, re-run the scan to confirm the unstable image")
    if missed or any(f.classification and f.classification.label is Label.DOTNET_NO_SERVICING for f in state.findings):
        steps.append("Address the manual-intervention items and the fixable ones that did not land")
    no_fix_pr = state.gate and state.gate.outcome == "failed" and state.fix_branch
    if steps or no_fix_pr:
        out.append("  Next steps:")
        if no_fix_pr:
            out.append(f"    -  No fix PR: the fix branch {state.fix_branch} stays pushed and unmerged for a human"
                       + (" (the PR below carries the lesson and does not supersede it)"
                          if state.pr_number and (state.delivery is PrKind.NOTES_ONLY or state.lesson) else ""))
        out += [f"    {i}. {step}" for i, step in enumerate(steps, 1)]
    return out


def render_table(findings) -> list:
    """SKILL.md step 5's per-finding table, severity then CVSS order. Printed by the CLI
    (--table) from the final state; kept out of the checkpointed log."""
    lines = ["CVE ID | Severity | CVSS | Package Version | Fix Status | Fix Type"]
    for f, cl in table_order((f, f.classification) for f in findings):
        cvss = "" if f.cvss is None else f"{f.cvss:g}"
        lines.append(f"{f.cve_id} | {f.severity} | {cvss} | {f.package} {f.version} | "
                     f"{f.fix_status} | {_fix_type_column(cl)}")
    return lines
