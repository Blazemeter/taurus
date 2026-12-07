"""End-of-run report. Grows with each phase.

Follows SKILL.md step 5's reporting rule: lead with what taurus can act on
("fixable detected -> fixed"), never the raw total, which appears only as a
parenthetical with at least critical/high.
"""
from __future__ import annotations

from prisma_graph.classify import table_order
from prisma_graph.deps import Deps
from prisma_graph.state import Bucket, Label, Pending, RunState

Z_TEXT = {
    "jmeter-gatling": "JMeter/Gatling bundled jars (monitor only)",
    "k6-internal": "k6 binary internals",
    "jdk-later-major": "JDK fixes only in a later Java major",
    "distro-pip": "distro (apt) pip",
    "no-released-patch": "no released patch (open/needed/deferred)",
    "ubuntu-esm": "Ubuntu Pro ESM only",
    "dotnet-no-servicing": ".NET SDK rows with no servicing fix (manual)",
}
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
        tag = " (provisional - evidence pending)" if c.provisional else ""
        lines.append(f"report: Fixable in taurus, this run: {c.fixable} detected -> {c.fixed} fixed{tag}")
        if c.rebuild_clearable:
            lines.append(f"report: Rebuild-clearable: {c.rebuild_clearable} - no code change needed; "
                         "a republish of current master clears these")
        z = ", ".join(f"{Z_TEXT.get(k, k)} {v}" for k, v in c.z_breakdown.items())
        lines.append(f"report: Not actionable in this repo: {c.not_actionable} ({z})")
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
        for c in state.review:
            lines.append(f"report:   {c.id} [{c.severity}] {c.file}: {c.decision or '-'}"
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

    suppress = [f for f in state.findings if f.classification and "suppression candidate" in f.classification.note]
    if suppress:
        pkgs = sorted({f"{f.package} {f.version}" for f in suppress})
        lines.append(f"report: Prisma false positives (suppression candidates): {len(suppress)} rows on "
                     f"{', '.join(pkgs[:5])}{' ...' if len(pkgs) > 5 else ''}")

    for caveat in state.caveats:
        lines.append(f"report: CAVEAT - {caveat}")

    return {"log": lines}


def render_table(findings) -> list:
    """SKILL.md step 5's per-finding table, severity then CVSS order. Printed by the CLI
    (--table) from the final state; kept out of the checkpointed log."""
    lines = ["CVE ID | Severity | CVSS | Package Version | Fix Status | Fix Type"]
    for f, cl in table_order((f, f.classification) for f in findings):
        cvss = "" if f.cvss is None else f"{f.cvss:g}"
        lines.append(f"{f.cve_id} | {f.severity} | {cvss} | {f.package} {f.version} | "
                     f"{f.fix_status} | {_fix_type_column(cl)}")
    return lines
