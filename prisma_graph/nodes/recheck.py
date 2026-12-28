"""SKILL.md step 15's pre-PR re-check: before any count is published, repeat the lookups that
could prove a not-actionable row wrong (the evidence phase ran before the fix, the branch build
and its wait; a feed can publish a fix in between - build #7 published wrong .NET counts this way).

The rows re-checked are the not-actionable ones whose verdict came from a lookup (the Ubuntu
feed, OSV, the Node.js upstream releases, the .NET servicing releases), not from policy
(JMeter/Gatling, k6, distro pip, a later JDK major). Each is classified afresh and run through
the same evidence steps as the first pass (the Ubuntu feed reuses only answers from the last
30 minutes, `ubuntu_feed_recheck_max_age_s`), and the same
model rebuild decision (nodes/judge.py, reading lessons_learned.md). A row the
lookups still leave not-actionable keeps its first classification. A row now fixable:
- rebuild-clearable (the category-4 gate ran on it) -> R: merging this run's PR clears it;
- anything else -> X - Y with the label `pre-pr-recheck` (found fixable here, not in this PR),
  unless the evidence gave it another blocking reason.
Either way the first pass got the row wrong: it goes to write_lesson (`recheck_misclassified`),
which records a classification trap and declines timing (a fix published in between).
"""
from __future__ import annotations

from typing import List

from prisma_graph.classify import classify
from prisma_graph.deps import Deps
from prisma_graph.nodes import evidence, evidence_runtime, evidence_ubuntu, judge
from prisma_graph.outcomes import branch_copy, scanned_build
from prisma_graph.state import Bucket, Finding, Label, Pending, RunState

LOOKUPS = {Pending.UBUNTU_FEED, Pending.OSV, Pending.NODEJS_UPSTREAM, Pending.DOTNET_SERVICING}
STEPS = (evidence.osv_recheck, evidence_ubuntu.ubuntu_feed_recheck, evidence_runtime.nodejs_upstream,
         evidence_runtime.dotnet_servicing, evidence.npm_python_evidence, evidence_ubuntu.os_r_gate)
NOTE = "found fixable at the pre-PR re-check, not in this PR"


def _candidate(f: Finding) -> bool:
    c = f.classification
    return c is not None and c.bucket is Bucket.NOT_ACTIONABLE and bool(LOOKUPS & set(classify(f).pending))


def pre_pr_recheck(state: RunState, deps: Deps) -> dict:
    """A failure here is a caveat, never a stop: the re-check only double-checks counts, and the
    run's own stop reason (e.g. a failed gate) must not be replaced by it."""
    try:
        return {**_recheck(state, deps), "recheck": "done"}
    except Exception as exc:  # noqa: BLE001
        msg = f"pre-PR re-check failed ({type(exc).__name__}: {str(exc)[:200]}); the first-pass counts stand"
        return {"caveats": [msg], "recheck": "failed", "log": [f"pre_pr_recheck: {msg}"]}


def _first_pass_words(caveat: str) -> str:
    return "pre-PR re-check: " + caveat.replace(
        "their rows are counted as Prisma reports them and are INCONCLUSIVE, not proven unfixable",
        "their first-pass verdict stands")


def _recheck(state: RunState, deps: Deps) -> dict:
    picked = [i for i, f in enumerate(state.findings) if _candidate(f)]
    if not picked:
        return {"log": ["pre_pr_recheck: nothing to re-check"]}
    chosen = set(picked)
    work_rows = []
    for i, f in enumerate(state.findings):
        if i in chosen:     # asked afresh; the first pass's evidence is kept in front of the new
            first = f.classification.evidence
            f = f.model_copy(update={"classification": classify(f).model_copy(update={"evidence": list(first)})})
        else:               # only the picked rows wait on a lookup, so the steps touch nothing else
            f = _no_pending(f)
        work_rows.append(f)
    work = state.model_copy(update={"findings": work_rows})
    caveats: List[str] = []
    for step in STEPS:
        out = step(work, deps, recheck=True) if step is evidence_ubuntu.ubuntu_feed_recheck else step(work, deps)
        caveats += [_first_pass_words(c) for c in out.get("caveats", [])]
        if "findings" in out:
            work = work.model_copy(update={"findings": out["findings"]})
    # the rebuild decision is the model's here too, with lessons_learned.md (only the re-checked rows)
    judged, judge_log, judge_caveats = judge.judge(work.findings, deps, state.master_build, only=chosen)
    work = work.model_copy(update={"findings": judged})
    caveats += ["pre-PR re-check: " + c for c in judge_caveats]
    build = scanned_build(state)
    result, now_r, now_x, held, no_fix = list(state.findings), [], [], [], []
    wrong: dict = {}
    for i in picked:
        f = work.findings[i]
        c = f.classification
        if c.bucket is not Bucket.FIXABLE:
            continue                                   # still not actionable: the first verdict stands
        if not c.scanner_no_fix:                       # a first-pass not-actionable row now fixable
            _misclassified(wrong, state.findings[i], f)
        still = branch_copy(state, f) if build else None
        if c.label is Label.REBUILD_CLEARABLE and still is not None and still.version == f.version:
            # the branch build was a rebuild and still had the old version: R is not proven (the fix
            # may be newer than that build); never publish it as cleared by merging
            c = c.model_copy(update={"label": Label.INCONCLUSIVE, "note": (
                f"{NOTE}; branch build #{build} still installed {still.version}, so a rebuild clearing it is "
                f"not proven; {c.note}").rstrip("; ")})
            held.append(f.package)
        elif c.label is Label.REBUILD_CLEARABLE:
            now_r.append(f.package)
        elif c.scanner_no_fix:
            # Ubuntu fixed it, the scanner records no fix: a suppression candidate, not work for any PR
            c = c.model_copy(update={"note": f"{NOTE}; {c.note}".rstrip("; ")})
            no_fix.append(f.package)
        else:
            c = c.model_copy(update={"label": c.label or Label.PRE_PR_RECHECK, "pending": [],
                                     "note": f"{NOTE}; {c.note}".rstrip("; ")})
            now_x.append(f.package)
        result[i] = f.model_copy(update={"classification": c})
    log = (f"pre_pr_recheck: {len({state.findings[i].cve_id for i in picked})} CVEs re-checked; "
           f"{len(now_r)} rows now rebuild-clearable" + (f" ({', '.join(sorted(set(now_r)))})" if now_r else "")
           + f", {len(now_x)} rows now fixable but not in this PR"
           + (f" ({', '.join(sorted(set(now_x)))})" if now_x else "")
           + (f", {len(held)} held back: the branch scan still shows the old version "
              f"({', '.join(sorted(set(held)))})" if held else "")
           + (f", {len(no_fix)} fixed by Ubuntu but with no fix in Prisma's record, suppression candidates "
              f"({', '.join(sorted(set(no_fix)))})" if no_fix else ""))
    return {"findings": result, "caveats": caveats,
            "recheck_misclassified": [f"{pkg} {ver} ({', '.join(sorted(v['cves']))}): {v['text']}"
                                      for (pkg, ver), v in wrong.items()],
            "log": [f"pre_pr_recheck: {line}" for line in judge_log if "no row has" not in line] + [log]}


def _misclassified(wrong: dict, first: Finding, now: Finding) -> None:
    """One entry per package and version: what the first pass concluded and what the re-check's
    own lookups showed, so write_lesson can tell a classification trap from timing."""
    key = (first.package, first.version)
    if key in wrong:
        wrong[key]["cves"].add(first.cve_id)
        return
    c0, c = first.classification, now.classification
    was = c0.label.value if c0.label else f"category {c0.category}"
    seen = "; ".join(e.detail for e in c.evidence[len(c0.evidence):] if e.detail) or c.note
    wrong[key] = {"cves": {first.cve_id}, "text": (
        f"first pass: not actionable ({was}{': ' + c0.note if c0.note else ''}); "
        f"re-check: {c.label.value if c.label else 'fixable'} - {seen}")[:600]}


def _no_pending(f: Finding) -> Finding:
    c = f.classification
    if c is None or not c.pending:
        return f
    return f.model_copy(update={"classification": c.model_copy(update={"pending": []})})
