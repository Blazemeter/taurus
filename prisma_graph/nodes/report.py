"""End-of-run report. Grows with each phase; today it summarises acquisition."""
from __future__ import annotations

from collections import Counter

from prisma_graph.deps import Deps
from prisma_graph.state import RunState

SEVERITY_ORDER = ["critical", "high", "medium", "low"]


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
    if state.findings:
        sev = Counter(f.severity for f in state.findings)
        breakdown = ", ".join(f"{s} {sev[s]}" for s in SEVERITY_ORDER if sev[s])
        others = sum(n for s, n in sev.items() if s not in SEVERITY_ORDER)
        lines.append(f"report: freshness {state.freshness.value}, {len(state.findings)} findings "
                     f"(raw rows: {breakdown}{f', other {others}' if others else ''})")
    else:
        lines.append(f"report: freshness {state.freshness.value}, no findings loaded")
    if state.master_build:
        lines.append(f"report: image built by master #{state.master_build.number}, "
                     f"started {state.master_build.started_at.isoformat()}")
    for caveat in state.caveats:
        lines.append(f"report: CAVEAT - {caveat}")
    return {"log": lines}
