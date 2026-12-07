"""End-of-run report. Grows with each phase; today it summarises acquisition."""
from __future__ import annotations

from prisma_graph.deps import Deps
from prisma_graph.state import RunState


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
    if state.scan:
        number = f"#{state.scan.build_number}" if state.scan.build_number else "(no build number yet)"
        lines.append(f"report: baseline scan {number} {state.scan.status.value} ({state.scan.image_url})")
    lines.append(f"report: freshness {state.freshness.value}, {len(state.findings)} findings")
    if state.master_build:
        lines.append(f"report: image built by master #{state.master_build.number}, "
                     f"started {state.master_build.started_at.isoformat()}")
    return {"log": lines}
