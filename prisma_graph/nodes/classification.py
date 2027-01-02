"""Classification step (SKILL.md steps 5-6): every finding gets a bucket, category,
fix type or label, and the evidence still pending. Deterministic - no lookups, no LLM."""
from __future__ import annotations

from prisma_graph.classify import classify, count
from prisma_graph.deps import Deps
from prisma_graph.state import RunState


def classify_findings(state: RunState, deps: Deps) -> dict:
    findings = [f.model_copy(update={"classification": classify(f)}) for f in state.findings]
    counts = count((f, f.classification) for f in findings)
    pending = sum(counts.pending.values())
    log = [f"classify_findings: {counts.raw_total} findings -> {counts.fixable} fixable CVEs (X), "
           f"{counts.not_actionable} not actionable (Z), {counts.unclassified} unclassified; "
           f"{pending} findings wait on evidence (phase 3)"]
    return {"findings": findings, "counts": counts, "log": log}
