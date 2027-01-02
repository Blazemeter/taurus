"""Comparison mode (`run --compare`): the graph runs after the skill in the same Jenkins build, so
both runs' branches and PRs can be looked at side by side. Everything the graph pushes or opens
is kept apart from the skill's and marked not for merging: its own branch prefix, a
"[graph]" title, a draft PR (a normal PR if the draft fails), and the DO NOT MERGE label."""
from __future__ import annotations

SUFFIX = "-graph"              # CVE-fixes -> CVE-fixes-graph_YYYY-MM-DD
TITLE_PREFIX = "[graph] "
LABEL = "DO NOT MERGE"
BODY_NOTE = ("Comparison run of the prisma_graph pipeline, next to the skill's PR from the same scan. "
             "Not for merging: close it and delete its branch after the comparison.")


def prefix(base: str, compare: bool) -> str:
    return base + SUFFIX if compare else base
