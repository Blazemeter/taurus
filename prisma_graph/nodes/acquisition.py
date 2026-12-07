"""Scan acquisition (SKILL.md steps 1-4). Phase 0: stubs only.

Every node takes (state, deps) and returns the dict of state fields it changes.
Phase 1 replaces each stub with the real Jenkins / Docker Hub / registry calls.
"""
from __future__ import annotations

from prisma_graph.deps import Deps
from prisma_graph.state import RunState

NOT_IMPLEMENTED = "not implemented yet (phase 0 stub)"


def check_credentials(state: RunState, deps: Deps) -> dict:
    missing = deps.credentials.missing("jenkins_username", "jenkins_token", "github_token")
    if missing:
        return {"stop_reason": "missing credentials: " + ", ".join(missing),
                "log": ["check_credentials: missing " + ", ".join(missing)]}
    return {"log": ["check_credentials: OK"]}


def find_valid_scan(state: RunState, deps: Deps) -> dict:
    return {"log": ["find_valid_scan: " + NOT_IMPLEMENTED]}


def trigger_scan(state: RunState, deps: Deps) -> dict:
    return {"stop_reason": "trigger_scan " + NOT_IMPLEMENTED, "log": ["trigger_scan: " + NOT_IMPLEMENTED]}


def poll_scan(state: RunState, deps: Deps) -> dict:
    return {"stop_reason": "poll_scan " + NOT_IMPLEMENTED, "log": ["poll_scan: " + NOT_IMPLEMENTED]}


def fetch_scan(state: RunState, deps: Deps) -> dict:
    return {"log": ["fetch_scan: " + NOT_IMPLEMENTED]}


def freshness_gate(state: RunState, deps: Deps) -> dict:
    return {"log": ["freshness_gate: " + NOT_IMPLEMENTED]}


def identify_master_build(state: RunState, deps: Deps) -> dict:
    return {"log": ["identify_master_build: " + NOT_IMPLEMENTED]}
