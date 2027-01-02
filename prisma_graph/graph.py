"""The prisma-taurus graph.

Nodes do the work; the routing functions below are the skill's branch points
("is there a valid scan?", "is the image fresh?") written as code, so the run
cannot skip or reorder them. Any node that sets `stop_reason` routes to `notify_slack` and
`report`, which always run last.
"""
from __future__ import annotations

import sys
import traceback
from functools import partial

from langgraph.checkpoint.memory import InMemorySaver
from langgraph.checkpoint.serde.jsonplus import JsonPlusSerializer
from langgraph.errors import GraphBubbleUp
from langgraph.graph import END, START, StateGraph

from prisma_graph import state as state_module
from prisma_graph.deps import Deps
from prisma_graph.guard import DryRunBlocked
from prisma_graph.nodes import (acquisition, classification, evidence, evidence_runtime, evidence_ubuntu, fixing, judge,
                                recheck, deliver, notify, plan, prune, report, review, verify)
from prisma_graph.state import Freshness, RunState, ScanStatus

REPORT = "report"
# every path to the report passes the Slack step first (best-effort, never stops the run)
NOTIFY = "notify_slack"


def _stopped(state: RunState) -> bool:
    return state.stop_reason is not None


def route_after_find_scan(state: RunState) -> str:
    if _stopped(state):
        return NOTIFY
    if state.scan and state.scan.status.in_progress:
        return "poll_scan"
    if state.scan_valid and state.scan and state.scan.status is ScanStatus.SUCCESS:
        return "fetch_scan"
    return "trigger_scan"


def route_after_freshness(state: RunState) -> str:
    if _stopped(state):
        return NOTIFY
    if state.freshness is Freshness.STALE:
        if state.rebaselined:
            # still stale after the digest re-scan: nothing trustworthy to classify
            return NOTIFY
        return "trigger_scan"   # re-scan by registry manifest digest (a re-baseline, not a retry)
    return "identify_master_build"


def _stop_on_error(name: str, fn):
    """Node boundary: an exception becomes a stop_reason, so the run still reaches `report`.

    A write the guard blocks (DryRunBlocked) is an expected stop, not a crash. Anything
    else also prints its traceback to stderr for debugging. LangGraph's own control-flow
    exceptions (interrupts) pass through untouched.
    """
    def run(state: RunState) -> dict:
        try:
            return fn(state)
        except GraphBubbleUp:
            raise
        except DryRunBlocked as exc:
            return {"stop_reason": str(exc), "log": [f"{name}: {exc}"]}
        except Exception as exc:  # noqa: BLE001 - the boundary is the point
            traceback.print_exc(file=sys.stderr)
            message = f"{name} failed: {type(exc).__name__}: {exc}"
            return {"stop_reason": message, "log": [message]}
    return run


def _metered(deps: Deps, fn):
    """Add the model tokens a node used to the run state (they must outlive the process: the
    Jenkins stages are separate processes, and a run can be resumed)."""
    def run(state: RunState) -> dict:
        before = deps.usage.snapshot()
        out = fn(state)
        used = deps.usage.since(before)
        if used and isinstance(out, dict):
            out = {**out, "usage": used}
        return out
    return run


def route_after_plan(state: RunState) -> str:
    if _stopped(state):
        return "pre_pr_recheck"
    return "prepare_branch" if fixing.has_plan(state) else "pre_pr_recheck"


def route_after_apply(state: RunState) -> str:
    if _stopped(state):
        return "pre_pr_recheck"
    return "unit_tests" if fixing.any_applied(state) else "pre_pr_recheck"


DELIVERY = {"write_lesson", "decide_delivery", "prepare_delivery", "commit_delivery", "push_delivery", "create_pr"}


def _delivery_error_on_error(name: str, fn):
    """Delivery steps run after a stop too (the failed-fix route), so their own failures (or a
    write dry-run blocks) go to `delivery_error`, leaving the run's stop_reason as it was."""
    def run(state: RunState) -> dict:
        try:
            return fn(state)
        except GraphBubbleUp:
            raise
        except DryRunBlocked as exc:
            return {"delivery_error": str(exc), "log": [f"{name}: {exc}"]}
        except Exception as exc:  # noqa: BLE001
            traceback.print_exc(file=sys.stderr)
            message = f"{name} failed: {type(exc).__name__}: {exc}"
            if name == "write_lesson":
                # a lost lesson is a caveat: the delivery (an R-only PR, say) still goes ahead
                return {"caveats": [message], "log": [message]}
            return {"delivery_error": message, "log": [message]}
    return run


def _delivery_next(target: str):
    def route(state: RunState) -> str:
        return NOTIFY if state.delivery_error else target
    return route


def _next_or_recount(target: str):
    def route(state: RunState) -> str:
        return "pre_pr_recheck" if _stopped(state) else target
    return route


def _next_or_report(target: str):
    def route(state: RunState) -> str:
        return NOTIFY if _stopped(state) else target
    return route


NODES = {
    "check_credentials": acquisition.check_credentials,
    "find_valid_scan": acquisition.find_valid_scan,
    "trigger_scan": acquisition.trigger_scan,
    "poll_scan": acquisition.poll_scan,
    "fetch_scan": acquisition.fetch_scan,
    "freshness_gate": acquisition.freshness_gate,
    "identify_master_build": acquisition.identify_master_build,
    "classify_findings": classification.classify_findings,
    "osv_recheck": evidence.osv_recheck,
    "ubuntu_feed_recheck": evidence_ubuntu.ubuntu_feed_recheck,
    "nodejs_upstream": evidence_runtime.nodejs_upstream,
    "dotnet_servicing": evidence_runtime.dotnet_servicing,
    "npm_python_evidence": evidence.npm_python_evidence,
    "os_r_gate": evidence_ubuntu.os_r_gate,
    "judge_rebuild": judge.judge_rebuild,
    "prune_check": prune.prune_check,
    "plan_fixes": plan.plan_fixes,
    "prepare_branch": fixing.prepare_branch,
    "apply_fixes": fixing.apply_fixes,
    "unit_tests": fixing.unit_tests,
    "coverage_gate": fixing.coverage_gate,
    "commit_fix": fixing.commit_fix,
    "review_fix": review.review_fix,
    "triage_review": review.triage_review,
    "apply_review": review.apply_review,
    "push_branch": review.push_branch,
    "trigger_branch_build": verify.trigger_branch_build,
    "wait_branch_build": verify.wait_branch_build,
    "branch_scan": verify.branch_scan,
    "decision_gate": verify.decision_gate,
    "pre_pr_recheck": recheck.pre_pr_recheck,
    "recount": evidence.recount,
    "write_lesson": deliver.write_lesson,
    "decide_delivery": deliver.decide_delivery,
    "prepare_delivery": deliver.prepare_delivery,
    "commit_delivery": deliver.commit_delivery,
    "push_delivery": deliver.push_delivery,
    "create_pr": deliver.create_pr,
    NOTIFY: notify.notify_slack,
    REPORT: report.report,
}


def build_graph(deps: Deps, checkpointer=None, stop_after=None, stop_before=None):
    """Compile the graph. `stop_after` names a node, or a list of nodes, to pause the run after
    (local testing, or the stage boundaries of the Jenkins job); a node the run never reaches is
    simply passed by."""
    stops = [stop_after] if isinstance(stop_after, str) else list(stop_after or [])
    befores = [stop_before] if isinstance(stop_before, str) else list(stop_before or [])
    for name in stops + befores:
        if name not in NODES:
            raise ValueError(f"unknown node '{name}'; choose one of: {', '.join(NODES)}")

    g = StateGraph(RunState)
    for name, fn in NODES.items():
        boundary = _delivery_error_on_error if name in DELIVERY else _stop_on_error
        g.add_node(name, _metered(deps, boundary(name, partial(fn, deps=deps))))

    g.add_edge(START, "check_credentials")
    g.add_conditional_edges("check_credentials", _next_or_report("find_valid_scan"),
                            ["find_valid_scan", NOTIFY])
    g.add_conditional_edges("find_valid_scan", route_after_find_scan,
                            ["poll_scan", "fetch_scan", "trigger_scan", NOTIFY])
    g.add_conditional_edges("trigger_scan", _next_or_report("poll_scan"), ["poll_scan", NOTIFY])
    g.add_conditional_edges("poll_scan", _next_or_report("fetch_scan"), ["fetch_scan", NOTIFY])
    g.add_conditional_edges("fetch_scan", _next_or_report("freshness_gate"), ["freshness_gate", NOTIFY])
    g.add_conditional_edges("freshness_gate", route_after_freshness,
                            ["trigger_scan", "identify_master_build", NOTIFY])
    g.add_conditional_edges("identify_master_build", _next_or_report("classify_findings"),
                            ["classify_findings", NOTIFY])
    # evidence: the re-checks that can promote a row to fixable run first, the gates that
    # gather the rebuild evidence for fixable rows run after them, then a model decides
    # rebuild-clearable or not, reading lessons_learned.md
    chain = ["classify_findings", "osv_recheck", "ubuntu_feed_recheck", "nodejs_upstream", "dotnet_servicing",
             "npm_python_evidence", "os_r_gate", "judge_rebuild", "prune_check", "plan_fixes"]
    for here, nxt in zip(chain, chain[1:]):
        g.add_conditional_edges(here, _next_or_report(nxt), [nxt, NOTIFY])

    # fixing (phase 4): only when the plan has something to apply; every exit goes through pre_pr_recheck and recount,
    # so the report's counts include what the fixing steps decided (rejected, not applied, ...)
    g.add_conditional_edges("plan_fixes", route_after_plan, ["prepare_branch", "pre_pr_recheck"])
    g.add_conditional_edges("prepare_branch", _next_or_recount("apply_fixes"), ["apply_fixes", "pre_pr_recheck"])
    g.add_conditional_edges("apply_fixes", route_after_apply, ["unit_tests", "pre_pr_recheck"])
    g.add_conditional_edges("unit_tests", _next_or_recount("coverage_gate"), ["coverage_gate", "pre_pr_recheck"])
    g.add_conditional_edges("coverage_gate", _next_or_recount("commit_fix"), ["commit_fix", "pre_pr_recheck"])
    g.add_conditional_edges("commit_fix", _next_or_recount("review_fix"), ["review_fix", "pre_pr_recheck"])
    # review and push (phase 5)
    g.add_conditional_edges("review_fix", _next_or_recount("triage_review"), ["triage_review", "pre_pr_recheck"])
    g.add_conditional_edges("triage_review", _next_or_recount("apply_review"), ["apply_review", "pre_pr_recheck"])
    g.add_conditional_edges("apply_review", _next_or_recount("push_branch"), ["push_branch", "pre_pr_recheck"])
    g.add_conditional_edges("push_branch", _next_or_recount("trigger_branch_build"), ["trigger_branch_build", "pre_pr_recheck"])
    # verification (phase 6): only after a real push; trigger and wait are separate steps so the
    # build number is checkpointed before the long wait
    g.add_conditional_edges("trigger_branch_build", _next_or_recount("wait_branch_build"),
                            ["wait_branch_build", "pre_pr_recheck"])
    g.add_conditional_edges("wait_branch_build", _next_or_recount("branch_scan"), ["branch_scan", "pre_pr_recheck"])
    g.add_conditional_edges("branch_scan", _next_or_recount("decision_gate"), ["decision_gate", "pre_pr_recheck"])
    g.add_conditional_edges("decision_gate", _next_or_recount("pre_pr_recheck"), ["pre_pr_recheck"])
    # delivery (phase 7): runs after recount on every path - a failed fix is delivered too
    # (the failed-fix route); each step stops the delivery on its own error, never the report
    g.add_edge("pre_pr_recheck", "recount")
    g.add_edge("recount", "write_lesson")
    g.add_edge("write_lesson", "decide_delivery")
    g.add_conditional_edges("decide_delivery", lambda s: "prepare_delivery" if deliver.has_delivery(s) else NOTIFY,
                            ["prepare_delivery", NOTIFY])
    for here, nxt in (("prepare_delivery", "commit_delivery"), ("commit_delivery", "push_delivery"),
                      ("push_delivery", "create_pr")):
        g.add_conditional_edges(here, _delivery_next(nxt), [nxt, NOTIFY])
    g.add_edge("create_pr", NOTIFY)
    g.add_edge(NOTIFY, REPORT)
    g.add_edge(REPORT, END)

    return g.compile(
        checkpointer=checkpointer if checkpointer is not None else InMemorySaver(serde=serializer()),
        interrupt_after=stops or None,
        interrupt_before=befores or None,
    )


def serializer() -> JsonPlusSerializer:
    """Checkpoint serializer that may rebuild only our own state types (explicit allowlist)."""
    allowed = [(state_module.__name__, name) for name, obj in vars(state_module).items()
               if isinstance(obj, type) and obj.__module__ == state_module.__name__]
    return JsonPlusSerializer(allowed_msgpack_modules=allowed)
