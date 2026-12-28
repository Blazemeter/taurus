"""Phase 7b: the Slack notification (SKILL.md step 17). Best-effort: it never stops or fails the run.

One message per run, to the team channel, in the shared "Sparta Scan" format:
- a fix PR: the CVEs that landed, grouped by package, under "Prisma CVE fixes ready for review",
  with SKILL.md step 19's headline "<X> fixable -> <Y> fixed" (distinct CVEs) and, when there are
  any, the rebuild-clearable count on its own line. Y is what the branch scan shows gone; a CVE
  installed at the fixed version that the scanner still flags is said as such, never counted as fixed;
- an R-only or notes-only PR: one line naming the PR and what it is (never "ready for review",
  which would announce 0 CVEs fixed); on the failed-fix route, the unmerged fix branch is named;
- counts the pre-PR re-check did not verify (it failed, or never ran) are labelled as such;
- no PR: on Jenkins (BUILD_URL set) one line saying why (`no_pr_note`, a delivery error, the
  stop reason, or nothing to fix), so a scheduled run is never silent; outside Jenkins, nothing.

Posting goes through the write guard (`slack`). Blocked by dry-run, or without SLACK_BOT_TOKEN /
SLACK_SPARTA_CHANNEL_ID, the message is printed in the run log instead.
"""
from __future__ import annotations

import json
import os
from typing import Dict, List, Mapping, Optional, Tuple

from prisma_graph.deps import Deps
from prisma_graph.guard import DryRunBlocked, is_dry_run_block
from prisma_graph.nodes.evidence import _err
from prisma_graph.outcomes import _fixable_by_cve, branch_copy, outcome_by_cve, outcomes, recheck_label, scanned_build
from prisma_graph.state import PrKind, RunState


def esc(s) -> str:
    """Escape Slack mrkdwn metacharacters in dynamic text (not in the <url|text> links built here)."""
    return str(s).replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")


def _n(count: int, word: str) -> str:
    return f"{count} {word}" + ("" if count == 1 else "s")


def _build(env: Mapping[str, str]) -> Tuple[Optional[str], Optional[str]]:
    """(mrkdwn line, plain text) for the Jenkins build, or (None, None) outside Jenkins."""
    url = env.get("BUILD_URL")
    if not url:
        return None, None
    job, number = env.get("JOB_NAME", "job"), env.get("BUILD_NUMBER", "?")
    return f":jenkins: <{url}|{esc(job)} #{number}>", f"{job} #{number} ({url})"


def _fixed_groups(state: RunState) -> List[Tuple[str, str, List[Tuple[str, bool]]]]:
    """(package, "old → new", [(CVE, still flagged by the branch scan?)]) per landed bump, with only
    the CVEs outcomes.py counts as fixed (every fixable copy fixed), each listed once. Flagged as in
    outcomes(): the branch scan still flags some copy of the CVE."""
    scanned = scanned_build(state) is not None
    fixed = {cve for cve, key in outcome_by_cve(state).items() if key == "fixed"}
    rows_of = _fixable_by_cve(state)
    groups: Dict[Tuple[str, str], List[Tuple[str, bool]]] = {}
    olds: Dict[Tuple[str, str], set] = {}
    seen = set()
    for v in state.gate.of("landed"):
        # one edit covering several copies: one group, its old versions joined
        cves = groups.setdefault((v.package, v.target_version), [])
        olds.setdefault((v.package, v.target_version), set()).add(v.old_version)
        for cve in v.cves:
            if cve in fixed and cve not in seen:
                seen.add(cve)
                cves.append((cve, scanned and any(branch_copy(state, f) for f in rows_of.get(cve, []))))
    return [(pkg, f"{', '.join(sorted(olds[(pkg, to)]))} → {to}", cves) for (pkg, to), cves in groups.items() if cves]


def _unmerged_branch(state: RunState) -> str:
    """The pushed fix branch the branch build and scan judged and did not pass, else ''."""
    if state.gate and state.gate.outcome != "passed" and state.fix_branch and state.branch_build:
        return f"Branch `{esc(state.fix_branch)}` is pushed and UNMERGED."
    return ""


def _no_pr_note(state: RunState) -> str:
    note = esc(_why_no_pr(state))           # dynamic text; the branch part is escaped already
    branch = _unmerged_branch(state)
    return f"{note} {branch}" if branch else note


def _why_no_pr(state: RunState) -> str:
    if state.no_pr_note:
        return state.no_pr_note
    if state.delivery and state.delivery_error:
        if is_dry_run_block(state.delivery_error):
            return state.delivery_error          # already says which PR was not opened
        return f"the {state.delivery.value} PR was not opened: {state.delivery_error}"
    if state.stop_reason:
        return f"the run stopped: {state.stop_reason}"
    if any(a.outcome == "applied" for a in state.applied):
        return "Fixes were attempted but the branch scan did not confirm them - no PR created."
    return "No CVE fixes to report this run."


def _no_fix_pr_note(state: RunState, r_count: int) -> str:
    if _unmerged_branch(state):
        return ("Fixes were attempted and the branch scan did not confirm the fixes. "
                f"Branch `{esc(state.fix_branch)}` is pushed and UNMERGED; this PR carries the lesson only"
                + (f", and clears {r_count} rebuild-clearable finding(s) on merge." if r_count else "."))
    if state.pr_kind is PrKind.R_ONLY:
        if state.unit_test_reject:
            return (f"A fix was attempted and failed the unit tests; this PR records why, and clears {r_count} "
                    "rebuild-clearable finding(s) on merge.")
        return f"Republish PR to clear {r_count} rebuild-clearable finding(s) - no code fix in it."
    if state.unit_test_reject:
        return "A fix was attempted and failed the unit tests; this PR records why. No CVEs fixed."
    return "Notes-only PR - records a lesson in lessons_learned.md. No CVEs fixed, nothing cleared."


def slack_message(state: RunState, repo: str, env: Mapping[str, str]) -> Optional[Tuple[List[dict], str]]:
    """(blocks, fallback text), or None when there is nothing to post (no PR, outside Jenkins)."""
    build_line, build_text = _build(env)
    provisional = " (counts provisional - evidence pending)" if state.counts and state.counts.provisional else ""
    if state.counts and recheck_label(state):
        provisional += f" ({recheck_label(state)})"
    if not state.pr_number:
        if not build_line:
            return None
        note = _no_pr_note(state)
        return ([{"type": "section", "text": {"type": "mrkdwn", "text": f"{build_line}\n{note}"}}],
                f"Prisma CVE scan completed - {note} - {build_text}")

    pr_url = state.pr_url or f"https://github.com/{repo}/pull/{state.pr_number}"
    lines = [build_line] if build_line else []
    if state.pr_kind is not PrKind.FIX:
        r_count = state.counts.rebuild_clearable if state.counts else 0
        note = _no_fix_pr_note(state, r_count) + provisional
        lines.append(f":memo: <{pr_url}|taurus #{state.pr_number}> - {note}")
        fallback = f"Prisma CVE scan - taurus #{state.pr_number} - {note}"
    else:
        groups = _fixed_groups(state)
        o = outcomes(state)
        flagged = o.fixed_flagged if o else 0
        gone = (o.fixed if o else 0) - flagged         # Y: the summary headline's numbers
        count = (f"{o.fixable if o else 0} fixable -> {_n(gone, 'CVE')} fixed"
                 + (f", {flagged} more installed at the fixed version but still flagged by the scanner"
                    if flagged else ""))
        lines.append(f":hammer_and_wrench: *Prisma CVE fixes ready for review* — "
                     f"<{pr_url}|taurus #{state.pr_number}> · {count}{provisional}")
        rebuild = o.rebuild if o else 0              # the same R as the R-only PR decision (classify.count)
        if rebuild:
            lines.append(f"Rebuild-clearable: {rebuild} - no code change; merging republishes unstable, which is "
                         "expected to clear " + ("it" if rebuild == 1 else "them"))
        for pkg, bump, cs in groups:
            lines.append(f"• *{esc(pkg)}* {esc(bump)}")
            lines += [f"        ◦ {esc(c)}" + (" (still flagged by the scanner)" if f else "") for c, f in cs]
        fallback = f"Prisma CVE fixes ready for review — taurus #{state.pr_number} · {count}{provisional}"
    if build_text:
        fallback += f" - {build_text}"
    return [{"type": "section", "text": {"type": "mrkdwn", "text": "\n".join(lines)}}], fallback


def notify_slack(state: RunState, deps: Deps, env: Optional[Mapping[str, str]] = None) -> dict:
    env = os.environ if env is None else env
    try:
        message = slack_message(state, deps.config.github.repo, env)
    except Exception as exc:  # noqa: BLE001 - SKILL.md step 17: never fails the run
        note = f"failed: the message could not be built ({_err(exc)})"
        return {"slack_note": note, "log": [f"notify_slack: {note}"]}
    if message is None:
        note = "skipped (no PR was created, not a Jenkins run)"
        return {"slack_note": note, "log": [f"notify_slack: {note}"]}
    blocks, fallback = message
    shown = json.dumps({"text": fallback, "blocks": blocks}, indent=2, ensure_ascii=False)
    missing = deps.credentials.missing("slack_bot_token", "slack_channel_id")
    if missing:
        note = f"printed - not configured ({', '.join(missing)} not set)"
        return {"slack_note": note, "log": [f"notify_slack: {note}; message that would have been sent:\n{shown}"]}
    try:
        deps.slack.post(blocks, fallback)
    except DryRunBlocked as exc:
        note = f"printed - {exc}"
        return {"slack_note": note, "log": [f"notify_slack: {note}; message that would have been sent:\n{shown}"]}
    except Exception as exc:  # noqa: BLE001 - best-effort
        note = f"failed: {_err(exc)} (continuing)"
        return {"slack_note": note, "log": [f"notify_slack: {note}"]}
    channel = deps.credentials.slack_channel_id
    return {"slack_note": f"posted to {channel}", "log": [f"notify_slack: posted to {channel}:\n{shown}"]}
