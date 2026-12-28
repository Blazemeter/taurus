"""Phase 7b: the Slack notification (SKILL.md step 17). Best-effort, guarded, never fails the run."""
from prisma_graph.nodes import notify
from prisma_graph.state import Finding, GateResult, PrKind
from prisma_graph.tests.fakes import FakeHttp, FakeResponse
from prisma_graph.tests.helpers import FULL_ENV, make_deps
from prisma_graph.tests.test_deliver import counts, failed_gate, fix_state

SLACK = "https://slack.com/api/chat.postMessage"
JENKINS = {"BUILD_URL": "https://jenkins/job/graph/12/", "JOB_NAME": "graph", "BUILD_NUMBER": "12"}
SLACK_ENV = {**FULL_ENV, "SLACK_BOT_TOKEN": "xoxb-secret", "SLACK_SPARTA_CHANNEL_ID": "C1"}


def slack_http(body=None):
    return FakeHttp().on("POST", "^https://slack\\.com/api/chat\\.postMessage$",
                         FakeResponse(body=body or {"ok": True}))


def text(state, env=None):
    blocks, fallback = notify.slack_message(state, "Blazemeter/taurus", env or {})
    return blocks[0]["text"]["text"], fallback


def fix_pr(**kw):
    return fix_state(pr_number=77, pr_url="https://pr/77", pr_kind=PrKind.FIX, **kw)


# ---------------------------------------------------------------------------------- the message

def test_a_fix_pr_lists_the_landed_cves_by_package():
    body, fallback = text(fix_pr(), JENKINS)
    lines = body.splitlines()
    assert lines[0] == ":jenkins: <https://jenkins/job/graph/12/|graph #12>"
    assert "Prisma CVE fixes ready for review" in lines[1] and lines[1].endswith("<https://pr/77|taurus #77> · 1 CVEs fixed")
    assert lines[2] == "• *urllib3* 2.8.0 → 2.9.0" and lines[3].strip() == "◦ CVE-1"
    assert fallback.endswith("graph #12 (https://jenkins/job/graph/12/)")


def test_a_fix_the_scanner_still_flags_is_not_counted_as_fixed():
    still = Finding(cve_id="CVE-1", severity="high", package="urllib3", version="2.9.0", path="/p")
    body, _ = text(fix_pr(branch_findings=[still]))
    assert "0 CVEs fixed, 1 more installed at the fixed version but still flagged by the scanner" in body
    assert "CVE-1 (still flagged by the scanner)" in body


def test_dynamic_text_is_escaped():
    state = fix_pr()
    state.gate.fixes[0].target_version = "<13.0.0"
    body, _ = text(state)
    assert "2.8.0 → &lt;13.0.0" in body


def test_an_r_only_pr_never_says_ready_for_review():
    body, _ = text(fix_state(pr_number=5, pr_url="https://pr/5", pr_kind=PrKind.R_ONLY, gate=None,
                             counts=counts(r=4)))
    assert "ready for review" not in body
    assert body == ":memo: <https://pr/5|taurus #5> - Republish PR to clear 4 rebuild-clearable finding(s) - no code fix in it."


def test_the_failed_fix_route_names_the_unmerged_branch():
    body, _ = text(fix_state(pr_number=6, pr_kind=PrKind.NOTES_ONLY, gate=failed_gate(), counts=counts(r=0)))
    assert "Branch `CVE-fixes_2026-12-04` is pushed and UNMERGED; this PR carries the lesson only." in body
    assert "https://github.com/Blazemeter/taurus/pull/6" in body


def test_a_unit_test_rejection_is_said():
    body, _ = text(fix_state(pr_number=6, pr_kind=PrKind.NOTES_ONLY, gate=None, unit_test_reject=True))
    assert "failed the unit tests; this PR records why. No CVEs fixed." in body


def test_provisional_counts_are_labelled():
    state = fix_state(pr_number=5, pr_kind=PrKind.R_ONLY, gate=None, counts=counts(r=2))
    state.counts.provisional = True
    assert "(counts provisional - evidence pending)" in text(state)[0]


def test_no_pr_outside_jenkins_posts_nothing():
    assert notify.slack_message(fix_state(gate=None), "Blazemeter/taurus", {}) is None


def test_no_pr_on_jenkins_says_why():
    assert text(fix_state(gate=None, no_pr_note="the scan hung"), JENKINS)[0].endswith("\nthe scan hung")
    stopped = fix_state(gate=None, delivery=None, stop_reason="poll_scan failed: timeout")
    assert text(stopped, JENKINS)[0].endswith("the run stopped: poll_scan failed: timeout")
    blocked = fix_state(delivery=PrKind.FIX, delivery_error="create_pr failed: HTTP 422")
    assert "the fix PR was not opened: create_pr failed: HTTP 422" in text(blocked, JENKINS)[0]
    assert text(fix_state(gate=None, delivery=None), JENKINS)[0].endswith("No CVE fixes to report this run.")


# ---------------------------------------------------------------------------------- posting

def test_dry_run_prints_the_message_and_posts_nothing():
    http = slack_http()
    out = notify.notify_slack(fix_pr(), make_deps(env=SLACK_ENV, http=http), env=JENKINS)
    assert out["slack_note"] == "printed - dry-run: blocked slack"
    assert "Prisma CVE fixes ready for review" in out["log"][0] and not http.posted()


def test_not_configured_prints_the_message():
    out = notify.notify_slack(fix_pr(), make_deps(allow=("slack",)), env=JENKINS)
    assert out["slack_note"].startswith("printed - not configured (SLACK_BOT_TOKEN, SLACK_SPARTA_CHANNEL_ID")
    assert "taurus #77" in out["log"][0]


def test_an_allowed_post_goes_to_slack_with_the_token_in_the_header_only():
    http = slack_http()
    out = notify.notify_slack(fix_pr(), make_deps(env=SLACK_ENV, allow=("slack",), http=http), env=JENKINS)
    assert out["slack_note"] == "posted to C1" and http.posted() == [SLACK]
    sent = http.kwargs[-1]
    assert sent["headers"]["Authorization"] == "Bearer xoxb-secret"
    assert sent["json"]["channel"] == "C1" and sent["json"]["unfurl_links"] is False
    assert "xoxb-secret" not in str(sent["json"]) and "xoxb-secret" not in "\n".join(out["log"])


def test_a_refused_post_never_fails_the_run():
    http = slack_http({"ok": False, "error": "not_in_channel"})
    out = notify.notify_slack(fix_pr(), make_deps(env=SLACK_ENV, allow=("slack",), http=http), env=JENKINS)
    assert out["slack_note"].startswith("failed:") and "not_in_channel" in out["slack_note"]
    assert "stop_reason" not in out and "delivery_error" not in out


def test_an_http_error_is_never_retried():
    http = FakeHttp().on("POST", "slack", FakeResponse(status_code=503))
    out = notify.notify_slack(fix_pr(), make_deps(env=SLACK_ENV, allow=("slack",), http=http), env=JENKINS)
    assert out["slack_note"].startswith("failed:") and http.posted() == [SLACK]


def test_no_pr_outside_jenkins_is_skipped():
    out = notify.notify_slack(fix_state(gate=None), make_deps(env=SLACK_ENV, allow=("slack",)), env={})
    assert out["slack_note"] == "skipped (no PR was created, not a Jenkins run)"


def test_a_broken_state_never_fails_the_run():
    state = fix_pr(gate=GateResult(outcome="passed"))
    state.gate = None          # a fix PR without a gate result: the message cannot be built
    out = notify.notify_slack(state, make_deps(env=SLACK_ENV, allow=("slack",)), env=JENKINS)
    assert out["slack_note"].startswith("failed: the message could not be built")


# ---------------------------------------------------------------------------------- review fixes

def test_one_cve_in_two_copies_of_a_package_counts_once():
    state = fix_pr()
    state.findings.append(state.findings[0].model_copy(update={"path": "/q"}))
    second = state.gate.fixes[0].model_copy(update={"group": "g2"})
    state.gate.fixes.append(second)
    body, _ = text(state)
    assert "· 1 CVEs fixed" in body and body.count("*urllib3*") == 1 and body.count("CVE-1") == 1


def test_a_cve_with_an_open_copy_elsewhere_is_not_counted_as_fixed():
    state = fix_pr()
    open_copy = state.findings[0].model_copy(update={"package": "requests"})
    open_copy.classification = open_copy.classification.model_copy(update={"fixed": False})
    state.findings.append(open_copy)
    body, _ = text(state)
    assert "· 0 CVEs fixed" in body and "CVE-1" not in body


def test_a_dry_run_block_is_not_repeated():
    blocked = fix_state(delivery=PrKind.FIX, delivery_error="dry-run: blocked git_push; the fix PR was not opened")
    line = text(blocked, JENKINS)[0].splitlines()[-1]
    assert line == "dry-run: blocked git_push; the fix PR was not opened"


def test_an_unconfirmed_pushed_branch_is_named_without_a_pr():
    from prisma_graph.state import BranchBuild
    state = fix_state(gate=GateResult(outcome="inconclusive", reason="branch build UNSTABLE"), delivery=None,
                      branch_build=BranchBuild(number=9, result="UNSTABLE"), no_pr_note="the branch build was UNSTABLE")
    assert text(state, JENKINS)[0].endswith(
        "the branch build was UNSTABLE Branch `CVE-fixes_2026-12-04` is pushed and UNMERGED.")


def test_the_fallback_carries_the_provisional_label():
    state = fix_pr()
    state.counts.provisional = True
    assert text(state)[1].endswith("(counts provisional - evidence pending)")


def test_the_header_is_the_skills_locked_format_exactly():
    """SKILL.md step 17: "Prisma CVE fixes ready for review — taurus #<n> · <Y> CVEs fixed", the same in
    every Sparta Scan skill: no fixable count in it."""
    body, fallback = text(fix_pr())
    assert body.splitlines()[0] == ":hammer_and_wrench: *Prisma CVE fixes ready for review* — <https://pr/77|taurus #77> · 1 CVEs fixed"
    assert fallback == "Prisma CVE fixes ready for review — taurus #77 · 1 CVEs fixed"
    assert "fixable" not in body


def test_a_fix_pr_message_has_no_rebuild_clearable_line():
    """SKILL.md step 17: a fix PR's message is the header and the fixed CVEs only."""
    from prisma_graph.state import Label
    from prisma_graph.tests.test_deliver import finding
    state = fix_pr(findings=fix_state().findings + [finding("CVE-8", label=Label.REBUILD_CLEARABLE, pkg="libz")])
    body = text(state)[0]
    assert "Rebuild-clearable" not in body and "CVE-8" not in body and body.splitlines()[1].startswith("• *urllib3*")


def test_a_failed_recheck_reaches_the_slack_text():
    assert "(pre-PR re-check failed: first-pass counts)" in text(fix_pr(recheck="failed"))[0]
    r_only = fix_state(pr_number=5, pr_url="https://pr/5", pr_kind=PrKind.R_ONLY, gate=None, counts=counts(r=4),
                       recheck="failed")
    assert text(r_only)[0].endswith("no code fix in it. (pre-PR re-check failed: first-pass counts)")
