"""Phase 5: review, triage, applying accepted comments, and the push (SKILL.md steps 12-13)."""
import subprocess

import pytest
from langchain_core.messages import AIMessage

from prisma_graph.nodes import fixing, review
from prisma_graph.state import AppliedFix, FixType, PlannedFix, Recipe, ReviewComment, RunState
from prisma_graph.tests.fakes import FIXTURES, FakeLLM, Shell, git_repo
from prisma_graph.tests.helpers import make_deps

REPO_FILES = {rel: (FIXTURES / "repo" / rel).read_text()
              for rel in ("Dockerfile", "requirements.txt", "bzt/modules/services.py", "bzt/modules/javascript.py")}
TESTS_OK = {"python3 -m nose2": lambda cmd, cwd: (0, "OK\n")}


@pytest.fixture
def repo(tmp_path):
    return git_repo(tmp_path, REPO_FILES)


def git(cwd, *args):
    return subprocess.run(["git", *args], cwd=cwd, capture_output=True, text=True).stdout


def committed_fix(repo, llm=None, shell=None, allow=()):
    """A fix branch with one committed fix (urllib3 2.8.0 -> 2.9.0), ready for review."""
    deps = make_deps(run=shell or Shell(TESTS_OK), llm=llm, allow=allow)
    deps.repo_root = repo
    plan = PlannedFix(group="g", fix_type=FixType.PYTHON_REQUIREMENTS, package="urllib3", version="2.8.0", path="",
                      cves=["CVE-1"], recipe=Recipe.REQUIREMENTS_PIN, target_version="2.9.0", reason="bump")
    state = RunState(fix_plan=[plan])
    for step in (fixing.prepare_branch, fixing.apply_fixes, fixing.commit_fix):
        state = state.model_copy(update=step(state, deps))
    return state, deps


def call(name, **args):
    return AIMessage(content="", tool_calls=[{"name": name, "args": args, "id": f"c-{name}"}])


def comment(id_, file="requirements.txt", **kw):
    return ReviewComment(id=id_, file=file, severity="minor", issue="add a comment", **kw)


# ---------------------------------------------------------------- review + triage

REVIEW_JSON = '{"comments": [{"file": "requirements.txt", "severity": "minor", "issue": "x", "suggestion": "y"}]}'


def test_review_reads_the_commit_and_its_context_with_read_only_tools(repo):
    llm = FakeLLM({"review_fix": [call("list_dir", path="bzt/modules"), call("read_file", path="Dockerfile"),
                                  AIMessage(content=f"Looked at the stage.\n```json\n{REVIEW_JSON}\n```")]})
    state, deps = committed_fix(repo, llm)
    out = review.review_fix(state, deps)
    assert [c.id for c in out["review"]] == ["r1"] and "(3 turns)" in out["review_note"]
    first, second = llm.calls[0][1], llm.calls[1][1]
    assert "urllib3==2.9.0" in first[1].content and "These lessons are binding" in first[0].content
    assert "you change nothing" in first[0].content
    assert "javascript.py" in second[-1].content                       # the list_dir result came back


def test_the_reviewer_cannot_write_fetch_or_leave_the_worktree(repo):
    llm = FakeLLM({"review_fix": [call("replace_in_file", path="requirements.txt", old="urllib3", new="x"),
                                  call("fetch_url", url="https://raw.githubusercontent.com/ruby/ruby/x"),
                                  call("read_file", path="../../etc/passwd"),
                                  AIMessage(content='{"comments": []}')]})
    state, deps = committed_fix(repo, llm)
    out = review.review_fix(state, deps)
    results = [m.content for m in llm.calls[-1][1] if type(m).__name__ == "ToolMessage"]
    assert results[0].startswith("REFUSED: no tool replace_in_file")
    assert results[1].startswith("REFUSED: no tool fetch_url")
    assert results[2].startswith("REFUSED") and out["review"] == []
    assert git(state.worktree, "status", "--porcelain").strip() == ""


def test_a_failed_or_unparsable_review_never_blocks_the_run(repo):
    for script in (RuntimeError("down"), [AIMessage(content="looks fine to me")]):
        state, deps = committed_fix(repo, FakeLLM({"review_fix": script}))
        out = review.review_fix(state, deps)
        assert out["review_note"].startswith("no automated review ran") and "stop_reason" not in out


def test_untriaged_comments_are_kept_never_applied(repo):
    state, deps = committed_fix(repo, FakeLLM({"triage_review": RuntimeError("down")}))
    state = state.model_copy(update={"review": [comment("r1")]})
    out = review.triage_review(state, deps)
    assert out["review"][0].decision == "keep" and "not triaged" in out["review"][0].justification


# ---------------------------------------------------------------- applying accepted changes

def accepted(state, *comments):
    return state.model_copy(update={"review": list(comments)})


def test_an_accepted_change_is_applied_tested_and_amended(repo):
    llm = FakeLLM({"edit_fix": [call("replace_in_file", path="requirements.txt", old="urllib3==2.9.0",
                                     new="urllib3==2.9.0  # CVE-1"),
                                AIMessage(content="DONE: documented the CVE")]})
    state, deps = committed_fix(repo, llm)
    before = state.fix_commit
    out = review.apply_review(accepted(state, comment("r1", decision="change")), deps)
    wt = state.worktree
    assert out["fix_commit"] != before and "applied" in out["review"][0].outcome
    assert "urllib3==2.9.0  # CVE-1" in git(wt, "show", "HEAD:requirements.txt")
    assert git(wt, "rev-list", "--count", "HEAD", "^origin/master").strip() == "1"     # amended, not a 2nd commit


def test_a_change_that_breaks_the_tests_is_reverted(repo):
    llm = FakeLLM({"edit_fix": [call("replace_in_file", path="requirements.txt", old="urllib3==2.9.0",
                                     new="urllib3==2.9.0  # CVE-1"), AIMessage(content="DONE: x")]})
    results = iter([(0, "OK\n"), (1, "FAILED\n")])
    state, deps = committed_fix(repo, llm, Shell({"python3 -m nose2": lambda cmd, cwd: next(results)}))
    state = state.model_copy(update=fixing.unit_tests(state, deps))
    out = review.apply_review(accepted(state, comment("r1", decision="change")), deps)
    assert "fix_commit" not in out and out["review"][0].outcome.startswith("reverted")
    assert git(state.worktree, "status", "--porcelain").strip() == ""


def test_a_comment_on_a_file_outside_the_commit_is_not_applied(repo):
    state, deps = committed_fix(repo, FakeLLM())
    out = review.apply_review(accepted(state, comment("r1", file="Dockerfile", decision="change")), deps)
    assert "not part of the fix commit" in out["review"][0].outcome


def test_kept_comments_change_nothing(repo):
    state, deps = committed_fix(repo, FakeLLM())
    out = review.apply_review(accepted(state, comment("r1", decision="keep")), deps)
    assert out["log"] == ["apply_review: nothing to change"]


# ---------------------------------------------------------------- push

def test_push_is_blocked_in_dry_run(repo):
    state, deps = committed_fix(repo, FakeLLM())
    with pytest.raises(Exception, match="blocked git_push"):
        review.push_branch(state, deps)
    assert state.fix_branch not in git(repo, "ls-remote", "origin")


def test_push_when_allowed(repo):
    state, deps = committed_fix(repo, FakeLLM(), allow=["git_push"])
    out = review.push_branch(state, deps)
    assert out["pushed"] and f"refs/heads/{state.fix_branch}" in git(repo, "ls-remote", "origin")


# ---------------------------------------------------------------- Ruby step 2 (ruby_reuse_check)

def older_ruby_branch(repo, name="CVE-fixes_2026-11-30", version="2.19.10"):
    dockerfile = (repo / "Dockerfile").read_text().replace(
        "FROM", f"RUN gem install json -v {version} --no-document\nFROM", 1)
    git(repo, "checkout", "-q", "-b", name)
    (repo / "Dockerfile").write_text(dockerfile)
    git(repo, "commit", "-qam", "older ruby fix")
    git(repo, "push", "-q", "origin", name)
    git(repo, "checkout", "-q", "master")


def ruby_state(repo, http, version="2.19.10", recipes=(Recipe.RUBY_GEM_INSTALL,)):
    state, deps = committed_fix(repo, FakeLLM(), allow=["git_push"])
    deps.web.http = http
    applied = [AppliedFix(group=f"g{i}", recipe=r, package="json", target_version=version, cves=["CVE-2"],
                          outcome="applied", files=["Dockerfile"]) for i, r in enumerate(recipes)]
    return state.model_copy(update={"applied": applied}), deps


def pulls(state=None, merged=False):
    from prisma_graph.tests.fakes import FakeHttp, FakeResponse
    http = FakeHttp()
    body = [] if state is None else [{"state": state, "merged_at": "2026-12-01T00:00:00Z" if merged else None}]
    http.on("GET", r"api\.github\.com/repos/Blazemeter/taurus/pulls\?state=all&head=Blazemeter:CVE-fixes_2026-11-30",
            FakeResponse(body=body))
    return http


def test_a_ruby_fix_an_open_branch_already_carries_is_not_pushed_again(repo):
    older_ruby_branch(repo)
    state, deps = ruby_state(repo, pulls("open"))
    out = review.ruby_reuse_check(state, deps)
    assert out["no_pr_note"] == ("still awaiting a human: branch CVE-fixes_2026-11-30 already carries this Ruby gem "
                                 "install (Ruby runtime patch)")
    assert out["fix_branch"] is None and state.fix_branch not in git(repo, "branch")      # local leftovers removed
    assert "stop_reason" not in out                                                       # a no-fix run, not an error


def test_a_squash_merged_branch_does_not_count(repo):
    older_ruby_branch(repo)
    state, deps = ruby_state(repo, pulls("closed", merged=True))
    out = review.ruby_reuse_check(state, deps)
    assert "no_pr_note" not in out


def test_without_github_the_diff_decides_and_the_run_says_so(repo):
    from prisma_graph.tests.fakes import FakeHttp, FakeResponse
    older_ruby_branch(repo)
    http = FakeHttp()
    http.on("GET", r"api\.github\.com/", FakeResponse(503))
    state, deps = ruby_state(repo, http)
    out = review.ruby_reuse_check(state, deps)
    assert out["no_pr_note"] and any("decided from its diff alone" in c for c in out["caveats"])


def test_ruby_rule_needs_the_same_version_and_only_gem_fixes(repo):
    older_ruby_branch(repo, version="2.19.10")
    for version, recipes in (("2.19.1", (Recipe.RUBY_GEM_INSTALL,)),
                             ("2.19.10", (Recipe.RUBY_GEM_INSTALL, Recipe.REQUIREMENTS_PIN))):
        state, deps = ruby_state(repo, pulls("open"), version, recipes)
        assert "no_pr_note" not in review.ruby_reuse_check(state, deps)


def test_graph_routes_a_ruby_skip_to_recount_without_review():
    from prisma_graph.graph import route_after_reuse_check
    assert route_after_reuse_check(RunState(no_pr_note="still awaiting a human: x", fix_branch=None)) == "recount"
    assert route_after_reuse_check(RunState(fix_branch="CVE-fixes_x")) == "review_fix"


# ---------------------------------------------------------------- added after the phase-5 review

def test_reviewer_json_survives_braces_in_its_prose(repo):
    llm = FakeLLM({"review_fix": [AIMessage(content="The ${RBENV_ROOT} step is fine; I checked {a}.\n"
                                                    '{"comments": [{"file": "./requirements.txt", "severity": "minor", '
                                                    '"issue": "x"}]}')]})
    state, deps = committed_fix(repo, llm)
    out = review.review_fix(state, deps)
    assert [c.file for c in out["review"]] == ["requirements.txt"]                    # also normalised
    assert "claude-opus-5-5" in out["review_note"]                                     # the model is recorded


def test_a_failed_triage_is_a_caveat_and_flags_untriaged_criticals(repo):
    state, deps = committed_fix(repo, FakeLLM({"triage_review": RuntimeError("down")}))
    state = state.model_copy(update={"review": [ReviewComment(id="r1", file="Dockerfile", severity="critical",
                                                              issue="hides failures")]})
    out = review.triage_review(state, deps)
    assert out["caveats"][0].startswith("review triage failed")
    assert "CRITICAL and was never triaged" in out["caveats"][1]


def test_partial_duplicate_and_unknown_triage_answers(repo):
    answer = {"decisions": [{"id": "r1", "decision": "keep", "justification": "fine"},
                            {"id": "r1", "decision": "change", "justification": "dup"},
                            {"id": "r9", "decision": "change", "justification": "unknown"}]}
    state, deps = committed_fix(repo, FakeLLM({"triage_review": answer}))
    state = state.model_copy(update={"review": [comment("r1"), comment("r2")]})
    out = review.triage_review(state, deps)
    assert [(c.id, c.decision) for c in out["review"]] == [("r1", "keep"), ("r2", "keep")]


def test_two_comments_on_one_file_one_fails_only_the_applied_one_is_reverted(repo):
    llm = FakeLLM({"edit_fix": [AIMessage(content="BLOCKED: no"),
                                call("replace_in_file", path="requirements.txt", old="urllib3==2.9.0",
                                     new="urllib3==2.9.0  # CVE-1"), AIMessage(content="DONE: x")]})
    results = iter([(0, "OK\n"), (1, "FAILED\n")])
    state, deps = committed_fix(repo, llm, Shell({"python3 -m nose2": lambda cmd, cwd: next(results)}))
    state = state.model_copy(update=fixing.unit_tests(state, deps))
    out = review.apply_review(accepted(state, comment("r1", decision="change"), comment("r2", decision="change")), deps)
    outcomes = [c.outcome for c in out["review"]]
    assert outcomes[0].startswith("not applied: RuntimeError: edit agent blocked") and outcomes[1].startswith("reverted")
    assert git(state.worktree, "status", "--porcelain").strip() == ""


def test_a_test_timeout_during_apply_leaves_no_edits_behind(repo):
    llm = FakeLLM({"edit_fix": [call("replace_in_file", path="requirements.txt", old="urllib3==2.9.0",
                                     new="urllib3==2.9.0  # CVE-1"), AIMessage(content="DONE: x")]})
    calls = iter([(0, "OK\n")])

    def tests(cmd, cwd):
        try:
            return next(calls)
        except StopIteration:
            raise subprocess.TimeoutExpired(cmd, 1)
    state, deps = committed_fix(repo, llm, Shell({"python3 -m nose2": tests}))
    state = state.model_copy(update=fixing.unit_tests(state, deps))
    out = review.apply_review(accepted(state, comment("r1", decision="change")), deps)
    assert out["review"][0].outcome.startswith("reverted: could not test or amend")
    assert git(state.worktree, "status", "--porcelain").strip() == ""


def test_a_pushed_commit_is_never_amended(repo):
    llm = FakeLLM({"edit_fix": [call("replace_in_file", path="requirements.txt", old="urllib3==2.9.0",
                                     new="urllib3==2.9.0  # CVE-1"), AIMessage(content="DONE: x")]})
    state, deps = committed_fix(repo, llm, allow=["git_push"])
    review.push_branch(state, deps)
    out = review.apply_review(accepted(state, comment("r1", decision="change")), deps)
    assert "fix_commit" not in out and "never amended" in out["review"][0].outcome


def test_a_rejected_push_stops_the_run_through_recount_and_claims_nothing(repo):
    from functools import partial
    from prisma_graph.graph import _next_or_recount, _stop_on_error
    state, deps = committed_fix(repo, FakeLLM(), allow=["git_push"])
    git(repo, "remote", "set-url", "origin", str(repo / "no-such-origin.git"))
    out = _stop_on_error("push_branch", partial(review.push_branch, deps=deps))(state)
    assert out["stop_reason"].startswith("push_branch failed: GitError") and "pushed" not in out
    after = state.model_copy(update=out)
    assert not after.pushed and _next_or_recount("recount")(after) == "recount"
