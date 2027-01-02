"""Phase 5: review, triage, applying accepted comments, and the push (SKILL.md steps 12-13)."""
import json
import subprocess
from pathlib import Path

import pytest
from langchain_core.messages import AIMessage

from prisma_graph.nodes import fixing, review
from prisma_graph.state import FixType, PlannedFix, Recipe, ReviewComment, RunState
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
    return ReviewComment(id=id_, file=file, **{"severity": "minor", "issue": "add a comment", "suggestion": "s", **kw})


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
    state = state.model_copy(update={"review": [comment("r1", severity="important")]})
    out = review.triage_review(state, deps)
    assert out["review"][0].decision == "keep" and "not triaged" in out["review"][0].justification


def test_a_clean_review_is_ready_and_nothing_reaches_the_apply_step(repo):
    """Build #17: the verdict went into a comment ("I found no blocking problems...") and triage
    marked it "change". Now the verdict is its own field, a comment needs a concrete change,
    and minor comments are noted, never applied."""
    answer = {"verdict": "ready", "summary": "no blocking problems", "lesson": "",
              "comments": [{"file": "Dockerfile", "severity": "minor", "issue": "I found no blocking problems"},
                           {"file": "requirements.txt", "line": 3, "severity": "minor", "issue": "add a comment",
                            "why": "readability", "suggestion": "# CVE-1"}]}
    llm = FakeLLM({"review_fix": [AIMessage(content=json.dumps(answer))], "triage_review": RuntimeError("not asked")})
    state, deps = committed_fix(repo, llm)
    state = state.model_copy(update=review.review_fix(state, deps))
    assert state.review_verdict == "ready" and [c.file for c in state.review] == ["requirements.txt"]
    assert state.review[0].line == 3 and "verdict ready" in state.review_note
    state = state.model_copy(update=review.triage_review(state, deps))
    assert [(c.decision, c.justification) for c in state.review] == [("keep", "minor: noted, not applied")]
    assert review.apply_review(state, deps)["log"] == ["apply_review: nothing to change"]
    assert "triage_review" not in [name for name, _ in llm.calls]                  # the model was never asked


def test_triage_by_severity_and_verdict(repo):
    answer = {"decisions": [{"id": "r1", "decision": "change", "justification": "breaks the build"}]}
    state, deps = committed_fix(repo, FakeLLM({"triage_review": answer}))
    comments = [comment("r1", severity="critical", suggestion="s"), comment("r2", severity="important", suggestion="s")]
    out = review.triage_review(state.model_copy(update={"review": comments, "review_verdict": "ready"}), deps)
    assert [(c.id, c.decision) for c in out["review"]] == [("r1", "change"), ("r2", "keep")]
    assert out["review"][1].justification.startswith("the reviewer's verdict is ready")


def test_the_reviewer_can_search_and_read_git_history(repo):
    llm = FakeLLM({"review_fix": [call("search", text="urllib3"), call("git_log", path="requirements.txt"),
                                  call("git_show", rev="HEAD"), call("git_show", rev="--output=/tmp/x"),
                                  AIMessage(content='{"verdict": "ready", "comments": []}')]})
    state, deps = committed_fix(repo, llm)
    review.review_fix(state, deps)
    results = [m.content for m in llm.calls[-1][1] if type(m).__name__ == "ToolMessage"]
    assert "requirements.txt:" in results[0] and "urllib3==2.9.0" in results[0]
    assert results[1].strip() and not results[1].startswith(("ERROR", "REFUSED"))
    assert "urllib3==2.9.0" in results[2]
    assert results[3].startswith("REFUSED")                                       # never an option
    assert git(state.worktree, "status", "--porcelain").strip() == ""


def test_near_miss_answers_keep_the_review():
    """Non-Claude models: "Ready", "with fixes", "12-14" must not lose the whole review."""
    a = review.ReviewAnswer.model_validate({"verdict": "With fixes", "comments": [
        {"file": "Dockerfile", "line": "12-14", "severity": "Important", "issue": "x", "suggestion": "y"},
        {"file": "Dockerfile", "line": 0, "severity": "minor", "issue": "x", "suggestion": "y"}]})
    assert a.verdict == "with-fixes" and [c.line for c in a.comments] == [12, None]
    assert a.comments[0].severity == "important"
    assert review.ReviewAnswer.model_validate({"verdict": "looks great"}).verdict is None      # inferred later


def test_verdict_inferred_and_serious_comments_without_a_change_are_kept(repo):
    answer = {"comments": [{"file": "Dockerfile", "severity": "critical", "issue": "|| true hides the gem install"},
                           {"file": "Dockerfile", "severity": "minor", "issue": "nice"}]}
    llm = FakeLLM({"review_fix": [AIMessage(content=json.dumps(answer))]})
    state, deps = committed_fix(repo, llm)
    state = state.model_copy(update=review.review_fix(state, deps))
    assert state.review_verdict == "with-fixes" and [c.severity for c in state.review] == ["critical"]
    assert "1 minor without a change dropped" in state.review_note
    out = review.triage_review(state, deps)
    assert out["review"][0].justification.startswith("no concrete change given")
    assert any("CRITICAL and is not applied" in c for c in out["caveats"])


def test_a_not_ready_verdict_is_a_caveat_even_with_no_comments(repo):
    state, deps = committed_fix(repo, FakeLLM())
    state = state.model_copy(update={"review_verdict": "not-ready", "review_summary": "the apt step is in the wrong stage"})
    out = review.triage_review(state, deps)
    assert out["caveats"] == ["the reviewer judged the fix commit not ready to merge: the apt step is in the wrong stage"]


def test_search_never_follows_a_symlink_out_of_the_worktree(repo, tmp_path):
    from prisma_graph.fixes.edit_agent import ReadOnlyTools
    secret = tmp_path / "secret.txt"
    secret.write_text("SECRET_TOKEN=abc\n")
    state, _ = committed_fix(repo, FakeLLM())
    (Path(state.worktree) / "link.txt").symlink_to(secret)
    tools = ReadOnlyTools(Path(state.worktree))
    assert "SECRET" not in tools.search("SECRET") and tools.read_file("link.txt").startswith("REFUSED")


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


# ---------------------------------------------------------------- added after the phase-5 review

def test_reviewer_json_survives_braces_in_its_prose(repo):
    llm = FakeLLM({"review_fix": [AIMessage(content="The ${RBENV_ROOT} step is fine; I checked {a}.\n"
                                                    '{"comments": [{"file": "./requirements.txt", "severity": "minor", '
                                                    '"issue": "x", "suggestion": "y"}]}')]})
    state, deps = committed_fix(repo, llm)
    out = review.review_fix(state, deps)
    assert [c.file for c in out["review"]] == ["requirements.txt"]                    # also normalised
    assert "claude-opus-5-5" in out["review_note"]                                     # the model is recorded


def test_a_failed_triage_is_a_caveat_and_flags_untriaged_criticals(repo):
    state, deps = committed_fix(repo, FakeLLM({"triage_review": RuntimeError("down")}))
    state = state.model_copy(update={"review": [ReviewComment(id="r1", file="Dockerfile", severity="critical",
                                                              issue="hides failures", suggestion="drop || true")]})
    out = review.triage_review(state, deps)
    assert out["caveats"][0].startswith("review triage failed")
    assert "CRITICAL and was never triaged" in out["caveats"][1]


def test_partial_duplicate_and_unknown_triage_answers(repo):
    answer = {"decisions": [{"id": "r1", "decision": "keep", "justification": "fine"},
                            {"id": "r1", "decision": "change", "justification": "dup"},
                            {"id": "r9", "decision": "change", "justification": "unknown"}]}
    state, deps = committed_fix(repo, FakeLLM({"triage_review": answer}))
    state = state.model_copy(update={"review": [comment("r1", severity="important"),
                                                comment("r2", severity="important")]})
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
    assert not after.pushed and _next_or_recount("x")(after) == "pre_pr_recheck"


def test_files_the_unit_tests_leave_behind_never_block_an_accepted_change(repo):
    """Build #17: the tests wrote under tests/resources/gatling/, and applying a review comment then
    failed on the diff guard ("... is not a file this fix may change")."""
    def noisy_tests(cmd, cwd):
        res = Path(cwd) / "tests" / "resources" / "gatling"
        res.mkdir(parents=True, exist_ok=True)
        (res / "package.conf").write_text("written by a test\n")
        (res / "a b *.conf").write_text("a name with a space and a glob\n")
        (Path(cwd) / "Dockerfile").write_text((Path(cwd) / "Dockerfile").read_text() + "# touched by a test\n")
        return 0, "OK\n"
    llm = FakeLLM({"edit_fix": [call("replace_in_file", path="requirements.txt", old="urllib3==2.9.0",
                                     new="urllib3==2.9.0  # CVE-1"), AIMessage(content="DONE: x")]})
    state, deps = committed_fix(repo, llm, Shell({"python3 -m nose2": noisy_tests}))
    state = state.model_copy(update=fixing.unit_tests(state, deps))
    assert git(state.worktree, "status", "--porcelain").strip() == ""              # the tests' writes are undone
    out = review.apply_review(accepted(state, comment("r1", decision="change")), deps)
    assert out["review"][0].outcome.startswith("applied") and "fix_commit" in out
    assert "# touched by a test" not in git(state.worktree, "show", "HEAD:Dockerfile")


def test_in_the_real_order_the_uncommitted_fix_survives_the_tests_cleanup(repo):
    """graph.py: apply_fixes -> unit_tests -> commit_fix. The fix is not committed while the tests
    run; their writes are undone, the fix edit is not."""
    def noisy_tests(cmd, cwd):
        (Path(cwd) / "requirements.txt").read_text()
        (Path(cwd) / "left behind.txt").write_text("x\n")
        return 0, "OK\n"
    deps = make_deps(run=Shell({"python3 -m nose2": noisy_tests}), llm=FakeLLM())
    deps.repo_root = repo
    plan = PlannedFix(group="g", fix_type=FixType.PYTHON_REQUIREMENTS, package="urllib3", version="2.8.0", path="",
                      cves=["CVE-1"], recipe=Recipe.REQUIREMENTS_PIN, target_version="2.9.0", reason="bump")
    state = RunState(fix_plan=[plan])
    for step in (fixing.prepare_branch, fixing.apply_fixes, fixing.unit_tests, fixing.commit_fix):
        state = state.model_copy(update=step(state, deps))
    assert "urllib3==2.9.0" in git(state.worktree, "show", "HEAD:requirements.txt")
    assert git(state.worktree, "status", "--porcelain").strip() == ""


# ---------------------------------------------------------------- removal markers (code check, SKILL.md step 7)

def unmarked_commit(repo, llm):
    """The urllib3 fix commit, amended with a new override, a new transitive pin and a new pip
    constraint, none of them under a `# remove when` marker."""
    state, deps = committed_fix(repo, llm)
    wt = Path(state.worktree)
    df = (wt / "Dockerfile").read_text()
    (wt / "Dockerfile").write_text(df.replace('"jose": "^4.15.5",', '"jose": "^4.15.5",\\n    "semver": "^7.8.6",'))
    (wt / "requirements.txt").write_text((wt / "requirements.txt").read_text() + "idna==3.15\n")
    svc = (wt / "bzt/modules/services.py").read_text()
    (wt / "bzt/modules/services.py").write_text(svc.replace("'setuptools': '79.0.1'",
                                                            "'setuptools': '79.0.1',\n        'certifi': '2026.1.1'"))
    git(wt, "commit", "-qa", "--amend", "--no-edit")
    return state, deps


def test_review_flags_a_new_temporary_fix_without_a_removal_marker(repo):
    llm = FakeLLM({"review_fix": [AIMessage(content='{"verdict": "ready", "comments": []}')]})
    state, deps = unmarked_commit(repo, llm)
    out = review.review_fix(state, deps)
    issues = sorted((c.file, c.issue) for c in out["review"])
    assert issues == [("Dockerfile", 'new override "semver" for /root/.bzt/newman has no removal marker'),
                      ("bzt/modules/services.py", "new pip_constraints pin certifi has no removal marker"),
                      ("requirements.txt", "new pin idna has no removal marker")]
    assert all(c.severity == "important" for c in out["review"]) and out["review_verdict"] == "with-fixes"


def test_a_missing_marker_is_a_caveat_when_the_reviewer_fails(repo):
    state, deps = unmarked_commit(repo, FakeLLM({"review_fix": RuntimeError("down")}))
    out = review.review_fix(state, deps)
    assert out["review_note"].startswith("no automated review ran")
    assert sum("has no `# remove when` marker" in c for c in out["caveats"]) == 3


def test_temporary_fixes_the_appliers_wrote_carry_their_markers(tmp_path):
    """npm_override / requirements_pin / pip_constraint output passes the code check; an unpinned
    --only-upgrade entry is never flagged."""
    from prisma_graph.fixes import appliers
    from prisma_graph.tests.test_appliers import SEMVER_PINNERS
    files = ("Dockerfile", "requirements.txt", "bzt/modules/services.py")
    for rel in files:
        (tmp_path / rel).parent.mkdir(parents=True, exist_ok=True)
        (tmp_path / rel).write_text(REPO_FILES[rel])
    appliers.npm_override(tmp_path, "/root/.bzt/newman", "semver", "7.8.6", "6.2.3", SEMVER_PINNERS, ["CVE-1"])
    appliers.npm_override(tmp_path, "/root/.bzt/selenium-taurus/mocha", "glob", "14.0.6", cves=["CVE-2"])
    appliers.requirements_pin(tmp_path, "idna", "3.15", ["CVE-3"])
    appliers.pip_constraint(tmp_path, "certifi", "2026.1.1", ["CVE-4"])
    appliers.os_only_upgrade(tmp_path, ["libfoo1"], "foo", ["CVE-5"], "1.2")
    dirs = {"/root/.bzt/newman": ["newman"], "/root/.bzt/selenium-taurus/mocha": ["mocha"]}
    new = {rel: (tmp_path / rel).read_text() for rel in files}
    assert review.missing_markers(dict(REPO_FILES), new, dirs) == []
    # a new RUN that installs a gem with no marker above it is flagged
    new["Dockerfile"] += "\nRUN gem install json -v 2.19.9\n"
    assert [w for _, _, w in review.missing_markers(dict(REPO_FILES), new, dirs)] == ["new temporary RUN step"]


def test_a_new_run_that_shares_an_existing_runs_first_line_is_still_a_new_step():
    """Review: many RUNs share `RUN eval "$(${RBENV_ROOT}/bin/rbenv init -)" && \\`; whole instructions
    are compared, so a new gem-install RUN with that first line is caught."""
    head = 'RUN eval "$(${RBENV_ROOT}/bin/rbenv init -)" && \\\n'
    old = {"Dockerfile": REPO_FILES["Dockerfile"]}
    assert head in old["Dockerfile"]
    new = {"Dockerfile": old["Dockerfile"] + "\n" + head + "    gem install erb -v 4.0.5 --no-document\n"}
    found = review.missing_markers(old, new, {})
    assert [w for _, _, w in found] == ["new temporary RUN step"]
    assert found[0][1] == len(old["Dockerfile"].splitlines()) + 2       # the new RUN's own line


def test_an_exact_pin_version_change_on_an_existing_step_is_not_a_new_temporary_step():
    pins = "FROM x\nRUN apt-get install -y libssl3t64=1:3.0.13-0ubuntu3.4 && \\\n    true\n"
    bumped = pins.replace("ubuntu3.4", "ubuntu3.6")
    assert review.missing_markers({"Dockerfile": pins}, {"Dockerfile": bumped}, {}) == []
    # a new pinned package on that step is not a version change: it still needs a marker
    added = pins.replace("ubuntu3.4 &&", "ubuntu3.4 libfoo1=1.0 &&")
    assert [w for _, _, w in review.missing_markers({"Dockerfile": pins}, {"Dockerfile": added}, {})] == \
        ["new temporary RUN step"]


def test_an_edited_run_is_flagged_only_when_it_gains_temporary_fix_work():
    """Review of db58f397: old and new RUNs are aligned. Moving the dotnet-watch .deps.json sed target
    (17.14.28 -> 17.14.30, SKILL.md .NET step 3) edits a permanent patch: no marker asked. A gem-install
    RUN inserted with an existing RUN's first line is new; an edited RUN that gains a gem install is too."""
    old = {"Dockerfile": REPO_FILES["Dockerfile"]}
    watch = "    xargs -r sed -i 's/17\\.10\\.41/17.14.28/g'\n"
    assert watch in old["Dockerfile"]
    moved = {"Dockerfile": old["Dockerfile"].replace(watch, watch.replace("17.14.28", "17.14.30"))}
    assert review.missing_markers(old, moved, {}) == []
    head = 'RUN eval "$(${RBENV_ROOT}/bin/rbenv init -)" && \\\n'
    at = old["Dockerfile"].index(head)
    inserted = {"Dockerfile": old["Dockerfile"][:at] + head + "    gem install erb -v 4.0.5 --no-document\n"
                + moved["Dockerfile"][at:]}
    found = review.missing_markers(old, inserted, {})
    assert [w for _, _, w in found] == ["new temporary RUN step"]
    assert found[0][1] == old["Dockerfile"][:at].count("\n") + 1          # the inserted RUN's own line
    gains = {"Dockerfile": old["Dockerfile"].replace(watch, watch.rstrip("\n") + " && \\\n"
                                                     "    gem install erb -v 4.0.5 --no-document\n")}
    assert [w for _, _, w in review.missing_markers(old, gains, {})] == ["new temporary RUN step"]


# ---------------------------------------------------------------- appeasement in an accepted change

ROSLYN_SED = "[ -f \"$f\" ] && sed -i 's/17\\.10\\.41/17.14.28/g' \"$f\" || true; \\"


def committed_dockerfile_fix(repo, llm):
    """committed_fix, with a Dockerfile edit in the same commit (so a Dockerfile comment applies)."""
    state, deps = committed_fix(repo, llm)
    wt = Path(state.worktree)
    (wt / "Dockerfile").write_text((wt / "Dockerfile").read_text().replace("ARG RUBY_VERSION=3.4.13",
                                                                           "ARG RUBY_VERSION=3.4.14"))
    git(wt, "-c", "user.name=t", "-c", "user.email=t@example.com", "commit", "-qa", "--amend", "--no-edit")
    return state.model_copy(update={"fix_commit": git(wt, "rev-parse", "HEAD").strip()}), deps


@pytest.mark.parametrize("old, new", [
    ("    rbenv rehash && \\", "    rm -f $(gem env gemdir)/specifications/default/json-2.9.1.gemspec && \\\n"
                              "    rbenv rehash && \\"),
    ("    done\n", "    done\nRUN sed -i 's/8\\.0\\.1/8.0.9/g' /usr/share/dotnet/sdk/8.0.426/x/dotnet-format.deps.json\n"),
    ("# Set up Ruby alternatives", "RUN perl -pi -e 's/^Version: 1.0$/Version: 2.0/' /var/lib/dpkg/status\n"
                                   "# Set up Ruby alternatives"),
], ids=["default-gemspec-rm", "new-deps-json-sed", "dpkg-status-rewrite"])
def test_an_accepted_review_change_that_appeases_the_scanner_is_not_applied(repo, old, new):
    llm = FakeLLM({"edit_fix": [call("replace_in_file", path="Dockerfile", old=old, new=new),
                                AIMessage(content="DONE: as suggested")]})
    state, deps = committed_dockerfile_fix(repo, llm)
    out = review.apply_review(accepted(state, comment("r1", file="Dockerfile", decision="change")), deps)
    assert out["review"][0].outcome.startswith("not applied: RuntimeError: diff guard: appeasement")
    assert "fix_commit" not in out and git(state.worktree, "status", "--porcelain").strip() == ""


def test_an_accepted_review_change_may_move_an_existing_deps_json_sed_target(repo):
    llm = FakeLLM({"edit_fix": [call("replace_in_file", path="Dockerfile", old=ROSLYN_SED,
                                     new=ROSLYN_SED.replace("17.14.28", "17.14.30")),
                                AIMessage(content="DONE: target raised")]})
    state, deps = committed_dockerfile_fix(repo, llm)
    out = review.apply_review(accepted(state, comment("r1", file="Dockerfile", decision="change")), deps)
    assert out["review"][0].outcome.startswith("applied") and out["fix_commit"] != state.fix_commit
