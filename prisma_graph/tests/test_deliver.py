"""Phase 7: the lesson step, the delivery decision, the delivery branch/commit/push/PR, and the
step-18/19 report (SKILL.md steps 15-19, without Jira and Slack)."""
import subprocess

import pytest

from prisma_graph.nodes import deliver, report
from prisma_graph.nodes.deliver import LESSONS_REL
from prisma_graph.nodes.plan import LESSONS
from prisma_graph.state import (Bucket, Classification, Counts, FixVerdict, Finding, GateResult, Label, Lesson,
                                NewCve, PrKind, Recipe, RunState, BranchBuild)
from prisma_graph.tests.fakes import FakeHttp, FakeLLM, FakeResponse, Shell, git_repo
from prisma_graph.tests.helpers import make_deps

LESSONS_TEXT = "# Lessons\n\n## Python\n\n### Old entry\nold rule\n\n---\n\n## OS packages\n\n### apt\nrule\n"
PULLS = r"api\.github\.com/repos/Blazemeter/taurus/pulls"


@pytest.fixture
def repo(tmp_path):
    return git_repo(tmp_path, {"Dockerfile": "FROM x\n", deliver.LESSONS_REL: LESSONS_TEXT})


def git(cwd, *args):
    return subprocess.run(["git", *args], cwd=cwd, capture_output=True, text=True).stdout


def finding(cve, label=None, bucket=Bucket.FIXABLE, pkg="urllib3", sev="high", fixed=False, note="", detail=""):
    from prisma_graph.state import Evidence, Pending
    ev = [Evidence(kind=Pending.R_GATE, verdict="rebuild-clearable", detail=detail)] if detail else []
    return Finding(cve_id=cve, severity=sev, package=pkg, version="1.0", path="/p",
                   classification=Classification(bucket=bucket, category="1", label=label, fixed=fixed,
                                                 note=note, evidence=ev))


def counts(x=2, y=0, r=0, z=1):
    return Counts(fixable=x, fixed=y, rebuild_clearable=r, not_actionable=z, z_breakdown={"jmeter-gatling": z},
                  provisional=False)


def verdict(v="landed"):
    return FixVerdict(group="g", recipe=Recipe.REQUIREMENTS_PIN, package="urllib3", old_version="2.8.0",
                      target_version="2.9.0", cves=["CVE-1"], verdict=v, reason="gone")


def passed_gate():
    return GateResult(outcome="passed", fixes=[verdict()], reason="all landed", aggregate="baseline 3 -> branch 2")


def failed_gate():
    return GateResult(outcome="failed", fixes=[verdict("not-landed")], reason="urllib3 2.8.0 still installed",
                      new_cves=[NewCve(cve="CVE-9", package="urllib3", version="2.9.0", paths=["/p"],
                                       cause="the bump", verdict="gate-failing")])


def deps_for(repo=None, allow=(), llm=None, http=None):
    deps = make_deps(run=Shell(), allow=allow, llm=llm, http=http or FakeHttp())
    if repo is not None:
        deps.repo_root = repo
    return deps


# ---------------------------------------------------------------------------------- the lesson

def lesson_answer(**kw):
    base = {"decision": "lesson", "summary": "urllib3 needs the bzt copy too", "heading": "## Python",
            "new_text": "### urllib3 has two copies\nBump both.", "why": "it repeats"}
    return {**base, **kw}


def test_no_lesson_step_without_a_failed_fix_a_disproved_conclusion_or_a_hint():
    llm = FakeLLM()
    out = deliver.write_lesson(RunState(gate=passed_gate()), deps_for(llm=llm))
    assert "lesson" not in out and llm.calls == []


def test_a_disproved_conclusion_is_weighed_even_when_the_gate_passed():
    """Build #17: tar was rebuild-clearable, the rebuild installed the fix, Prisma still flagged it.
    The skill corrected its notes; the graph said 'nothing to learn from'."""
    llm = FakeLLM({"write_lesson": lesson_answer(summary="a Prisma-needed row is never rebuild-clearable")})
    disproved = ["tar 1.35-0.4 (CVE-T): concluded rebuild-clearable; branch build #607 installed 1.35-0.5, "
                 "but the scanner still flags it"]
    out = deliver.write_lesson(RunState(gate=passed_gate(), disproved=disproved), deps_for(llm=llm))
    assert out["lesson"].summary == "a Prisma-needed row is never rebuild-clearable"
    sent = llm.calls[0][1][1][1]
    assert "disproved_by_the_branch_scan" in sent and "installed 1.35-0.5" in sent and "rejected_by" not in sent


def test_a_lesson_the_evidence_contradicts_is_weighed_without_a_failed_fix():
    """Build #18: the glob advisory gained a 13.0.7 backfix the lesson said did not exist. The
    skill corrected its notes; the graph followed the stale lesson and learned nothing."""
    llm = FakeLLM({"write_lesson": {"decision": "none", "why": "x"}})
    conflict = ('glob 10.5.0 (CVE-2026-118773, CVE-2026-144291): lesson "glob / minimatch in Mocha and inside '
                'npm" - the entry says no backfix; CVE-2026-118773 lists 13.0.7')
    out = deliver.write_lesson(RunState(lesson_conflicts=[conflict]), deps_for(llm=llm))
    sent = llm.calls[0][1][1][1]
    assert "lessons_contradicted_by_the_evidence" in sent and "13.0.7" in sent and "rejected_by" not in sent
    # left uncorrected, it reaches the report as a caveat
    assert "lesson" not in out and "not corrected this run" in out["caveats"][0] and "13.0.7" in out["caveats"][0]


def test_a_reviewer_hint_reaches_the_lesson_step():
    llm = FakeLLM({"write_lesson": {"decision": "none", "why": "already recorded"}})
    out = deliver.write_lesson(RunState(gate=passed_gate(), review_lesson="the fix follows the mirror case"),
                               deps_for(llm=llm))
    assert "reviewer_hint" in llm.calls[0][1][1][1] and "lesson" not in out


def test_a_failed_fix_records_a_valid_lesson():
    llm = FakeLLM({"write_lesson": lesson_answer()})
    out = deliver.write_lesson(RunState(gate=failed_gate()), deps_for(llm=llm))
    assert out["lesson"].kind == "lesson" and out["lesson"].heading == "## Python"
    assert "still installed" in llm.calls[0][1][1][1]          # the failure facts reach the model as data


def test_a_process_problem_is_never_a_notes_entry():
    llm = FakeLLM({"write_lesson": lesson_answer(decision="process", summary="the gate checks the wrong path")})
    out = deliver.write_lesson(RunState(unit_test_reject=True), deps_for(llm=llm))
    assert out["lesson"].kind == "process" and out["lesson"].heading == ""


@pytest.mark.parametrize("bad, why", [
    ({"new_text": "### x\nfixed in 0123456789abcdef"}, "commit SHA"),
    ({"new_text": "### x\nas of scan 400 still open"}, "status"),
    ({"new_text": ""}, "empty"),
    ({"old_text": "this text is not in the file"}, "exactly once"),
])
def test_an_entry_that_breaks_the_file_rules_is_not_recorded(bad, why):
    out = deliver.write_lesson(RunState(gate=failed_gate()), deps_for(llm=FakeLLM({"write_lesson": lesson_answer(**bad)})))
    assert "lesson" not in out and why in out["caveats"][0]


def test_a_failing_lesson_model_is_a_caveat_not_a_stop():
    out = deliver.write_lesson(RunState(gate=failed_gate()), deps_for(llm=FakeLLM({"write_lesson": RuntimeError("x")})))
    assert "lesson" not in out and "stop_reason" not in out and out["caveats"]


def test_apply_lesson_appends_inside_its_section_or_replaces():
    appended = deliver.apply_lesson(LESSONS_TEXT, Lesson(kind="lesson", summary="s", heading="## Python",
                                                         new_text="### New\nnew rule"))
    assert appended.index("### New") < appended.index("---") and appended.index("old rule") < appended.index("### New")
    new_section = deliver.apply_lesson(LESSONS_TEXT, Lesson(kind="lesson", summary="s", heading="Ruby", new_text="### R"))
    assert new_section.rstrip().endswith("## Ruby\n\n### R")
    replaced = deliver.apply_lesson(LESSONS_TEXT, Lesson(kind="lesson", summary="s", old_text="### Old entry\nold rule\n",
                                                         new_text="### Old entry\nnew rule"))
    assert "old rule" not in replaced and replaced.count("### Old entry") == 1


def test_the_real_lessons_file_has_the_sections_the_prompt_refers_to():
    assert "\n## " in LESSONS.read_text()


# ---------------------------------------------------------------------------------- the decision

def decide(state):
    return deliver.decide_delivery(state, deps_for())


@pytest.mark.parametrize("state, kind", [
    (RunState(gate=passed_gate(), counts=counts()), PrKind.FIX),
    (RunState(gate=GateResult(outcome="runtime-patch-only"), counts=counts()), None),
    (RunState(gate=failed_gate(), counts=counts()), None),
    (RunState(gate=failed_gate(), counts=counts(),
              lesson=Lesson(kind="lesson", summary="s", new_text="t")), PrKind.NOTES_ONLY),
    (RunState(gate=failed_gate(), counts=counts(),
              lesson=Lesson(kind="process", summary="s")), None),
    (RunState(counts=counts(r=0)), None),
    (RunState(stop_reason="jenkins down", counts=counts(r=0)), None),
    (RunState(stop_reason="branch build inconclusive", counts=counts(r=2)), PrKind.R_ONLY),
    (RunState(gate=GateResult(outcome="runtime-patch-only"), no_pr_note="ruby", counts=counts(r=1)), PrKind.R_ONLY),
    (RunState(no_pr_note="the scan hung", counts=counts(r=1)), PrKind.R_ONLY),
])
def test_delivery_decision(state, kind):
    assert decide(state)["delivery"] is kind


def test_rebuild_clearable_findings_get_an_r_only_pr_with_advice_never_a_trigger(monkeypatch):
    calls = []
    monkeypatch.setattr(deliver.gitops, "git", lambda run, cwd, *a, **k: calls.append(a) or "v1.16.40\n")
    for state in (RunState(counts=counts(r=3)), RunState(gate=failed_gate(), counts=counts(r=3))):
        out = decide(state)
        assert out["delivery"] is PrKind.R_ONLY
        assert "v1.16.40" in out["republish_note"] and "do not republish now" in out["republish_note"]
    assert all(a[0] in ("fetch", "tag") for a in calls)
    monkeypatch.setattr(deliver.gitops, "git", lambda *a, **k: "")
    assert "never triggers" in decide(RunState(counts=counts(r=3)))["republish_note"]


def test_a_release_tag_on_master_drops_the_republish_advice_even_for_critical_findings(monkeypatch):
    """SKILL.md: on a release tag the publish job never rebuilds `unstable` - do not recommend a republish."""
    monkeypatch.setattr(deliver.gitops, "git", lambda run, cwd, *a, **k: "v1.16.40\n" if a[0] == "tag" else "")
    note = decide(RunState(counts=counts(r=1), findings=[finding("CVE-5", label=Label.REBUILD_CLEARABLE,
                                                                sev="critical")]))["republish_note"]
    assert "do not republish now" in note and "v1.16.40" in note
    assert "consider asking" not in note and "taurus-community-master" not in note


def test_no_republish_advice_without_a_pr():
    out = decide(RunState(gate=passed_gate(), counts=counts(r=0)))
    assert out["republish_note"] == ""


def test_high_severity_rebuild_clearable_findings_suggest_an_earlier_republish(monkeypatch):
    monkeypatch.setattr(deliver.gitops, "git", lambda *a, **k: "")
    out = decide(RunState(counts=counts(r=1), findings=[finding("CVE-5", label=Label.REBUILD_CLEARABLE, sev="critical")]))
    assert "include critical severity" in out["republish_note"]


def test_lesson_headings_match_the_file_loosely_and_summaries_are_one_line():
    llm = FakeLLM({"write_lesson": lesson_answer(heading="ruby gems", summary="a\nvery " + "long " * 30)})
    out = deliver.write_lesson(RunState(gate=failed_gate()), deps_for(llm=llm))
    assert out["lesson"].heading == "## Ruby gems (`/usr/local/rbenv/`)"
    assert "\n" not in out["lesson"].summary and len(out["lesson"].summary) <= 70


def test_a_failed_fix_without_a_pr_still_says_why():
    out = decide(RunState(gate=failed_gate(), counts=counts()))
    assert out["no_pr_note"] and "no durable lesson" in out["no_pr_note"]


# ---------------------------------------------------------------------------------- branch, commit, push, PR

def deliver_steps(state, deps):
    for step in (deliver.prepare_delivery, deliver.commit_delivery, deliver.push_delivery):
        out = step(state, deps)
        state = state.model_copy(update=out)
        if state.delivery_error:
            break
    return state


def test_r_only_without_a_lesson_is_an_empty_republish_commit_on_a_fix_branch(repo):
    deps = deps_for(repo, allow=["git_push", "pull_request"])
    state = deliver_steps(RunState(delivery=PrKind.R_ONLY, counts=counts(r=2)), deps)
    assert state.delivery_branch == "CVE-fixes_2026-12-04" and not state.delivery_error
    log = git(repo, "log", "-1", "--format=%s%n%b", f"origin/{state.delivery_branch}")
    assert log.strip() == deliver.REPUBLISH_COMMIT                     # no counts in the message
    assert git(repo, "diff", "--stat", f"origin/master..origin/{state.delivery_branch}") == ""


def test_notes_only_commits_the_lesson_on_a_notes_branch(repo):
    lesson = Lesson(kind="lesson", summary="bump both urllib3 copies", heading="## Python", new_text="### Two copies\nBoth.")
    deps = deps_for(repo, allow=["git_push", "pull_request"])
    state = deliver_steps(RunState(delivery=PrKind.NOTES_ONLY, lesson=lesson, counts=counts()), deps)
    assert state.delivery_branch == "CVE-notes_2026-12-04" and state.lesson.applied
    shown = git(repo, "show", f"origin/{state.delivery_branch}:{deliver.LESSONS_REL}")
    assert "### Two copies" in shown and shown.index("### Two copies") < shown.index("---")
    assert git(repo, "diff", "--name-only", f"origin/master..origin/{state.delivery_branch}").split() == \
        [deliver.LESSONS_REL]


def test_comparison_delivery_branches_take_the_graph_prefix(repo):
    lesson = Lesson(kind="lesson", summary="s", heading="## Python", new_text="### x\ny")
    for kind, lesson_, name in ((PrKind.R_ONLY, None, "CVE-fixes-graph_2026-12-04"),
                                (PrKind.NOTES_ONLY, lesson, "CVE-notes-graph_2026-12-04")):
        state = RunState(delivery=kind, lesson=lesson_, counts=counts(r=1), compare=True)
        out = deliver.prepare_delivery(state, deps_for(repo, allow=["git_push", "pull_request"]))
        assert out["delivery_branch"] == name


def test_a_replacement_missing_on_the_base_stops_the_delivery_only(repo):
    lesson = Lesson(kind="lesson", summary="s", old_text="not on master", new_text="x")
    state = deliver_steps(RunState(delivery=PrKind.NOTES_ONLY, lesson=lesson, counts=counts()),
                          deps_for(repo, allow=["git_push", "pull_request"]))
    assert "exactly once" in state.delivery_error and not state.stop_reason


def test_a_dry_run_previews_the_pr_and_leaves_no_branch(repo):
    deps = deps_for(repo, allow=["pull_request"])
    state = RunState(delivery=PrKind.R_ONLY, counts=counts(r=1))
    out = deliver.prepare_delivery(state, deps)
    assert "blocked git_push" in out["delivery_error"] and "delivery_branch" not in out
    assert any("title: Republish to clear rebuild-clearable CVEs" in line for line in out["log"])
    assert "CVE-fixes" not in git(repo, "branch", "--list")


def test_the_push_is_guarded_on_its_own(repo):
    from prisma_graph.guard import DryRunBlocked, WriteGuard
    deps = deps_for(repo, allow=["git_push", "pull_request"])
    state = RunState(delivery=PrKind.R_ONLY, counts=counts(r=1))
    for step in (deliver.prepare_delivery, deliver.commit_delivery):
        state = state.model_copy(update=step(state, deps))
    deps.guard = WriteGuard(dry_run=True, allow=["pull_request"])
    with pytest.raises(DryRunBlocked):
        deliver.push_delivery(state, deps)
    assert state.delivery_branch not in git(repo, "ls-remote", "origin")


def test_r_only_with_a_lesson_commits_the_lesson_not_an_empty_commit(repo):
    lesson = Lesson(kind="lesson", summary="bump both copies", heading="## Python", new_text="### Two\nBoth.")
    state = deliver_steps(RunState(delivery=PrKind.R_ONLY, lesson=lesson, counts=counts(r=1)),
                          deps_for(repo, allow=["git_push", "pull_request"]))
    assert git(repo, "diff", "--name-only", f"origin/master..origin/{state.delivery_branch}").split() == \
        [deliver.LESSONS_REL]


def test_without_the_lessons_file_on_the_base_the_lesson_is_not_delivered(tmp_path):
    repo = git_repo(tmp_path, {"Dockerfile": "FROM x\n"})
    lesson = Lesson(kind="lesson", summary="s", heading="## Python", new_text="### x\ny")
    deps = deps_for(repo, allow=["git_push", "pull_request"])
    notes = deliver_steps(RunState(delivery=PrKind.NOTES_ONLY, lesson=lesson, counts=counts()), deps)
    assert "not on origin/master yet" in notes.delivery_error
    r_only = deliver_steps(RunState(delivery=PrKind.R_ONLY, lesson=lesson, counts=counts(r=1)), deps)
    assert not r_only.delivery_error and "not on origin/master yet" in r_only.caveats[0]
    assert git(repo, "log", "-1", "--format=%s", f"origin/{r_only.delivery_branch}").strip() == deliver.REPUBLISH_COMMIT


def test_a_fix_pr_reuses_the_pushed_fix_branch(repo):
    deps = deps_for(repo, allow=["pull_request"])            # no push needed: the fix branch is on origin
    git(repo, "checkout", "-q", "-b", "CVE-fixes_2026-12-04")
    git(repo, "push", "-q", "origin", "CVE-fixes_2026-12-04")
    state = deliver_steps(RunState(delivery=PrKind.FIX, fix_branch="CVE-fixes_2026-12-04", worktree=str(repo),
                                   pushed=True), deps)
    assert state.delivery_branch == "CVE-fixes_2026-12-04" and not state.delivery_error


def test_a_lesson_on_a_passed_fix_is_a_new_commit_pushed_to_the_fix_branch(repo):
    lesson = Lesson(kind="lesson", summary="a Prisma-needed row is never R", heading="## Python",
                    new_text="### Never R\nThe scanner lags.")
    deps = deps_for(repo, allow=["pull_request"])
    git(repo, "checkout", "-q", "-b", "CVE-fixes_2026-12-04")
    git(repo, "push", "-q", "origin", "CVE-fixes_2026-12-04")
    state = RunState(delivery=PrKind.FIX, fix_branch="CVE-fixes_2026-12-04", worktree=str(repo), pushed=True,
                     lesson=lesson, counts=counts())
    assert deliver._blocked(state, deps) == [deliver.Action.GIT_PUSH]        # the lesson needs a push
    deps = deps_for(repo, allow=["git_push", "pull_request"])
    state = deliver_steps(state, deps)
    assert not state.delivery_error and state.lesson.applied
    assert "Never R" in git(repo, "show", "origin/CVE-fixes_2026-12-04:prisma_graph/lessons_learned.md")
    assert git(repo, "rev-list", "--count", "origin/master..origin/CVE-fixes_2026-12-04").strip() == "1"


def pr_http(existing=None):
    http = FakeHttp()
    http.on("GET", PULLS + r"\?state=open&head=Blazemeter(:|%3A)CVE-fixes_2026-12-04",
            FakeResponse(body=[existing] if existing else []))
    http.on("POST", PULLS + "$", FakeResponse(status_code=201, body={"number": 77, "html_url": "https://pr/77"}))
    return http


def fix_state(**kw):
    findings = [finding("CVE-1", fixed=True), finding("CVE-2", label=Label.MAJOR_JUMP, pkg="ruby"),
                finding("CVE-3", label=Label.JMETER_GATLING, bucket=Bucket.NOT_ACTIONABLE, pkg="tika", sev="critical")]
    base = dict(delivery=PrKind.FIX, delivery_branch="CVE-fixes_2026-12-04", fix_branch="CVE-fixes_2026-12-04",
                gate=passed_gate(), counts=counts(x=2, y=1), findings=findings,
                branch_build=BranchBuild(number=700, result="SUCCESS"),
                review_note="reviewed by `review_fix` on m (2 turns): 0 comment(s)", recheck="done")
    return RunState(**{**base, **kw})


def test_the_pr_is_guarded_inside_the_client():
    from prisma_graph.guard import DryRunBlocked
    http = pr_http()
    with pytest.raises(DryRunBlocked):
        deliver.create_pr(fix_state(), deps_for(http=http))
    assert not http.posted()


def test_an_open_pr_for_the_branch_is_reused():
    http = pr_http(existing={"number": 5, "html_url": "https://pr/5"})
    out = deliver.create_pr(fix_state(), deps_for(http=http))
    assert out["pr_number"] == 5 and out["pr_kind"] is PrKind.FIX and not http.posted()


LABELS = r"api\.github\.com/repos/Blazemeter/taurus/issues/77/labels$"


def compare_http(label=None, pr=None):
    http = pr_http()
    if pr is not None:
        http.routes = [r for r in http.routes if r[0] != "POST"]
        http.on("POST", PULLS + "$", pr)
    http.on("POST", LABELS, label or FakeResponse(body=[{"name": "DO NOT MERGE"}]))
    return http


def test_a_comparison_pr_is_a_labelled_draft_with_its_own_title():
    http = compare_http()
    out = deliver.create_pr(fix_state(compare=True), deps_for(allow=["pull_request"], http=http))
    sent = http.kwargs[http.calls.index(("POST", "https://api.github.com/repos/Blazemeter/taurus/pulls"))]["json"]
    assert sent["draft"] is True and sent["title"] == "[graph] CVE fixes - 2026-12-04"
    assert sent["body"].startswith("Comparison run of the prisma_graph pipeline")
    assert http.kwargs[-1]["json"] == {"labels": ["DO NOT MERGE"]}
    assert out["pr_number"] == 77 and "caveats" not in out


def test_a_normal_pr_is_not_a_draft_and_gets_no_label():
    http = compare_http()
    deliver.create_pr(fix_state(), deps_for(allow=["pull_request"], http=http))
    assert "draft" not in http.kwargs[-1]["json"] and len(http.posted()) == 1


def test_a_label_github_refuses_leaves_the_draft_pr_and_a_caveat():
    http = compare_http(label=FakeResponse(403))
    out = deliver.create_pr(fix_state(compare=True), deps_for(allow=["pull_request"], http=http))
    assert out["pr_number"] == 77
    assert out["caveats"] == ["the DO NOT MERGE label could not be added to PR #77: HttpError: HTTP 403 on POST "
                              "https://api.github.com/repos/Blazemeter/taurus/issues/77/labels"]


def test_a_reused_pr_in_a_comparison_run_is_labelled_and_a_non_draft_is_reported():
    for draft, caveats in ((True, None), (False, ["PR #77 for CVE-fixes_2026-12-04 already existed and is not a "
                                                  "draft: it was reused as it is, not recreated"])):
        http = compare_http()
        http.routes = [r for r in http.routes if r[0] != "GET"]
        http.on("GET", PULLS, FakeResponse(body=[{"number": 77, "html_url": "https://pr/77", "draft": draft}]))
        out = deliver.create_pr(fix_state(compare=True), deps_for(allow=["pull_request"], http=http))
        assert out["pr_number"] == 77 and out.get("caveats") == caveats
        assert http.posted() == ["https://api.github.com/repos/Blazemeter/taurus/issues/77/labels"]


def test_a_comparison_dry_run_preview_says_draft_and_label():
    out = deliver.prepare_delivery(fix_state(compare=True), deps_for())
    assert out["log"][0] == "prepare_delivery: dry-run PR preview - title: [graph] CVE fixes - 2026-12-04 (draft, label DO NOT MERGE)"


def test_a_draft_github_refuses_falls_back_to_a_normal_labelled_pr():
    http = compare_http(pr=[FakeResponse(422), FakeResponse(status_code=201, body={"number": 77, "html_url": "https://pr/77"})])
    out = deliver.create_pr(fix_state(compare=True), deps_for(allow=["pull_request"], http=http))
    pulls = [k["json"] for (m, u), k in zip(http.calls, http.kwargs) if m == "POST" and u.endswith("/pulls")]
    assert pulls[0]["draft"] is True and "draft" not in pulls[1]
    assert pulls[0]["title"] == "[graph] CVE fixes - 2026-12-04"
    assert pulls[1]["title"] == "DO NOT MERGE - [graph] CVE fixes - 2026-12-04"
    assert out["pr_number"] == 77 and out["caveats"][0].startswith("the draft PR could not be created (HttpError: HTTP 422")
    assert http.kwargs[-1]["json"] == {"labels": ["DO NOT MERGE"]}


def test_when_the_draft_and_the_normal_pr_both_fail_both_reasons_are_reported():
    http = compare_http(pr=FakeResponse(422))
    with pytest.raises(RuntimeError, match=r"draft PR: HttpError: HTTP 422 .*; normal PR: HttpError: HTTP 422"):
        deliver.create_pr(fix_state(compare=True), deps_for(allow=["pull_request"], http=http))
    assert len(http.posted()) == 2


def test_a_normal_run_pr_failure_is_not_retried():
    from prisma_graph.clients import HttpError
    http = pr_http()
    http.routes = [r for r in http.routes if r[0] != "POST"]
    http.on("POST", PULLS + "$", FakeResponse(422))
    with pytest.raises(HttpError):
        deliver.create_pr(fix_state(), deps_for(allow=["pull_request"], http=http))
    assert len(http.posted()) == 1


def test_the_fix_pr_body_is_short_ascii_and_in_words():
    http = pr_http()
    out = deliver.create_pr(fix_state(), deps_for(allow=["pull_request"], http=http))
    assert out["pr_number"] == 77
    sent = http.kwargs[-1]["json"]
    title, body = sent["title"], sent["body"]
    assert title == "CVE fixes - 2026-12-04" and sent["base"] == "master" and sent["head"] == "CVE-fixes_2026-12-04"
    body.encode("ascii")
    # SKILL.md step 15: the fixable-in-taurus headline first (distinct CVEs, the deferred one stays in it),
    # the raw total only as the closing reconciliation line
    assert body.startswith("Fixable in taurus, this run: 2 detected -> 1 fixed (old version gone in branch scan #700)\n")
    assert "| CVE-1 | high | urllib3 | 2.8.0 | 2.9.0 | this PR - gone in branch build #700 |" in body
    assert "Fixable but did not land this run (1):\n- major-jump: ruby (1 CVE)" in body
    # not actionable is Z only: the deferred major jump is not counted again there
    assert "Not actionable in this repo (monitor only): 1\n" in body
    assert "| JMeter / Gatling bundled jars (out of scope) | 1 |" in body and "Only a new major version" not in body
    assert "Criticals this run: the only one is monitor-only JMeter/Gatling (tika)" in body
    assert body.rstrip().splitlines()[-1].startswith("(Raw scan rows, reconciliation only: baseline 3 -> branch 2.")
    assert "in the scan" not in body.splitlines()[0]
    assert not any(f" {letter} " in body for letter in ("X", "Y", "R", "Z"))
    assert len(body.splitlines()) < 30


def test_r_only_and_notes_only_bodies_never_claim_verification():
    deps = deps_for()
    r_state = RunState(delivery=PrKind.R_ONLY, counts=counts(r=1), gate=failed_gate(), fix_branch="CVE-fixes_2026-12-03",
                       findings=[finding("CVE-5", label=Label.REBUILD_CLEARABLE, pkg="openssl", detail="published 12-03")])
    title, body = deliver.pr_text(r_state, deps)
    assert title.startswith("Republish to clear rebuild-clearable CVEs")
    assert "CVE-5 openssl 1.0: published 12-03" in body and "no branch-build verification" in body
    assert "expected to clear the 1 rebuild-clearable CVE below" in body
    assert "CVE-fixes_2026-12-03` stays pushed and unmerged" in body
    lesson = Lesson(kind="lesson", summary="bump both copies → always", new_text="x")
    title, body = deliver.pr_text(RunState(delivery=PrKind.NOTES_ONLY, counts=counts(), lesson=lesson,
                                           gate=failed_gate()), deps)
    assert title == "CVE scan notes - 2026-12-04: bump both copies -> always"
    assert "fixes nothing and clears nothing" in body and "Verified" not in body


def test_a_unit_test_rejection_leads_the_body_with_its_reason():
    lesson = Lesson(kind="lesson", summary="s", new_text="x")
    state = RunState(delivery=PrKind.NOTES_ONLY, counts=counts(), lesson=lesson, unit_test_reject=True,
                     stop_reason="unit tests failed: test_x (see https://jenkins.internal/job/1)")
    _, body = deliver.pr_text(state, deps_for())
    first = body.splitlines()[0]
    assert first.startswith("A fix was attempted and the unit tests rejected it: unit tests failed: test_x")
    assert "https://" not in body and "stays pushed" not in body


def test_the_review_line_counts_only_applied_changes():
    from prisma_graph.state import ReviewComment
    review = [ReviewComment(id="1", file="f", severity="minor", issue="i", decision="change", outcome="applied (ok)"),
              ReviewComment(id="2", file="f", severity="minor", issue="i", decision="change", outcome="reverted: red")]
    _, body = deliver.pr_text(fix_state(review=review), deps_for())
    assert "Review: independent review step on m: 2 comment(s), 1 applied." in body      # the model that reviewed


# ---------------------------------------------------------------------------------- the graph and the report

def test_the_graph_delivers_an_r_only_pr_end_to_end(repo, monkeypatch):
    from prisma_graph import graph
    from prisma_graph.tests.helpers import run_graph
    http = FakeHttp()
    http.on("GET", PULLS + r"\?state=open", FakeResponse(body=[]))
    http.on("POST", PULLS + "$", FakeResponse(status_code=201, body={"number": 78, "html_url": "https://pr/78"}))
    deps = deps_for(repo, allow=["git_push", "pull_request"], http=http)
    for name in list(graph.NODES):
        if name not in graph.DELIVERY and name != "report":
            monkeypatch.setitem(graph.NODES, name, lambda state, deps: {})
    monkeypatch.setitem(graph.NODES, "recount", lambda state, deps: {"counts": counts(r=1), "findings": [
        finding("CVE-5", label=Label.REBUILD_CLEARABLE, pkg="openssl", detail="published after the build")]})
    state, _ = run_graph(deps)
    assert state.pr_number == 78 and state.pr_kind is PrKind.R_ONLY and not state.delivery_error
    assert http.kwargs[-1]["json"]["head"] == "CVE-fixes_2026-12-04"
    assert f"refs/heads/CVE-fixes_2026-12-04" in git(repo, "ls-remote", "origin")
    assert any("PR #78 r-only https://pr/78" in line for line in state.log)


def test_delivery_errors_go_to_the_report_and_keep_the_run_stop_reason(monkeypatch):
    from prisma_graph.tests.helpers import run_graph
    deps = deps_for(llm=FakeLLM({"write_lesson": RuntimeError("down")}), allow=["git_push", "pull_request"])
    monkeypatch.setattr(deliver.gitops, "git", lambda *a, **k: "")
    monkeypatch.setattr(deliver.gitops, "next_branch_name", lambda *a, **k: (_ for _ in ()).throw(RuntimeError("no git")))
    from prisma_graph import graph
    calls = []
    for name in list(graph.NODES):
        if name not in graph.DELIVERY and name != "report":
            monkeypatch.setitem(graph.NODES, name, lambda state, deps, _n=name: calls.append(_n) or {})
    # the failure arrives at recount, the way a failed gate reaches it
    monkeypatch.setitem(graph.NODES, "recount", lambda state, deps: {
        "gate": failed_gate(), "counts": counts(r=2), "stop_reason": "the decision gate failed"})
    state, _ = run_graph(deps)
    assert state.delivery is PrKind.R_ONLY and "no git" in state.delivery_error
    assert state.stop_reason == "the decision gate failed"
    assert any("R-only PR not opened" in line or "r-only PR not opened" in line for line in state.log)


def test_report_lists_out_of_scope_manual_and_summary():
    findings = [finding("CVE-3", label=Label.JMETER_GATLING, bucket=Bucket.NOT_ACTIONABLE, pkg="tika", sev="critical"),
                finding("CVE-4", label=Label.DOTNET_NO_SERVICING, bucket=Bucket.NOT_ACTIONABLE, pkg="Pkcs"),
                finding("CVE-6", bucket=Bucket.NOT_ACTIONABLE, label=Label.NO_RELEASED_PATCH, pkg="dpkg",
                        note="suppression candidate: not vulnerable")]
    state = fix_state(findings=findings + fix_state().findings[:2], pr_number=77, pr_url="https://pr/77",
                      slack_note="posted to C1")
    lines = report.report(state, deps_for())["log"]
    text = "\n".join(lines)
    assert "JMETER / GATLING - NOT FIXED" in text and "1 critical" in text
    assert "MANUAL INTERVENTION REQUIRED" in text and "CVE-4" in text and "CVE-6" in text
    assert "PR #77 fix https://pr/77" in text and "Jira: not part of the graph yet" in text
    assert "Slack: posted to C1" in text
    assert "CVE-1: urllib3 2.8.0 -> 2.9.0" in text
    assert "Not fixable now - a fix exists but is blocked (1 CVEs):" in text
    assert "ruby (1 CVE, major-jump): Only a new major version has the fix" in text
    assert "Not fixable in this repo: 1 (monitor only); criticals this run: 1 finding (jmeter-gatling)" in text
    # SKILL.md step 19's headline: distinct CVEs, the deferred ruby CVE stays in X; the raw total never leads
    assert "report: Fixable in taurus (this run): 2 detected -> 1 fixed (old version gone in branch scan #700)\n" in text
    assert "in the scan" not in text and "not re-checked" not in text


def test_report_says_what_to_change_for_a_broken_step():
    lesson = Lesson(kind="process", summary="the gate compares the wrong copy",
                    new_text="Compare the copy under\n/usr/local/lib, not the distro one.")
    text = "\n".join(report.report(fix_state(lesson=lesson), deps_for())["log"])
    assert "Code change needed (not a notes entry): the gate compares the wrong copy" in text
    assert "what to change: Compare the copy under /usr/local/lib, not the distro one." in text


# ---------------------------------------------------------------- a lesson never costs a verified fix PR

def _pushed_fix_branch(repo, lesson):
    git(repo, "checkout", "-q", "-b", "CVE-fixes_2026-12-04")
    git(repo, "push", "-q", "origin", "CVE-fixes_2026-12-04")
    return RunState(delivery=PrKind.FIX, fix_branch="CVE-fixes_2026-12-04", worktree=str(repo), pushed=True,
                    lesson=lesson, counts=counts())


def test_a_lesson_that_cannot_be_committed_on_a_fix_pr_is_a_caveat(repo):
    lesson = Lesson(kind="lesson", summary="s", heading="## Python", old_text="no such entry", new_text="### X\nY")
    state = deliver_steps(_pushed_fix_branch(repo, lesson), deps_for(repo, allow=["git_push", "pull_request"]))
    assert not state.delivery_error and not state.lesson.applied
    assert any("entry to replace" in c for c in state.caveats)
    assert git(repo, "rev-list", "--count", "origin/master..origin/CVE-fixes_2026-12-04").strip() == "0"
    body = deliver.pr_text(fix_state(lesson=state.lesson), deps_for(repo))[1]
    assert "Lesson recorded" not in body
    assert "Lesson recorded" in deliver.pr_text(fix_state(lesson=state.lesson), deps_for(repo), preview=True)[1]


def test_a_lesson_push_that_fails_on_a_fix_pr_is_a_caveat(repo):
    lesson = Lesson(kind="lesson", summary="s", heading="## Python", new_text="### A new entry\nY")
    state = _pushed_fix_branch(repo, lesson)
    git(repo, "remote", "set-url", "--push", "origin", str(repo / "no-such-origin.git"))
    state = deliver_steps(state, deps_for(repo, allow=["git_push", "pull_request"]))
    assert not state.delivery_error and not state.lesson.applied
    assert any("could not be pushed" in c for c in state.caveats)
    assert "A new entry" not in (repo / LESSONS_REL).read_text()
    assert git(repo, "rev-parse", "HEAD") == git(repo, "rev-parse", "origin/CVE-fixes_2026-12-04")


def test_the_same_lesson_title_is_never_added_twice():
    title = next(l for l in LESSONS.read_text().splitlines() if l.startswith("### "))
    out = deliver.write_lesson(RunState(gate=failed_gate()),
                               deps_for(llm=FakeLLM({"write_lesson": lesson_answer(new_text=f"{title}\nagain")})))
    assert "lesson" not in out and "already in the file" in out["caveats"][0]


def test_a_lesson_without_a_fix_pr_or_r_gets_a_notes_only_pr():
    lesson = Lesson(kind="lesson", summary="s", heading="## Python", new_text="### X\nY")
    out = deliver.decide_delivery(RunState(gate=GateResult(outcome="runtime-patch-only"), lesson=lesson,
                                           counts=counts()), deps_for())
    assert out["delivery"] is PrKind.NOTES_ONLY


def test_the_fix_pr_body_says_why_each_blocked_fix_waits_and_what_can_be_removed():
    from prisma_graph.state import PruneCheck
    findings = [finding("CVE-1", fixed=True),
                finding("CVE-2", label=Label.MAJOR_JUMP, pkg="urwid", note="r-gate x; plan: urwid 4 drops modules "
                        "bzt/modules/console.py imports"),
                finding("CVE-3", label=Label.JMETER_GATLING, bucket=Bucket.NOT_ACTIONABLE, pkg="tika")]
    checks = [PruneCheck(line=64, marker=" TODO: remove upgrade of npm to npm@11 when glob >= 10.5.0", verdict="met",
                         evidence="Node 22.24.0 bundles npm 10.9.9 | glob ^10.5.0"),
              PruneCheck(line=292, marker=" remove when ruby bundles json", verdict="not-met")]
    body = deliver.pr_text(fix_state(findings=findings, prune_checks=checks), deps_for())[1]
    assert "- major-jump: urwid (1 CVE): urwid 4 drops modules bzt/modules/console.py imports" in body
    assert "- base Dockerfile line 64: TODO: remove upgrade of npm to npm@11 when glob >= 10.5.0 - Node 22.24.0 " \
           "bundles npm 10.9.9 / glob ^10.5.0" in body
    assert "line 292" not in body and body.isascii()


def test_jmeter_gatling_is_counted_per_jar_copy():
    """Build #17: the same netty CVE in Gatling's jar and in a JMeter driver jar is two findings."""
    rows = [Finding(cve_id="CVE-N", severity="critical", package="io.netty_netty-handler", version=v, path=p,
                    classification=Classification(bucket=Bucket.NOT_ACTIONABLE, category="none",
                                                  label=Label.JMETER_GATLING))
            for v, p in (("4.1.92", "/root/.bzt/gatling-taurus/3.9.5/lib/netty-handler.jar"),
                         ("4.1.77", "/root/.bzt/jmeter-taurus/5.5/lib/neo4j-java-driver.jar"))]
    head = report.out_of_scope(rows)[0]
    assert "2 findings, 1 distinct CVE (2 critical)" in head


def test_every_blocked_package_is_named_and_evidence_gives_the_reason_without_a_plan_note():
    rows = [finding(f"CVE-T{i}", label=Label.UPSTREAM_NOT_BUNDLED, pkg="tar", detail="npm 11.21.3 still bundles tar")
            for i in range(3)]
    rows += [finding(f"CVE-{p}", label=Label.UPSTREAM_NOT_BUNDLED, pkg=p, detail=f"npm bundles {p}")
             for p in ("glob", "minimatch", "undici", "zlib")]
    body = deliver.pr_text(fix_state(findings=[finding("CVE-1", fixed=True)] + rows), deps_for())[1]
    assert "Fixable but did not land this run (7):\n- upstream-not-bundled: tar (3 CVEs): npm 11.21.3 still bundles " \
           "tar\n- upstream-not-bundled: glob (1 CVE): npm bundles glob\n" in body
    assert "- upstream-not-bundled: zlib (1 CVE): npm bundles zlib" in body      # every package with its reason
    assert deliver._cut("one two three four", 9) == "one two..."


def _steps(state):
    import re
    lines = [l[len("report: "):] for l in report.report(state, deps_for())["log"]]
    if "  Next steps:" not in lines:
        return None
    block = lines[lines.index("  Next steps:") + 1:]
    return [l.strip() for l in block if re.match(r"\s+(\d+\.|-) ", l)]


def test_next_steps_are_numbered_from_one_and_need_a_pr_to_mention_a_merge():
    """Build #18: with no PR the report listed only '2. After a merge, re-run the scan'."""
    import re
    assert _steps(fix_state(delivery=None, gate=None, pr_number=None, findings=[], counts=counts())) is None
    steps = _steps(fix_state(pr_number=42))
    assert [int(re.match(r"(\d+)\.", s).group(1)) for s in steps] == [1, 2]
    assert steps[0].startswith("1. Review and merge PR #42") and steps[1].startswith("2. After a merge")
    # a failed gate with no PR: the bullet only, no numbered step
    [only] = _steps(fix_state(delivery=None, gate=failed_gate(), pr_number=None, findings=[]))
    assert only.startswith("-  No fix PR") and "PR below" not in only
    # manual items with no PR: they are step 1, not 3
    dotnet = finding("CVE-9", label=Label.DOTNET_NO_SERVICING, bucket=Bucket.NOT_ACTIONABLE, pkg="pkcs")
    assert _steps(fix_state(delivery=None, gate=None, pr_number=None, findings=[dotnet]))[0].startswith("1. Address")
    # a failed gate with a lesson PR: the bullet sits right above the PR's step 1
    lesson_pr = _steps(fix_state(gate=failed_gate(), delivery=PrKind.NOTES_ONLY, pr_number=7))
    assert lesson_pr[0].startswith("-  No fix PR") and "the PR below carries the lesson" in lesson_pr[0]
    assert lesson_pr[1].startswith("1. Merging PR #7")
    # an R-only PR without a lesson does not claim to carry one
    r_only = _steps(fix_state(gate=failed_gate(), delivery=PrKind.R_ONLY, pr_number=8))
    assert "carries the lesson" not in r_only[0] and r_only[1].startswith("1. Merge PR #8")


# ---------------------------------------------------------------- reporting truth

def test_a_failed_gate_lists_no_fixed_cve_and_says_the_landed_fixes_did_not_ship():
    glob = verdict("not-landed").model_copy(update={"package": "glob", "cves": ["CVE-7"], "old_version": "10.4.5",
                                                    "target_version": "10.5.0", "group": "g7"})
    state = fix_state(gate=GateResult(outcome="failed", fixes=[verdict(), glob], reason="glob 10.4.5 still installed"),
                      findings=[finding("CVE-1"), finding("CVE-7", label=Label.NOT_LANDED, pkg="glob")],
                      delivery=None, counts=counts(x=2, y=0))
    text = "\n".join(report.summary(state, deps_for()))
    assert ("Fixable in taurus (this run): 2 detected -> 0 fixed (the decision gate failed: fixes for 1 CVE were "
            "attempted and ship in no PR)") in text
    assert "Fixed: none - the decision gate failed, so no fix ships" in text
    assert "Attempted, did not ship (landed in the rejected branch build #700, not in any PR):" in text
    assert text.count("CVE-1: urllib3") == 1 and "Fixed (in PR" not in text
    assert "CVE-7: glob - not-landed" in text and "unlabelled" not in text


def test_a_landed_cve_with_another_copy_still_open_is_not_listed_as_fixed():
    state = fix_state()
    state.findings.append(finding("CVE-1", pkg="requests"))
    assert "Fixed (in PR" not in "\n".join(report.summary(state, deps_for()))


def test_one_rebuild_copy_and_one_major_jump_copy_of_a_cve_is_not_r_anywhere():
    """SKILL.md: R is what a rebuild actually clears; the major-jump copy keeps the CVE open."""
    from prisma_graph.classify import count
    from prisma_graph.outcomes import outcomes
    rows = [finding("CVE-5", label=Label.REBUILD_CLEARABLE, pkg="libx", sev="critical"),
            finding("CVE-5", label=Label.MAJOR_JUMP, pkg="jackson")]
    state = RunState(findings=rows, counts=count((f, f.classification) for f in rows), recheck="done")
    assert state.counts.rebuild_clearable == 0 and outcomes(state).rebuild == 0
    out = decide(state)
    assert out["delivery"] is None and out["republish_note"] == ""          # no R-only PR
    text = "\n".join(report.summary(state, deps_for()))
    assert "Rebuild-clearable" not in text
    assert "Rebuild-clearable" not in "\n".join(outcomes(state, use_scan=False).summary_lines())   # the PR agrees


def test_counts_that_were_never_re_checked_are_labelled_in_the_report():
    state = RunState(findings=fix_state().findings, counts=counts(x=2), stop_reason="osv_recheck failed: down")
    assert "(counts not re-checked: the run stopped before the pre-PR re-check)" in \
        "\n".join(report.report(state, deps_for())["log"])


# ---------------------------------------------------------------- step-6 lessons: met removal conditions, re-check

def met_check():
    from prisma_graph.state import PruneCheck
    return PruneCheck(line=64, marker=" remove the npm@11 upgrade when Node 22's npm bundles glob >= 10.5.0",
                      cves=["CVE-7"], verdict="met", evidence="Node 22.24.0 ships npm 10.9.9 with glob ^10.5.0",
                      sources=["https://nodejs.org/dist/index.json"])


def test_a_met_removal_condition_is_a_lesson_and_a_notes_only_pr_when_nothing_was_fixed(repo):
    """SKILL.md step 6: a recorded condition already met is a lesson reachable with nothing fixed;
    with R = 0 it is a notes-only PR, with R > 0 the R-only PR carries it - one PR either way."""
    from prisma_graph.state import PruneCheck
    llm = FakeLLM({"write_lesson": lesson_answer(summary="the npm@11 upgrade can go", heading="## OS packages",
                                                 new_text="### npm@11 upgrade\nNode 22's npm bundles glob 10.5.0: "
                                                          "remove the upgrade.")})
    state = RunState(counts=counts(r=0), prune_checks=[met_check(), PruneCheck(line=9, marker="m", verdict="not-met")])
    out = deliver.write_lesson(state, deps_for(llm=llm))
    sent = llm.calls[0][1][1][1]
    assert "temporary_fixes_whose_removal_condition_is_met" in sent and "glob ^10.5.0" in sent
    assert "rejected_by" not in sent and '"m"' not in sent                  # a not-met check is not a fact
    state = state.model_copy(update=out)
    decided = decide(state)
    assert decided["delivery"] is PrKind.NOTES_ONLY and "no_pr_note" not in decided
    assert decide(state.model_copy(update={"counts": counts(r=1)}))["delivery"] is PrKind.R_ONLY
    state = deliver_steps(state.model_copy(update=decided), deps_for(repo, allow=["git_push", "pull_request"]))
    assert state.delivery_branch == "CVE-notes_2026-12-04" and state.lesson.applied
    assert "### npm@11 upgrade" in git(repo, "show", f"origin/{state.delivery_branch}:{deliver.LESSONS_REL}")


def test_a_met_removal_condition_already_in_the_lessons_is_not_given_again(tmp_path, monkeypatch):
    """prune_check is report-only, so a met marker stays met every run: once lessons_learned.md records
    its condition (and its package, when the marker names one) no notes-only PR is opened for it again."""
    from prisma_graph.state import PruneCheck
    lessons = tmp_path / "lessons_learned.md"
    lessons.write_text("## OS packages\n\n### npm@11 upgrade\nThe condition \"Node 22's npm bundles\n"
                       "`glob` >= 10.5.0\" is met: remove the upgrade.\n")
    monkeypatch.setattr(deliver, "LESSONS", lessons)
    llm = FakeLLM({})
    out = deliver.write_lesson(RunState(counts=counts(r=0), prune_checks=[met_check()]), deps_for(llm=llm))
    assert llm.calls == [] and "lesson" not in out
    assert "already in lessons_learned.md, not given again: line 64" in out["log"][0]
    assert decide(RunState(counts=counts(r=0), prune_checks=[met_check()]).model_copy(update=out))["delivery"] is None
    # a quoted package must be recorded too, and every marker of a block
    text = lessons.read_text()
    assert deliver.recorded(' remove "glob" when Node 22\'s npm bundles glob >= 10.5.0', text + " glob")
    assert not deliver.recorded(' remove "semver" when Node 22\'s npm bundles glob >= 10.5.0', text)
    assert not deliver.recorded(met_check().marker + " / remove x when y holds.", text)
    assert not deliver.recorded(" remove when something else happens", text)
    # the condition and the package must be recorded in the same `### ` entry
    split = ("## OS packages\n\n### glob\nglob is bundled.\n\n### npm@11 upgrade\nThe condition \"Node 22's npm "
             "bundles >= 10.5.0\" is met.\n")
    marker = ' remove "glob" when Node 22\'s npm bundles >= 10.5.0'
    assert not deliver.recorded(marker, split)
    assert deliver.recorded(marker, split.replace("is met.", "is met: remove the glob fix."))
    # text outside every `### ` entry (a section intro) records nothing
    assert not deliver.recorded(marker, "## glob: Node 22's npm bundles >= 10.5.0\n")


def test_a_misclassification_found_at_the_pre_pr_recheck_reaches_the_lesson_step():
    llm = FakeLLM({"write_lesson": lesson_answer(summary="the feed's esm pocket hides a security fix")})
    wrong = ["libfoo 1.0-1 (CVE-8): first pass: not actionable (category none); re-check: fixable - released in "
             "noble-security 1.0-1ubuntu0.1"]
    out = deliver.write_lesson(RunState(counts=counts(), recheck_misclassified=wrong), deps_for(llm=llm))
    sent = llm.calls[0][1][1][1]
    assert "misclassified_found_at_the_pre_pr_recheck" in sent and "noble-security" in sent
    assert out["lesson"].summary == "the feed's esm pocket hides a security fix"


def test_a_lesson_step_that_declines_leaves_no_pr():
    """Timing (a fix published between the two passes) or a condition the marker already carries
    is not a lesson: the model declines, and a run with nothing fixed and R = 0 opens no PR."""
    llm = FakeLLM({"write_lesson": {"decision": "none", "why": "timing: published after the first pass"}})
    state = RunState(counts=counts(r=0), prune_checks=[met_check()],
                     recheck_misclassified=["libfoo 1.0-1 (CVE-8): first pass: not actionable; re-check: fixable"])
    out = deliver.write_lesson(state, deps_for(llm=llm))
    assert "lesson" not in out and "caveats" not in out and len(llm.calls) == 1
    assert decide(state.model_copy(update=out))["delivery"] is None
    assert "timing" in deliver.LESSON_SYSTEM and "removal condition" in deliver.LESSON_SYSTEM


def test_an_undelivered_lesson_prints_its_full_text_in_the_report():
    """SKILL.md step 15: when the push fails, the lesson text itself must survive in the console."""
    lesson = Lesson(kind="lesson", summary="bump both urllib3 copies", heading="## Python",
                    old_text="### Old entry\nold rule\n", new_text="### Old entry\nBump both copies.\nRe-check: x.")
    state = RunState(findings=[finding("CVE-1")], counts=counts(), recheck="done", lesson=lesson,
                     delivery=PrKind.NOTES_ONLY, delivery_error="push_delivery failed: rejected")
    text = "\n".join(report.summary(state, deps_for()))
    assert "bump both urllib3 copies (NOT delivered" in text and "section: ## Python" in text
    assert "      old rule" in text and "      Bump both copies." in text and "      Re-check: x." in text
    # delivered: the summary line only
    done = state.model_copy(update={"lesson": lesson.model_copy(update={"applied": True}), "pr_number": 9,
                                    "pr_url": "https://x/9", "delivery_error": None})
    text = "\n".join(report.summary(done, deps_for()))
    assert "Lesson recorded: bump both urllib3 copies" in text and "Bump both copies." not in text


# ---------------------------------------------------------------- the PR body (SKILL.md step 15)

def test_an_r_only_body_states_the_count_in_words_and_lists_every_finding_or_says_how_many_more():
    rows = [finding(f"CVE-R{i:03}", label=Label.REBUILD_CLEARABLE, pkg=f"lib{i}", detail="published after the build")
            for i in range(30)]
    body = deliver.pr_text(RunState(delivery=PrKind.R_ONLY, counts=counts(x=30, r=30), findings=rows,
                                    recheck="done"), deps_for())[1]
    assert "expected to clear the 30 rebuild-clearable CVEs below" in body
    assert all(f"- CVE-R{i:03} lib{i} 1.0" in body for i in range(30))          # no silent cut at 25
    assert "- rebuild-clearable: 30 CVEs, listed above" in body
    many = [finding(f"CVE-M{i:03}", label=Label.REBUILD_CLEARABLE, pkg=f"m{i}") for i in range(deliver.R_LIST_CAP + 5)]
    body = deliver.pr_text(RunState(delivery=PrKind.R_ONLY, counts=counts(r=len(many)), findings=many), deps_for())[1]
    assert "- ... and 5 more (see the run report)" in body


def test_a_body_over_githubs_limit_is_cut_with_a_note():
    rows = [finding(f"CVE-B{i:04}", label=Label.MAJOR_JUMP, pkg=f"pkg{i}", note="plan: " + "why " * 60)
            for i in range(400)]
    body = deliver.pr_text(fix_state(findings=fix_state().findings + rows), deps_for())[1]
    assert len(body) <= deliver.GITHUB_BODY_MAX and body.endswith("the run report has the rest)\n")


def test_criticals_that_are_not_jmeter_gatling_are_named():
    rows = fix_state().findings + [finding("CVE-C", label=Label.MAJOR_JUMP, pkg="jackson", sev="critical")]
    body = deliver.pr_text(fix_state(findings=rows), deps_for())[1]
    assert "Criticals this run: 2; not monitor-only JMeter/Gatling: CVE-C jackson 1.0 (major-jump)." in body
    assert "Criticals this run: none." in deliver.pr_text(fix_state(findings=fix_state().findings[:2]), deps_for())[1]


def test_inconclusive_feed_lookups_manual_items_and_review_decisions_are_in_the_body():
    from prisma_graph.state import Evidence, Pending, ReviewComment
    feed = Evidence(kind=Pending.UBUNTU_FEED, verdict="inconclusive", detail="did not resolve")
    stuck = finding("CVE-U", label=Label.NO_RELEASED_PATCH, bucket=Bucket.NOT_ACTIONABLE, pkg="krb5")
    stuck.classification.evidence = [feed]
    resolved = finding("CVE-V", label=Label.NO_RELEASED_PATCH, bucket=Bucket.NOT_ACTIONABLE, pkg="perl")
    resolved.classification.evidence = [feed, Evidence(kind=Pending.UBUNTU_FEED, verdict="no-fix", detail="needed")]
    dotnet = finding("CVE-D", label=Label.DOTNET_NO_SERVICING, bucket=Bucket.NOT_ACTIONABLE, pkg="Pkcs")
    csv = finding("CVE-S", label=Label.MAJOR_JUMP, pkg="csv-parse",
                  note="suppression candidate (lessons_learned.md: csv-parse); plan: 4 -> 7 breaks Newman")
    review = [ReviewComment(id="1", file="Dockerfile", line=9, severity="critical", issue="marker names the wrong parent",
                            decision="keep", justification="newman pins it exactly; the marker is right"),
              ReviewComment(id="2", file="Dockerfile", severity="important", issue="wrap the line", decision="change",
                            justification="house style", outcome="applied (ok)"),
              ReviewComment(id="3", file="Dockerfile", severity="minor", issue="a nit", decision="keep")]
    state = fix_state(findings=fix_state().findings + [stuck, resolved, dotnet, csv], review=review,
                      review_verdict="not-ready", review_summary="the marker looks wrong")
    body = deliver.pr_text(state, deps_for())[1]
    assert "Caveat on the counts: 1 of 2 Ubuntu feed lookups stayed INCONCLUSIVE" in body
    assert "The following CVEs require manual intervention" in body
    assert "- CVE-D (high): Pkcs 1.0 - dotnet-no-servicing" in body
    assert "- CVE-S (high): csv-parse 1.0 - suppression candidate" in body
    assert "- Kept as is [critical] Dockerfile:9: marker names the wrong parent - newman pins it exactly" in body
    assert "- Applied [important] Dockerfile: wrap the line - house style" in body and "a nit" not in body
    assert "- The reviewer judged the commit not ready to merge: the marker looks wrong." in body


def test_a_fix_the_gate_rejected_is_not_landed_with_its_reason_in_an_r_only_body():
    landed_then_rejected = GateResult(outcome="failed", fixes=[verdict(), verdict("not-landed").model_copy(
        update={"package": "glob", "cves": ["CVE-7"], "group": "g7"})], reason="glob still installed")
    rows = [finding("CVE-1"), finding("CVE-7", label=Label.NOT_LANDED, pkg="glob", note="glob still installed"),
            finding("CVE-5", label=Label.REBUILD_CLEARABLE, pkg="openssl")]
    body = deliver.pr_text(RunState(delivery=PrKind.R_ONLY, counts=counts(x=3, r=1), gate=landed_then_rejected,
                                    findings=rows, recheck="done"), deps_for())[1]
    assert "Fixable in taurus, this run: 3 detected -> 0 fixed (the decision gate failed" in body
    assert "Fixable but did not land this run (3):" in body
    assert "- not-landed: urllib3 (1 CVE): landed in the branch the decision gate rejected; ships in no PR" in body
    assert "- not-landed: glob (1 CVE): glob still installed" in body


def test_the_report_gives_each_not_landed_row_a_detail_and_the_merge_step_the_total_change():
    state = fix_state(findings=fix_state().findings + [finding("CVE-7", label=Label.NOT_LANDED, pkg="glob",
                                                              note="branch build #700 still has 10.4.5")],
                      pr_number=42)
    text = "\n".join(report.summary(state, deps_for()))
    assert "CVE-7: glob - not-landed\n      branch build #700 still has 10.4.5" in text
    assert "1. Review and merge PR #42 (fixed versions verified gone in branch scan #700; total change: 4 -> 0 " \
           "scan rows)" in text
