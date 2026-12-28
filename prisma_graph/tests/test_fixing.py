"""Phase 4b/4c: branch + worktree, appliers, the edit agent, the diff guard, unit tests,
coverage gate, local commit. Real git against temp repos; docker / tests / the model scripted."""
import re
import subprocess
from datetime import date
from pathlib import Path

import pytest
from langchain_core.messages import AIMessage

from prisma_graph.classify import classify
from prisma_graph.fixes import gitops
from prisma_graph.fixes.edit_agent import AgentTools, run_edit_agent
from prisma_graph.nodes import deliver, fixing
from prisma_graph.state import Finding, FixType, Label, PlannedFix, Recipe, RunState
from prisma_graph.tests.fakes import FIXTURES, FakeLLM, Shell, git_repo
from prisma_graph.tests.test_appliers import SEMVER_MARKER, SEMVER_PINNERS as PINNERS
from prisma_graph.tests.helpers import make_deps

REPO_FILES = {rel: (FIXTURES / "repo" / rel).read_text()
              for rel in ("Dockerfile", "requirements.txt", "bzt/modules/services.py", "bzt/modules/javascript.py")}


@pytest.fixture
def repo(tmp_path):
    return git_repo(tmp_path, REPO_FILES)


def deps_for(repo, shell=None, llm=None):
    from prisma_graph.tests.fakes import ruby_world
    deps = make_deps(run=shell or Shell(), llm=llm, http=ruby_world())
    deps.repo_root = repo
    return deps


def plan(recipe, package, target, path="", fix_type=FixType.PYTHON_REQUIREMENTS, version="1.0", cves=("CVE-1",)):
    return PlannedFix(group=f"{fix_type.value}|{package}|{version}|{path}", fix_type=fix_type, package=package,
                      version=version, path=path, cves=list(cves), recipe=recipe, target_version=target, reason="r")


def prepared(repo, deps, *plans, findings=()):
    findings = list(findings)
    for p in plans:   # a Ruby bump is checked against the advisory's fix (fixes/targets.py)
        if p.recipe is Recipe.RUBY_VERSION_BUMP and not any(f.package == p.package for f in findings):
            row = Finding(cve_id=p.cves[0], severity="high", package=p.package, version=p.version,
                          fix_status="fixed in 2.19.9", path="/usr/local/rbenv/versions/3.4.13/lib/ruby/gems/3.4.0/"
                          "specifications/default")
            findings.append(row.model_copy(update={"classification": classify(row)}))
    out = fixing.prepare_branch(RunState(), deps)
    return RunState(fix_plan=list(plans), findings=list(findings), fix_branch=out["fix_branch"],
                    worktree=out["worktree"])


def git(repo, *args):
    return subprocess.run(["git", *args], cwd=repo, capture_output=True, text=True).stdout


# ---------------------------------------------------------------- step 8

def test_branch_name_and_worktree(repo):
    deps = deps_for(repo)
    out = fixing.prepare_branch(RunState(), deps)
    today = deps.now().date().isoformat()
    assert out["fix_branch"] == f"CVE-fixes_{today}"
    assert (repo / ".worktrees" / out["fix_branch"] / "Dockerfile").exists()


def test_a_comparison_run_takes_its_own_branch_name(repo):
    deps = deps_for(repo)
    out = fixing.prepare_branch(RunState(compare=True), deps)
    assert out["fix_branch"] == f"CVE-fixes-graph_{deps.now().date().isoformat()}"


def test_branch_name_takes_a_suffix_when_the_name_exists_on_origin(repo):
    today = make_deps().now().date().isoformat()
    git(repo, "push", "-q", "origin", f"master:refs/heads/CVE-fixes_{today}")
    assert gitops.next_branch_name(subprocess.run, repo, "CVE-fixes", date.fromisoformat(today)) == f"CVE-fixes_{today}-2"


# ---------------------------------------------------------------- appliers through the node

def test_requirements_pin_is_applied_in_the_worktree_only(repo):
    deps = deps_for(repo)
    state = prepared(repo, deps, plan(Recipe.REQUIREMENTS_PIN, "urllib3", "2.9.0"))
    out = fixing.apply_fixes(state, deps)
    [a] = out["applied"]
    assert a.outcome == "applied" and a.files == ["requirements.txt"]
    assert "urllib3==2.9.0" in (repo / ".worktrees" / state.fix_branch / "requirements.txt").read_text()
    assert "urllib3==2.8.0" in (repo / "requirements.txt").read_text()       # the main checkout is untouched


def test_os_fix_runs_the_dead_name_sweep_and_reports_dead_entries(repo):
    shell = Shell({"docker run": lambda cmd, cwd: (0, "DEAD:libgnutls30\n")})
    deps = deps_for(repo, shell)
    row = Finding(cve_id="CVE-9", severity="high", package="foo", version="1.0-1", fix_status="fixed in 1.0-2",
                  path="/var/lib/dpkg/status")
    row = row.model_copy(update={"classification": classify(row).model_copy(update={"binaries": ["libfoo1"]})})
    state = prepared(repo, deps, plan(Recipe.OS_ONLY_UPGRADE, "foo", "1.0-2", "/var/lib/dpkg/status",
                                      FixType.OS_PACKAGE, "1.0-1", ["CVE-9"]), findings=[row])
    out = fixing.apply_fixes(state, deps)
    assert out["applied"][0].outcome == "applied"
    assert out["caveats"] == ["--only-upgrade block has dead names (apt cannot resolve them): libgnutls30"]
    text = (repo / ".worktrees" / state.fix_branch / "Dockerfile").read_text()
    assert "        libfoo1 \\\n        coreutils && \\" in text and "#   libfoo1 (foo):" in text


def test_an_exactly_pinned_os_binary_goes_gate_plan_apply_and_the_pin_is_raised(tmp_path):
    """slice2 #41: the OS gate said needs-fix for a pinned binary with no binaries, and the applier
    refused. Now the gate records the pin, the plan may only raise it, and the applier does."""
    from prisma_graph.nodes import plan as plan_node
    from prisma_graph.nodes.evidence_ubuntu import os_r_gate
    from prisma_graph.tests.test_evidence_os_runtime import BUILD, gate_row, pinned_world
    files = dict(REPO_FILES, Dockerfile=REPO_FILES["Dockerfile"].replace(
        "        ca-certificates \\\n", "        ca-certificates \\\n        libheif1=1.17.6-1ubuntu4.6 \\\n", 1))
    repo = git_repo(tmp_path, files)
    decisions = [{"group": "g1", "action": "apply", "recipe": "os-pin-bump", "target_version": "1.17.6-1ubuntu4.7",
                  "reason": "the exact pin holds it back"}]
    deps = make_deps(run=Shell(), http=pinned_world(), llm=FakeLLM({"plan_fixes": {"decisions": decisions}}))
    deps.repo_root = repo
    gated = os_r_gate(RunState(findings=[gate_row()], master_build=BUILD), deps)["findings"]
    planned = plan_node.plan_fixes(RunState(findings=gated), deps)
    [p] = planned["fix_plan"]
    branch = fixing.prepare_branch(RunState(), deps)
    state = RunState(findings=planned["findings"], fix_plan=[p], fix_branch=branch["fix_branch"],
                     worktree=branch["worktree"])
    [a] = fixing.apply_fixes(state, deps)["applied"]
    assert (a.outcome, a.recipe, a.files) == ("applied", Recipe.OS_PIN_BUMP, ["Dockerfile"])
    text = (repo / ".worktrees" / state.fix_branch / "Dockerfile").read_text()
    assert "libheif1=1.17.6-1ubuntu4.7 \\" in text and "libheif1=1.17.6-1ubuntu4.6" not in text
    # a target the OS gate did not confirm in a noble pocket is refused by the applier too
    state = state.model_copy(update={"fix_plan": [p.model_copy(update={"target_version": "1.17.6-1ubuntu4.9"})]})
    [a] = fixing.apply_fixes(state, deps)["applied"]
    assert a.outcome == "failed" and "not a version the OS gate confirmed in a noble pocket" in a.detail


def test_an_os_row_judged_needs_fix_without_binaries_says_what_is_missing(repo):
    from prisma_graph.state import Evidence, Pending
    deps = deps_for(repo)
    row = Finding(cve_id="CVE-9", severity="high", package="foo", version="1.0-1", fix_status="fixed in 1.0-2",
                  path="/var/lib/dpkg/status")
    c = classify(row)
    c = c.model_copy(update={"evidence": [
        Evidence(kind=Pending.R_GATE, verdict="inconclusive", detail="master #1 log is missing or incomplete"),
        Evidence(kind=Pending.JUDGMENT, verdict="needs-fix", detail="a lesson says so")]})
    state = prepared(repo, deps, plan(Recipe.OS_ONLY_UPGRADE, "foo", "1.0-2", "/var/lib/dpkg/status",
                                      FixType.OS_PACKAGE, "1.0-1", ["CVE-9"]),
                     findings=[row.model_copy(update={"classification": c})])
    [a] = fixing.apply_fixes(state, deps)["applied"]
    assert a.outcome == "failed"
    assert ("no binary package names recorded for foo 1.0-1 (OS gate evidence): the OS gate said 'inconclusive: "
            "master #1 log is missing or incomplete'; judge_rebuild then moved it to needs-fix") in a.detail


def test_a_refused_fix_is_reported_and_the_worktree_stays_clean(repo):
    deps = deps_for(repo)
    state = prepared(repo, deps, plan(Recipe.NPM_DIRECT_BUMP, "newman", "6.2.4", fix_type=FixType.NPM_DIRECT),
                     plan(Recipe.REQUIREMENTS_PIN, "urllib3", "2.9.0"))
    out = fixing.apply_fixes(state, deps)
    assert [a.outcome for a in out["applied"]] == ["failed", "applied"]
    assert "unversioned" in out["applied"][0].detail
    assert gitops.changed_files(subprocess.run, repo / ".worktrees" / state.fix_branch) == ["requirements.txt"]


def test_the_diff_guard_rejects_a_change_outside_the_recipe_file(repo, monkeypatch):
    deps = deps_for(repo)
    state = prepared(repo, deps, plan(Recipe.REQUIREMENTS_PIN, "urllib3", "2.9.0"))
    wt = repo / ".worktrees" / state.fix_branch

    def sneaky(worktree, package, target, cves=()):
        (worktree / "Dockerfile").write_text((worktree / "Dockerfile").read_text() + "# extra\n")
        return ["requirements.txt"], "pinned"
    monkeypatch.setattr(fixing.appliers, "requirements_pin", sneaky)
    out = fixing.apply_fixes(state, deps)
    assert out["applied"][0].outcome == "failed" and "Dockerfile is not a file this fix may change" in out["applied"][0].detail
    # nothing applied: the empty worktree and its branch are gone
    assert out["worktree"] is None and not wt.exists() and state.fix_branch not in git(repo, "branch")


# ---------------------------------------------------------------- edit agent

def call(name, **args):
    return AIMessage(content="", tool_calls=[{"name": name, "args": args, "id": f"c-{name}"}])


def test_edit_agent_applies_a_ruby_bump_with_its_tools(repo):
    llm = FakeLLM({"edit_fix": [call("read_file", path="Dockerfile"),
                                call("replace_in_file", path="Dockerfile", old="ARG RUBY_VERSION=3.4.13",
                                     new="ARG RUBY_VERSION=3.4.14"),
                                AIMessage(content="Bumped Ruby.\nDONE: ARG RUBY_VERSION 3.4.13 -> 3.4.14")]})
    deps = deps_for(repo, llm=llm)
    if "ARG RUBY_VERSION=3.4.13" not in REPO_FILES["Dockerfile"]:
        pytest.skip("fixture Dockerfile Ruby version changed")
    state = prepared(repo, deps, plan(Recipe.RUBY_VERSION_BUMP, "json", "3.4.14", fix_type=FixType.RUBY_GEM))
    out = fixing.apply_fixes(state, deps)
    assert out["applied"][0].outcome == "applied" and "3.4.13 -> 3.4.14" in out["applied"][0].detail
    system = llm.calls[0][1][0].content
    assert "These lessons are binding" in system and "You may change only this file: Dockerfile" in system


def test_edit_agent_tools_are_deny_by_default(tmp_path):
    (tmp_path / "Dockerfile").write_text("ARG X=1\n")
    (tmp_path / "requirements.txt").write_text("a==1\n")
    tools = AgentTools(tmp_path, "Dockerfile", lambda url: "page")
    assert tools.replace_in_file("requirements.txt", "a==1", "a==2").startswith("REFUSED")
    assert tools.read_file("../../etc/passwd").startswith("REFUSED") and "outside" in tools.read_file("../x")
    assert tools.read_file("Dockerfile") == "ARG X=1\n"
    assert tools.fetch_url("https://evil.example/x").startswith("REFUSED")
    assert tools.fetch_url("http://raw.githubusercontent.com/x").startswith("REFUSED")      # https only
    assert tools.fetch_url("https://raw.githubusercontent.com/ruby/ruby/v3_4_14/x") == "page"
    assert tools.replace_in_file("Dockerfile", "ARG Y", "z").startswith("ERROR")           # must occur once


def test_edit_agent_blocked_or_endless_is_a_failed_fix(repo):
    llm = FakeLLM({"edit_fix": [AIMessage(content="BLOCKED: ruby-build has no 3.4.14 yet")]})
    deps = deps_for(repo, llm=llm)
    state = prepared(repo, deps, plan(Recipe.RUBY_VERSION_BUMP, "json", "3.4.14", fix_type=FixType.RUBY_GEM))
    out = fixing.apply_fixes(state, deps)
    assert out["applied"][0].outcome == "failed" and "blocked" in out["applied"][0].detail


def test_edit_agent_stops_after_max_turns(tmp_path):
    (tmp_path / "Dockerfile").write_text("x\n")
    llm = FakeLLM({"edit_fix": [call("read_file", path="Dockerfile") for _ in range(5)]})
    outcome, text, turns = run_edit_agent(llm("edit_fix"), "g", "Dockerfile", "none", "L",
                                          AgentTools(tmp_path, "Dockerfile", lambda u: ""), max_turns=3)
    assert (outcome, turns) == ("incomplete", 3)


# ---------------------------------------------------------------- steps 10 / 11

def applied_state(repo, deps):
    state = prepared(repo, deps, plan(Recipe.REQUIREMENTS_PIN, "urllib3", "2.9.0"))
    return state.model_copy(update=fixing.apply_fixes(state, deps))


def test_passing_tests_skip_coverage_for_non_python_and_commit_locally(repo):
    shell = Shell({"python3 -m nose2": lambda cmd, cwd: (0, "Ran 10 tests\nOK\n")})
    deps = deps_for(repo, shell)
    state = applied_state(repo, deps)
    state = state.model_copy(update=fixing.unit_tests(state, deps))
    assert state.tests_passed
    cov = fixing.coverage_gate(state, deps)
    assert cov["coverage"].startswith("skipped")
    out = fixing.commit_fix(state, deps)
    wt = repo / ".worktrees" / state.fix_branch
    msg = git(wt, "log", "-1", "--format=%B")
    assert msg.startswith("Fix CVE vulnerabilities - urllib3") and "CVEs fixed: CVE-1" in msg
    assert git(wt, "rev-parse", "HEAD").strip() == out["fix_commit"]
    assert f"refs/heads/{state.fix_branch}" not in git(repo, "ls-remote", "origin")   # never pushed


def test_failing_tests_reject_the_fix_and_nothing_is_committed(repo):
    shell = Shell({"python3 -m nose2": lambda cmd, cwd: (1, "FAILED (failures=1)\n")})
    deps = deps_for(repo, shell)
    row = Finding(cve_id="CVE-1", severity="high", package="urllib3", version="1.0", fix_status="fixed in 2.9.0",
                  path="")
    row = row.model_copy(update={"classification": classify(row).model_copy(
        update={"fix_type": FixType.PYTHON_REQUIREMENTS, "pending": []})})
    state = prepared(repo, deps, plan(Recipe.REQUIREMENTS_PIN, "urllib3", "2.9.0"), findings=[row])
    state = state.model_copy(update=fixing.apply_fixes(state, deps))
    out = fixing.unit_tests(state, deps)
    assert out["unit_test_reject"] and out["tests_passed"] is False and "worktree is left" in out["stop_reason"]
    assert out["findings"][0].classification.label is Label.NOT_LANDED


def coverage_shell(branch, base):
    def report(cmd, cwd):
        pct = branch if "CVE-fixes" in str(cwd) else base
        return 0, f"Name Stmts Miss Cover\n---\nbzt/engine.py 10 1 90%\nbzt/x.py 10 1 90%\n---\nTOTAL 100 10 {pct}%\n"
    return Shell({"python3 -m coverage run": lambda cmd, cwd: (0, ""), "python3 -m coverage report": report})


def py_state(repo, deps):
    state = prepared(repo, deps, plan(Recipe.NPM_DIRECT_BUMP, "mocha", "11.7.6", fix_type=FixType.NPM_DIRECT))
    return state.model_copy(update=fixing.apply_fixes(state, deps))


def test_coverage_drop_stops_before_commit(repo):
    deps = deps_for(repo, coverage_shell(branch=79.5, base=80.1))
    out = fixing.coverage_gate(py_state(repo, deps), deps)
    assert "coverage drops" in out["stop_reason"] and out["coverage"] == "base 80.1% -> branch 79.5%"
    assert not (repo / ".worktrees" / "coverage-base").exists()                # cleaned up


def test_coverage_equal_or_higher_passes(repo):
    deps = deps_for(repo, coverage_shell(branch=80.1, base=80.1))
    out = fixing.coverage_gate(py_state(repo, deps), deps)
    assert "stop_reason" not in out and out["coverage"] == "base 80.1% -> branch 80.1%"


# ---------------------------------------------------------------- end to end

def test_full_run_plans_applies_tests_and_commits_locally(repo):
    from prisma_graph.tests.fakes import artifacts, sample_csv, scan_build, world
    from prisma_graph.tests.helpers import run_graph
    header = sample_csv().splitlines()[0]
    row = ('blazemeter/taurus,unstable,sha256:57bf3cdabc1b3bbee34c75526bed119ae83bcc4d266785449f79793d112835bd,'
           'Ubuntu 24.04.5 LTS,CVE-2026-777,1,high,urllib3,2.8.0,7.5,fixed in 2.9.0,,,'
           '01-Dec-2026 10:00:00 UTC,/usr/local/lib/python3.12/dist-packages/urllib3-2.8.0.dist-info')
    http = artifacts(world(scans=[scan_build(391, "2026-12-03T23:34:12Z")]), 391, csv=f"{header}\n{row}\n")
    llm = FakeLLM({"plan_fixes": {"decisions": [{"group": "g1", "action": "apply", "recipe": "requirements-pin",
                                                 "target_version": "2.9.0", "reason": "patch bump of the == pin"}]},
                   "review_fix": [AIMessage(content='{"comments": []}')]})
    shell = Shell({"python3 -m nose2": lambda cmd, cwd: (0, "Ran 1 test\nOK\n")})
    deps = make_deps(http=http, run=shell, llm=llm)
    deps.repo_root = repo
    final, _ = run_graph(deps)

    # dry-run: everything up to the push runs; the push itself is blocked by the write guard
    assert final.stop_reason == f"dry-run: blocked git_push ({final.fix_branch} -> origin)"
    assert final.tests_passed and final.fix_commit and not final.pushed
    assert f"refs/heads/{final.fix_branch}" not in git(repo, "ls-remote", "origin")
    assert [a.outcome for a in final.applied] == ["applied"]
    wt = repo / ".worktrees" / final.fix_branch
    assert "urllib3==2.9.0" in (wt / "requirements.txt").read_text()
    assert git(wt, "log", "-1", "--format=%s").strip() == "Fix CVE vulnerabilities - urllib3"
    assert any(l.startswith("commit_fix:") and "not pushed" in l for l in final.log)
    assert any(l.startswith("recount:") for l in final.log)


# ---------------------------------------------------------------- added after the phase-4 review

def test_an_earlier_os_entry_does_not_make_a_plan_whose_binaries_master_already_lists_applied(repo):
    """Review: two --only-upgrade plans for one source (same edit_target): the second's binary was already
    on master's list, so the first fix did not add it - it fails as before, not "the same edit" (its old
    version stays installed and would fail check 1 for the whole gate)."""
    deps = deps_for(repo, Shell({"docker run": lambda cmd, cwd: (0, "")}))

    def os_row(cve, ver, binaries):
        r = Finding(cve_id=cve, severity="high", package="foo", version=ver, fix_status="fixed in 1.0-9",
                    path="/var/lib/dpkg/status")
        return r.model_copy(update={"classification": classify(r).model_copy(update={"binaries": binaries})})

    def run(second_binaries):
        state = prepared(repo, deps,
                         plan(Recipe.OS_ONLY_UPGRADE, "foo", "1.0-9", "/var/lib/dpkg/status", FixType.OS_PACKAGE,
                              "1.0-1", ["CVE-A"]),
                         plan(Recipe.OS_ONLY_UPGRADE, "foo", "1.0-8", "/var/lib/dpkg/status", FixType.OS_PACKAGE,
                              "1.0-2", ["CVE-B"]),
                         findings=[os_row("CVE-A", "1.0-1", ["libfoo1"]), os_row("CVE-B", "1.0-2", second_binaries)])
        out = fixing.apply_fixes(state, deps)
        subprocess.run(["git", "worktree", "remove", "--force", state.worktree], cwd=repo)
        subprocess.run(["git", "branch", "-D", state.fix_branch], cwd=repo, capture_output=True)
        return out["applied"]
    first, second = run(["libgcrypt20"])                       # on master's list before this run
    assert (first.outcome, second.outcome) == ("applied", "failed")
    assert "libgcrypt20 already in the --only-upgrade list" in second.detail
    first, second = run(["libfoo1"])                           # the first fix added it: the same edit
    assert (first.outcome, second.outcome) == ("applied", "applied")
    assert second.detail.startswith("the same edit as an earlier fix of this run")


def test_a_failed_fix_on_a_file_an_earlier_fix_changed_is_fully_restored(repo):
    """Review finding 1: os-only-upgrade lands, then a Ruby agent edits the Dockerfile and blocks."""
    llm = FakeLLM({"edit_fix": [call("replace_in_file", path="Dockerfile", old="ARG RUBY_VERSION=3.4.13",
                                     new="ARG RUBY_VERSION=9.9.9"),
                                AIMessage(content="BLOCKED: changed my mind")]})
    shell = Shell({"docker run": lambda cmd, cwd: (0, "")})
    deps = deps_for(repo, shell, llm)
    row = Finding(cve_id="CVE-9", severity="critical", package="foo", version="1.0-1", fix_status="fixed in 1.0-2",
                  path="/var/lib/dpkg/status")
    row = row.model_copy(update={"classification": classify(row).model_copy(update={"binaries": ["libfoo1"]})})
    state = prepared(repo, deps,
                     plan(Recipe.OS_ONLY_UPGRADE, "foo", "1.0-2", "/var/lib/dpkg/status", FixType.OS_PACKAGE,
                          "1.0-1", ["CVE-9"]),
                     plan(Recipe.RUBY_VERSION_BUMP, "json", "3.4.14", fix_type=FixType.RUBY_GEM, cves=["CVE-8"]),
                     findings=[row])
    out = fixing.apply_fixes(state, deps)
    assert [a.outcome for a in out["applied"]] == ["applied", "failed"]
    text = (repo / ".worktrees" / state.fix_branch / "Dockerfile").read_text()
    assert "libfoo1 \\" in text and "RUBY_VERSION=9.9.9" not in text and "ARG RUBY_VERSION=3.4.13" in text


def test_fixes_are_applied_critical_first(repo):
    deps = deps_for(repo)
    rows = [Finding(cve_id=c, severity=sev, package=p, version="1", fix_status="fixed in 2", path="")
            for c, sev, p in (("CVE-L", "low", "mocha"), ("CVE-C", "critical", "urllib3"))]
    state = prepared(repo, deps, plan(Recipe.NPM_DIRECT_BUMP, "mocha", "11.7.6", fix_type=FixType.NPM_DIRECT,
                                      cves=["CVE-L"]),
                     plan(Recipe.REQUIREMENTS_PIN, "urllib3", "2.9.0", cves=["CVE-C"]), findings=rows)
    assert [a.package for a in fixing.apply_fixes(state, deps)["applied"]] == ["urllib3", "mocha"]


def test_setuptools_fix_is_reported_as_setuptools(repo):
    deps = deps_for(repo)
    state = prepared(repo, deps, plan(Recipe.SETUPTOOLS_PIN, "wheel", "80.10.3",
                                      fix_type=FixType.PYTHON_SETUPTOOLS_VENDORED))
    [a] = fixing.apply_fixes(state, deps)["applied"]
    assert a.package == "setuptools" and a.outcome == "applied"


def test_edit_agent_result_is_checked_in_code(repo):
    llm = FakeLLM({"edit_fix": [call("replace_in_file", path="Dockerfile", old="ARG RUBY_VERSION=3.4.13",
                                     new="ARG RUBY_VERSION=3.4.15"),
                                AIMessage(content="DONE: bumped")]})
    deps = deps_for(repo, llm=llm)
    state = prepared(repo, deps, plan(Recipe.RUBY_VERSION_BUMP, "json", "3.4.14", fix_type=FixType.RUBY_GEM))
    [a] = fixing.apply_fixes(state, deps)["applied"]
    assert a.outcome == "failed" and "does not contain ['ARG RUBY_VERSION=3.4.14']" in a.detail


def test_edit_agent_changes_outside_the_recipe_are_rejected(repo):
    llm = FakeLLM({"edit_fix": [call("replace_in_file", path="Dockerfile", old="ARG RUBY_VERSION=3.4.13",
                                     new="ARG RUBY_VERSION=3.4.14"),
                                call("replace_in_file", path="Dockerfile", old="ARG NODE_VERSION=22",
                                     new="ARG NODE_VERSION=24"),
                                AIMessage(content="DONE: bumped")]})
    deps = deps_for(repo, llm=llm)
    state = prepared(repo, deps, plan(Recipe.RUBY_VERSION_BUMP, "json", "3.4.14", fix_type=FixType.RUBY_GEM))
    [a] = fixing.apply_fixes(state, deps)["applied"]
    assert a.outcome == "failed" and "outside the recipe" in a.detail and "NODE_VERSION" in a.detail


def test_the_agent_may_record_the_cve_in_a_dockerfile_comment_but_not_change_other_comments(repo):
    line = "#   json   2.9.1 -> 2.19.9: CVE-2026-54696"
    def run(extra_new):
        llm = FakeLLM({"edit_fix": [call("replace_in_file", path="Dockerfile", old="ARG RUBY_VERSION=3.4.13",
                                         new="ARG RUBY_VERSION=3.4.14"),
                                    call("replace_in_file", path="Dockerfile", old=line, new=extra_new),
                                    AIMessage(content="DONE: bumped")]})
        deps = deps_for(repo, llm=llm)
        state = prepared(repo, deps, plan(Recipe.RUBY_VERSION_BUMP, "json", "3.4.14", fix_type=FixType.RUBY_GEM))
        return fixing.apply_fixes(state, deps)["applied"][0]
    assert run(line + ", CVE-2026-99999").outcome == "applied"
    subprocess.run(["git", "worktree", "remove", "--force", ".worktrees/CVE-fixes_2026-12-04"], cwd=repo)
    subprocess.run(["git", "branch", "-D", "CVE-fixes_2026-12-04"], cwd=repo, capture_output=True)
    for bad in ("#   json   (removed)", "#   json   2.9.1 -> 3.4.14: the bundled version"):   # drops the CVE id
        subprocess.run(["git", "worktree", "prune"], cwd=repo)
        failed = run(bad)
        assert failed.outcome == "failed" and "outside the recipe" in failed.detail


def test_the_recipe_patterns_admit_the_marker_format_the_aspnet_message_and_the_ruby_floor():
    """Review of 2309c18a: the code appliers' marker (`# remove "<pkg>" when` + `#   ` continuations), the
    SDK RUN's ASP.NET error line that lists CVE ids, and `ruby_min = "..."; \\` for a Ruby bump."""
    dotnet = re.compile(fixing.CHANGE_PATTERNS[Recipe.DOTNET_SDK_BUMP])
    ruby = re.compile(fixing.CHANGE_PATTERNS[Recipe.RUBY_VERSION_BUMP])
    aspnet = ('        { echo "ERROR: ASP.NET Core runtime ${ASPNET} < ${DOTNET_ASPNET_MIN} (CVE-2026-69304 / '
              'CVE-2026-111497 not fixed)" >&2; exit 1; } && \\')
    assert dotnet.search(aspnet) and not dotnet.search(aspnet.replace("exit 1", "true"))
    assert ruby.search('        ruby_min = "3.4.14"; \\') and not dotnet.search('        ruby_min = "3.4.14"; \\')
    for p in (dotnet, ruby):
        assert p.search('# remove "json" when a Ruby bundles json >= 2.19.9') and p.search("# remove when x")
        assert not p.search("#   json   (removed)")             # a continuation only under a marker head
    text = '# remove "json" when a Ruby in ruby-build bundles\n#   json >= 2.19.9 (CVE-1)\n#   other: note\n'
    assert fixing._marker_continuations(text) == {"#   json >= 2.19.9 (CVE-1)", "#   other: note"}
    assert fixing._marker_continuations("# Patch gems\n#   json   2.9.1 -> 2.19.9: CVE-1\n") == set()


def test_a_ruby_bump_may_write_a_package_marker_with_continuation_lines(repo):
    marker = ('# remove "json" when a Ruby available in ruby-build bundles json >= 2.19.9\n'
              "#   (the gem install below is then redundant)\n")
    deps = deps_for(repo, llm=ruby_bump_with([call("replace_in_file", path="Dockerfile", old="# Set up Ruby alternatives",
                                                   new=marker + "# Set up Ruby alternatives")]))
    state = prepared(repo, deps, plan(Recipe.RUBY_VERSION_BUMP, "json", "3.4.14", fix_type=FixType.RUBY_GEM))
    [a] = fixing.apply_fixes(state, deps)["applied"]
    assert a.outcome == "applied", a.detail


def test_a_tool_argument_error_goes_back_to_the_model(tmp_path):
    (tmp_path / "Dockerfile").write_text("ARG X=1\n")
    llm = FakeLLM({"edit_fix": [AIMessage(content="", tool_calls=[{"name": "replace_in_file", "args": {"path": "Dockerfile"},
                                                                   "id": "c1"}]),
                                AIMessage(content="BLOCKED: gave up")]})
    outcome, text, turns = run_edit_agent(llm("edit_fix"), "g", "Dockerfile", "none", "L",
                                          AgentTools(tmp_path, "Dockerfile", lambda u: ""), max_turns=5)
    assert (outcome, turns) == ("blocked", 2)
    assert llm.calls[1][1][-1].content.startswith("ERROR:")


def test_fetch_url_allows_only_listed_path_prefixes():
    tools = AgentTools(FIXTURES, "Dockerfile", lambda url: "page")
    assert tools.fetch_url("https://raw.githubusercontent.com/ruby/ruby/v3_4_14/ext/json/lib/json/version.rb") == "page"
    assert tools.fetch_url("https://api.github.com/repos/rbenv/ruby-build/contents/share/ruby-build/3.4.14") == "page"
    for bad in ("https://raw.githubusercontent.com/attacker/repo/main/x", "https://api.github.com/user",
                "https://api.github.com/repos/rbenv/ruby-build/contents/../../../user",
                "https://x:y@raw.githubusercontent.com/ruby/ruby/a"):
        assert tools.fetch_url(bad).startswith("REFUSED"), bad


def test_agent_fetches_carry_no_github_token(repo):
    from prisma_graph.tests.fakes import FakeResponse, ruby_world
    http = ruby_world()
    http.on("GET", r"ruby-build/contents/x$", FakeResponse(text="404"))
    llm = FakeLLM({"edit_fix": [call("fetch_url", url="https://api.github.com/repos/rbenv/ruby-build/contents/x"),
                                AIMessage(content="BLOCKED: no such version")]})
    deps = make_deps(http=http, run=Shell(), llm=llm)
    deps.repo_root = repo
    state = prepared(repo, deps, plan(Recipe.RUBY_VERSION_BUMP, "json", "3.4.14", fix_type=FixType.RUBY_GEM))
    fixing.apply_fixes(state, deps)
    # the URL the agent chose goes out without the token (the graph's own fixed-URL target check may use it)
    [kwargs] = [k for (m, u), k in zip(http.calls, http.kwargs) if u.endswith("/contents/x")]
    assert "Authorization" not in (kwargs.get("headers") or {})


def test_dotnet_target_must_be_the_channels_latest_release(repo):
    from prisma_graph.tests.fakes import FakeHttp, FakeResponse
    http = FakeHttp()
    http.on("GET", r"release-metadata/8\.0/releases\.json$", FakeResponse(body={"releases": [
        {"release-version": "8.0.34", "sdk": {"version": "8.0.428", "files": []}, "aspnetcore-runtime": {"version": "8.0.34"}}]}))
    deps = make_deps(http=http, run=Shell(), llm=FakeLLM())
    deps.repo_root = repo
    state = prepared(repo, deps, plan(Recipe.DOTNET_SDK_BUMP, "pkcs", "8.0.427", fix_type=FixType.DOTNET_SDK))
    [a] = fixing.apply_fixes(state, deps)["applied"]
    assert a.outcome == "failed" and "latest release" in a.detail


def test_unit_test_failure_on_ci_does_not_claim_the_worktree_was_kept(repo, monkeypatch):
    monkeypatch.setenv("BUILD_URL", "https://jenkins/job/x/1/")
    shell = Shell({"python3 -m nose2": lambda cmd, cwd: (1, "FAILED\n")})
    deps = deps_for(repo, shell)
    state = applied_state(repo, deps)
    assert "could not be preserved" in fixing.unit_tests(state, deps)["stop_reason"]


def test_coverage_drop_relabels_the_fixes(repo):
    deps = deps_for(repo, coverage_shell(branch=79.5, base=80.1))
    row = Finding(cve_id="CVE-1", severity="high", package="mocha", version="1.0", fix_status="fixed in 11.7.6",
                  path="")
    row = row.model_copy(update={"classification": classify(row).model_copy(
        update={"fix_type": FixType.NPM_DIRECT, "pending": []})})
    state = prepared(repo, deps, plan(Recipe.NPM_DIRECT_BUMP, "mocha", "11.7.6", fix_type=FixType.NPM_DIRECT),
                     findings=[row])
    state = state.model_copy(update=fixing.apply_fixes(state, deps))
    out = fixing.coverage_gate(state, deps)
    assert out["findings"][0].classification.label is Label.NOT_LANDED


def test_ls_remote_errors_are_not_read_as_absent(tmp_path):
    def run(cmd, **kwargs):
        return subprocess.CompletedProcess(cmd, 128 if "ls-remote" in cmd else 1, "", "network down")
    with pytest.raises(gitops.GitError):
        gitops.branch_exists(run, tmp_path, "CVE-fixes_2026-12-07")


def test_a_leftover_worktree_directory_does_not_block_a_new_branch(repo):
    deps = deps_for(repo)
    today = deps.now().date().isoformat()
    stale = repo / ".worktrees" / f"CVE-fixes_{today}"
    stale.mkdir(parents=True)
    (stale / "junk").write_text("x")
    out = fixing.prepare_branch(RunState(), deps)
    assert (repo / ".worktrees" / out["fix_branch"] / "Dockerfile").exists()


def test_full_run_amends_an_accepted_review_change_before_the_push(repo):
    from prisma_graph.tests.fakes import artifacts, sample_csv, scan_build, world
    from prisma_graph.tests.helpers import run_graph
    header = sample_csv().splitlines()[0]
    row = ('blazemeter/taurus,unstable,sha256:57bf3cdabc1b3bbee34c75526bed119ae83bcc4d266785449f79793d112835bd,'
           'Ubuntu 24.04.5 LTS,CVE-2026-777,1,high,urllib3,2.8.0,7.5,fixed in 2.9.0,,,'
           '01-Dec-2026 10:00:00 UTC,/usr/local/lib/python3.12/dist-packages/urllib3-2.8.0.dist-info')
    http = artifacts(world(scans=[scan_build(391, "2026-12-03T23:34:12Z")]), 391, csv=f"{header}\n{row}\n")
    review_json = ('{"comments": [{"file": "requirements.txt", "severity": "important", '
                   '"issue": "name the CVE next to the pin", "suggestion": "add a comment"}]}')
    llm = FakeLLM({
        "plan_fixes": {"decisions": [{"group": "g1", "action": "apply", "recipe": "requirements-pin",
                                      "target_version": "2.9.0", "reason": "patch bump"}]},
        "review_fix": [AIMessage(content=review_json)],
        "triage_review": {"decisions": [{"id": "r1", "decision": "change", "justification": "traceability"}]},
        "edit_fix": [call("replace_in_file", path="requirements.txt", old="urllib3==2.9.0",
                          new="urllib3==2.9.0  # CVE-2026-777"), AIMessage(content="DONE: noted the CVE")]})
    shell = Shell({"python3 -m nose2": lambda cmd, cwd: (0, "OK\n")})
    deps = make_deps(http=http, run=shell, llm=llm)
    deps.repo_root = repo
    final, _ = run_graph(deps)
    wt = repo / ".worktrees" / final.fix_branch
    assert "urllib3==2.9.0  # CVE-2026-777" in git(wt, "show", "HEAD:requirements.txt")
    assert git(wt, "rev-list", "--count", "HEAD", "^origin/master").strip() == "1"       # amended, one commit
    assert final.stop_reason == f"dry-run: blocked git_push ({final.fix_branch} -> origin)" and not final.pushed
    assert any(l.startswith("report:   r1 [important] requirements.txt: change - applied") for l in final.log)
    assert "report: push: not pushed" in final.log


def test_full_run_with_push_and_branch_build_verifies_the_fix(repo):
    import json as _json
    import re as _re
    from prisma_graph.tests.fakes import FakeResponse, artifacts, sample_csv, scan_build, world
    from prisma_graph.tests.helpers import run_graph
    from prisma_graph.tests.test_verify import BB, QUEUE, console, twistcli
    path = "/usr/local/lib/python3.12/dist-packages/urllib3-2.8.0.dist-info"
    header = sample_csv().splitlines()[0]
    row = ('blazemeter/taurus,unstable,sha256:57bf3cdabc1b3bbee34c75526bed119ae83bcc4d266785449f79793d112835bd,'
           f'Ubuntu 24.04.5 LTS,CVE-2026-777,1,high,urllib3,2.8.0,7.5,fixed in 2.9.0,,,01-Dec-2026 10:00:00 UTC,{path}')
    http = artifacts(world(scans=[scan_build(391, "2026-12-03T23:34:12Z")]), 391, csv=f"{header}\n{row}\n",
                     json_text=_json.dumps(twistcli([], [("python", "urllib3", "2.8.0", path)], "sha256:base")))
    http.on("POST", rf"{_re.escape(BB)}/buildWithParameters\?", FakeResponse(201, headers={"Location": QUEUE}))
    http.on("GET", r"/queue/item/55/api/json$", FakeResponse(body={"executable": {"number": 700}}))
    http.on("GET", rf"{_re.escape(BB)}/700/api/json\?", FakeResponse(body={"number": 700, "building": False,
                                                                           "result": "SUCCESS"}))
    http.on("GET", rf"{_re.escape(BB)}/700/consoleText$",
            FakeResponse(text=console(twistcli([], [("python", "urllib3", "2.9.0", path.replace("2.8.0", "2.9.0"))],
                                               tag="cve-fixes_2026-12-04-700"))
                         .replace("taurus:cve-fixes_2026-12-07-700", "taurus:cve-fixes_2026-12-04-700")))
    llm = FakeLLM({"plan_fixes": {"decisions": [{"group": "g1", "action": "apply", "recipe": "requirements-pin",
                                                 "target_version": "2.9.0", "reason": "patch bump"}]},
                   "review_fix": [AIMessage(content='{"comments": []}')]})
    shell = Shell({"python3 -m nose2": lambda cmd, cwd: (0, "OK\n")})
    deps = make_deps(http=http, run=shell, llm=llm, allow=["git_push", "jenkins_trigger"])
    deps.repo_root = repo
    final, _ = run_graph(deps)

    assert final.stop_reason is None and final.pushed and final.gate.outcome == "passed"
    assert f"refs/heads/{final.fix_branch}" in git(repo, "ls-remote", "origin")
    assert final.counts.fixed == 1 and final.counts.fixable == 1
    assert any(l.startswith("report: Fixable in taurus (this run): 1 detected -> 1 fixed (old version gone in branch "
                            "scan #") for l in final.log)
    assert any(l.startswith("report: decision gate: passed") for l in final.log)


def test_a_ci_checkout_that_fetched_only_its_own_branch_still_gets_the_base(tmp_path):
    """Jenkins clones with a refspec for the job's branch only: origin/master must still be fetched."""
    from prisma_graph.tests.fakes import git_repo
    origin_clone = git_repo(tmp_path / "a", {"Dockerfile": "FROM x\n"})
    origin = origin_clone.parent / "origin.git"
    ci = tmp_path / "ci"
    subprocess.run(["git", "init", "-q", str(ci)], check=True)
    for args in (["remote", "add", "origin", str(origin)],
                 ["config", "remote.origin.fetch", "+refs/heads/job-branch:refs/remotes/origin/job-branch"],
                 ["fetch", "-q", "origin", "master"], ["checkout", "-q", "FETCH_HEAD"]):
        subprocess.run(["git", *args], cwd=ci, check=True, capture_output=True)
    path = gitops.create_worktree(subprocess.run, ci, "CVE-fixes_2026-12-04")
    assert (path / "Dockerfile").read_text() == "FROM x\n"


def test_repo_files_are_read_from_the_fix_base_not_the_checkout(tmp_path):
    """On Jenkins the checkout is the job's branch; plan and evidence must see origin/master."""
    from prisma_graph.tests.helpers import make_deps
    repo = git_repo(tmp_path, {"Dockerfile": "ARG NODE=22\n"})
    other = tmp_path / "other"
    subprocess.run(["git", "clone", "-q", str(tmp_path / "origin.git"), str(other)], check=True)
    (other / "Dockerfile").write_text("ARG NODE=24\n")
    for args in (["-c", "user.name=t", "-c", "user.email=t@e", "commit", "-qam", "master moved"],
                 ["push", "-q", "origin", "master"]):
        subprocess.run(["git", *args], cwd=other, check=True, capture_output=True)
    subprocess.run(["git", "checkout", "-q", "-b", "job-branch"], cwd=repo, check=True)
    deps = make_deps(run=subprocess.run)
    deps.repo_root, deps.read_from_base = repo, True
    assert (repo / "Dockerfile").read_text() == "ARG NODE=22\n"        # the stale checkout
    assert deps.read_repo_file("Dockerfile") == "ARG NODE=24\n"         # what the fix will be applied to
    deps.read_from_base = False
    assert deps.read_repo_file("Dockerfile") == "ARG NODE=22\n"


SEP = "=" * 70

NOSE_OUT = SEP + """
ERROR: test_gui (unit.modules.test_screen.TestGUIScreen.test_gui)
----------------------------------------------------------------------
FileNotFoundError: [Errno 2] No such file or directory: 'Xvfb'
{extra}
----------------------------------------------------------------------
Ran 1395 tests in 157.472s

FAILED (errors={n}, skipped=2)
"""


def nose(extra="", n=1):
    return NOSE_OUT.format(extra=extra, n=n)


def test_failing_test_ids_are_read_from_nose2_output():
    out = nose(SEP + "\nFAIL: test_pin (unit.test_req.TestReq.test_pin)\nERROR: logged by a test, not a header", 2)
    assert fixing.failing_tests(out) == {"test_gui (unit.modules.test_screen.TestGUIScreen.test_gui)",
                                         "test_pin (unit.test_req.TestReq.test_pin)"}
    assert fixing.failing_tests("Traceback ...\nKilled\n") is None          # the run never finished


def test_failures_that_also_happen_on_the_base_do_not_reject_the_fix(repo):
    shell = Shell({"python3 -m nose2": lambda cmd, cwd: (1, nose())})     # same failure on branch and base
    deps = deps_for(repo, shell)
    state = applied_state(repo, deps)
    out = fixing.unit_tests(state, deps)
    assert out["tests_passed"] and "unit_test_reject" not in out
    assert "also fail on origin/master" in out["caveats"][0] and "TestGUIScreen" in out["caveats"][0]
    assert not (repo / ".worktrees" / "tests-base").exists()


def test_a_failure_only_the_fix_causes_rejects_it_and_is_named(repo):
    def run(cmd, cwd):
        base = "tests-base" in str(cwd)
        return 1, nose("" if base else SEP + "\nFAIL: test_pin (unit.test_req.TestReq.test_pin)", 1 if base else 2)
    deps = deps_for(repo, Shell({"python3 -m nose2": run}))
    out = fixing.unit_tests(applied_state(repo, deps), deps)
    assert out["unit_test_reject"] and "1 test(s) fail only with the fix: test_pin" in out["stop_reason"]


def test_an_unreadable_base_run_rejects_the_fix(repo):
    def run(cmd, cwd):
        return (1, "Segmentation fault\n") if "tests-base" in str(cwd) else (1, nose())
    deps = deps_for(repo, Shell({"python3 -m nose2": run}))
    out = fixing.unit_tests(applied_state(repo, deps), deps)
    assert out["unit_test_reject"] and "base run to compare with did not complete" in out["stop_reason"]



def test_a_red_run_with_no_readable_failure_rejects(repo):
    deps = deps_for(repo, Shell({"python3 -m nose2": lambda cmd, cwd: (1, "Ran 3 tests in 0.1s\n\nFAILED (unexpected successes=1)\n")}))
    out = fixing.unit_tests(applied_state(repo, deps), deps)
    assert out["unit_test_reject"] and "no failing test could be read" in out["stop_reason"]


def test_the_base_run_uses_the_branch_fork_point_not_todays_master(repo):
    seen = []
    def run(cmd, cwd):
        if "tests-base" in str(cwd):
            seen.append(git(cwd, "rev-parse", "HEAD").strip())
        return 1, nose()
    deps = deps_for(repo, Shell({"python3 -m nose2": run}))
    state = applied_state(repo, deps)
    fork = git(repo, "rev-parse", "origin/master").strip()
    other = repo.parent / "other"                    # master moves after the fix branch was cut
    subprocess.run(["git", "clone", "-q", str(repo.parent / "origin.git"), str(other)], check=True)
    (other / "NEW").write_text("x\n")
    for args in (["add", "NEW"], ["-c", "user.name=t", "-c", "user.email=t@e", "commit", "-qm", "later"],
                 ["push", "-q", "origin", "master"]):
        subprocess.run(["git", *args], cwd=other, check=True, capture_output=True)
    git(repo, "fetch", "-q", "origin")
    assert fixing.unit_tests(state, deps)["tests_passed"]
    assert seen == [fork]


# ---------------------------------------------------------------- build #20: one edit for two copies

NEWMAN = "/root/.bzt/newman/node_modules"
SEMVER_A, SEMVER_B = f"{NEWMAN}/semver", f"{NEWMAN}/postman-collection/node_modules/semver"
DPKG = "/var/lib/dpkg/status"
SHADOW_OLD, SHADOW_NEW = "1:4.13+dfsg1-4ubuntu3.2", "1:4.13+dfsg1-4ubuntu3.4"


def test_an_override_whose_pinners_are_unknown_is_marked_not_verified_and_reported(repo):
    deps = make_deps(run=Shell(), http=_newman_http())
    deps.repo_root = repo
    state = prepared(repo, deps, plan(Recipe.NPM_OVERRIDE, "semver", "7.8.6", SEMVER_A, version="7.6.3",
                                      fix_type=FixType.NPM_OVERRIDE_NEWMAN, cves=["CVE-2026-137201"]))
    out = fixing.apply_fixes(state, deps)
    assert out["applied"][0].outcome == "applied"
    text = (Path(state.worktree) / "Dockerfile").read_text()
    assert '# remove "semver" when every package in the newman tree that requires semver declares' in text
    assert any("pinners not verified" in c and "semver" in c for c in out["caveats"])


def _newman_http(http=None):
    from prisma_graph.tests.fakes import FakeHttp, npm_registry
    return npm_registry(http or FakeHttp(), "newman", ["6.2.3"])


def test_an_edit_an_earlier_fix_of_this_run_made_is_applied_not_already_on_master(repo):
    """Safety net: two unmerged plans for one override - the second finds it set by the first."""
    deps = make_deps(run=Shell(), http=_newman_http())
    deps.repo_root = repo
    npm = dict(fix_type=FixType.NPM_OVERRIDE_NEWMAN, cves=["CVE-2026-137201"])
    state = prepared(repo, deps, plan(Recipe.NPM_OVERRIDE, "semver", "7.8.6", SEMVER_A, version="7.6.3", **npm),
                     plan(Recipe.NPM_OVERRIDE, "semver", "7.8.6", SEMVER_B, version="7.5.4", **npm),
                     plan(Recipe.NPM_OVERRIDE, "qs", "6.15.1", f"{NEWMAN}/qs", version="6.14.0", **npm))
    out = fixing.apply_fixes(state, deps)
    first, second, qs = out["applied"]
    assert (first.outcome, second.outcome, qs.outcome) == ("applied", "applied", "failed")
    assert second.detail.startswith("the same edit as an earlier fix of this run") and second.files == ["Dockerfile"]
    assert "master already has this fix" in qs.detail      # on master before this run: still refused
    text = (repo / ".worktrees" / state.fix_branch / "Dockerfile").read_text()
    assert text.count('"semver": "^7.8.6"') == 1


def test_build_20_replay_semver_at_two_paths_is_one_fix_and_two_cves_fixed(repo):
    """Build #20: semver flagged at two Newman paths became two plans for one override; the second
    apply said "master already has this fix", its row went inconclusive, and the run reported 1 CVE
    fixed with semver also listed as blocked. Now: one plan entry, both rows applied and checked."""
    from prisma_graph.classify import count
    from prisma_graph.nodes import notify, plan as plan_node, report, verify
    from prisma_graph.state import BranchBuild, PrKind, ScanRef, ScanStatus
    from prisma_graph.tests.test_verify import IMAGE, console, twistcli, world

    def rows(cve, pkg, ver, path, fix, typ, **upd):
        f = Finding(cve_id=cve, severity="high", cvss=7.5, package=pkg, version=ver, fix_status=fix, path=path,
                    raw={"packageType": typ})
        c = classify(f)
        return f.model_copy(update={"classification": c.model_copy(update={"pending": [], **upd})})

    findings = [rows("CVE-2026-150246", "shadow", SHADOW_OLD, DPKG, f"fixed in {SHADOW_NEW}", "package",
                     binaries=["login", "passwd"]),
                rows("CVE-2026-137201", "semver", "7.6.3", SEMVER_A, "fixed in 7.8.6", "nodejs", pinners=PINNERS),
                rows("CVE-2026-137201", "semver", "7.5.4", SEMVER_B, "fixed in 7.8.6", "nodejs", pinners=PINNERS)]
    decisions = [{"group": "g1", "action": "apply", "recipe": "os-only-upgrade", "target_version": SHADOW_NEW,
                  "reason": "unpinned base-image binaries"}] + [
                 {"group": g, "action": "apply", "recipe": "npm-override", "target_version": "7.8.6",
                  "reason": "exact pins inside newman"} for g in ("g2", "g3")]
    base_pkgs = [("package", "shadow", SHADOW_OLD, DPKG), ("nodejs", "semver", "7.6.3", SEMVER_A),
                 ("nodejs", "semver", "7.5.4", SEMVER_B)]
    after = [("package", "shadow", SHADOW_NEW, DPKG), ("nodejs", "semver", "7.8.6", SEMVER_A),
             ("nodejs", "semver", "7.8.6", SEMVER_B)]
    http = _newman_http(world(console(twistcli([], after)), base_pkgs=base_pkgs))
    deps = make_deps(run=Shell({"docker run": lambda cmd, cwd: (0, "")}), http=http,
                     llm=FakeLLM({"plan_fixes": {"decisions": decisions}}))
    deps.repo_root = repo

    planned = plan_node.plan_fixes(RunState(findings=findings), deps)
    semver = [p for p in planned["fix_plan"] if p.package == "semver"]
    assert len(planned["fix_plan"]) == 2 and len(semver) == 1 and len(semver[0].keys) == 2
    assert sum(l.startswith("plan_fixes: apply npm-override semver") for l in planned["log"]) == 1

    branch = fixing.prepare_branch(RunState(), deps)
    state = RunState(findings=planned["findings"], fix_plan=planned["fix_plan"], fix_branch=branch["fix_branch"],
                     worktree=branch["worktree"])
    applied = fixing.apply_fixes(state, deps)
    assert [a.outcome for a in applied["applied"]] == ["applied", "applied"]
    assert all(f.classification.label is None for f in applied["findings"])
    # the override's removal marker names all three pinners (PR #2079 rule), so no caveat
    dockerfile = (Path(state.worktree) / "Dockerfile").read_text()
    assert SEMVER_MARKER + "RUN npm install newman" in dockerfile
    assert not any("pinners not verified" in c for c in applied["caveats"])
    state = state.model_copy(update={**applied, "scan": ScanRef(image_url="blazemeter/taurus:unstable",
                                                                status=ScanStatus.SUCCESS, build_number=400),
                                     "branch_build": BranchBuild(number=700, image=IMAGE, result="SUCCESS")})

    state = state.model_copy(update=verify.branch_scan(state, deps))
    gated = verify.decision_gate(state, deps)
    gate = gated["gate"]
    assert gate.outcome == "passed"
    # three verdicts (one per copy), but two edits and two CVEs: the reason counts those, not verdicts
    assert gate.reason.startswith("2 edit(s) verified, old version gone for 2 CVE(s)")
    assert sorted((v.package, v.old_version, v.verdict) for v in gate.fixes) == [
        ("semver", "7.5.4", "landed"), ("semver", "7.6.3", "landed"), ("shadow", SHADOW_OLD, "landed")]
    assert all(f.classification.fixed for f in gated["findings"])
    state = state.model_copy(update=gated)
    state = state.model_copy(update={"counts": count((f, f.classification) for f in state.findings)})
    assert (state.counts.fixable, state.counts.fixed) == (2, 2)

    text = "\n".join(report.report(state, deps)["log"])
    # each CVE once in the Fixed list, its old versions joined
    assert "CVE-2026-137201: semver 7.5.4, 7.6.3 -> 7.8.6" in text and text.count("CVE-2026-137201: semver") == 1
    assert "CVE-2026-150246: shadow" in text
    assert "Fixable in taurus (this run): 2 detected -> 2 fixed" in text
    assert "a fix exists but is blocked" not in text and "(1 CVE, inconclusive)" not in text
    state = state.model_copy(update={"pr_number": 2080, "pr_url": "https://pr/2080", "pr_kind": PrKind.FIX,
                                     "delivery": PrKind.FIX})
    body = notify.slack_message(state, "Blazemeter/taurus", {})[0][0]["text"]["text"]
    assert "· 2 CVEs fixed" in body and "CVE-2026-137201" in body and "CVE-2026-150246" in body
    assert "• *semver* 7.5.4, 7.6.3 → 7.8.6" in body and body.count("CVE-2026-137201") == 1
    pr_body = deliver.pr_text(state, deps)[1]
    assert pr_body.startswith("Fixable in taurus, this run: 2 detected -> 2 fixed") and pr_body.isascii()
    assert "| CVE-2026-137201 | high | semver | 7.5.4, 7.6.3 | 7.8.6 |" in pr_body and pr_body.count("| semver |") == 1


# ---------------------------------------------------------------- appeasement is refused in code

GEMSPEC_RM = "    rm -f /usr/local/rbenv/versions/3.4.14/lib/ruby/gems/3.4.0/specifications/default/json-2.9.1.gemspec && \\"
DPKG_SED = "RUN sed -i 's/^Version: 2.9.1$/Version: 2.19.9/' /var/lib/dpkg/status"
NEW_DEPS_SED = ("RUN sed -i 's/8\\.0\\.1/8.0.9/g' "
                "/usr/share/dotnet/sdk/${DOTNET_SDK_VERSION}/DotnetTools/dotnet-format/dotnet-format.deps.json")
EXTRA_DEPS_FILE = "      /usr/share/dotnet/sdk/${DOTNET_SDK_VERSION}/Roslyn/bincore/extra.deps.json \\"
ROSLYN_SED = "[ -f \"$f\" ] && sed -i 's/17\\.10\\.41/17.14.28/g' \"$f\" || true; \\"
FOR_LIST = "      /usr/share/dotnet/sdk/${DOTNET_SDK_VERSION}/Roslyn/bincore/csc.deps.json \\"
SDK_SHA = "f" * 128


def ruby_bump_with(extra):
    return FakeLLM({"edit_fix": [call("replace_in_file", path="Dockerfile", old="ARG RUBY_VERSION=3.4.13",
                                      new="ARG RUBY_VERSION=3.4.14"), *extra, AIMessage(content="DONE: bumped")]})


@pytest.mark.parametrize("extra", [
    call("replace_in_file", path="Dockerfile", old="    rbenv rehash && \\", new=GEMSPEC_RM + "\n    rbenv rehash && \\"),
    call("replace_in_file", path="Dockerfile", old="# Set up Ruby alternatives", new=DPKG_SED + "\n# Set up Ruby alternatives"),
], ids=["default-gemspec-rm", "dpkg-status-sed"])
def test_the_edit_agent_cannot_delete_a_default_gemspec_or_rewrite_dpkg_status(repo, extra):
    deps = deps_for(repo, llm=ruby_bump_with([extra]))
    state = prepared(repo, deps, plan(Recipe.RUBY_VERSION_BUMP, "json", "3.4.14", fix_type=FixType.RUBY_GEM))
    [a] = fixing.apply_fixes(state, deps)["applied"]
    assert a.outcome == "failed" and "appeasement" in a.detail


def dotnet_world():
    from prisma_graph.tests.fakes import FakeHttp, FakeResponse
    http = FakeHttp()
    url = "https://builds.dotnet.microsoft.com/dotnet/Sdk/8.0.428/dotnet-sdk-8.0.428-linux-x64.tar.gz"
    http.on("GET", r"release-metadata/8\.0/releases\.json$", FakeResponse(body={"releases": [
        {"release-version": "8.0.34", "aspnetcore-runtime": {"version": "8.0.34"},
         "sdk": {"version": "8.0.428", "files": [{"name": "dotnet-sdk-linux-x64.tar.gz", "url": url,
                                                   "hash": SDK_SHA}]}}]}))
    return http


def dotnet_bump(repo, extra):
    old_sha = next(l.split('"')[1] for l in REPO_FILES["Dockerfile"].splitlines() if "DOTNET_SHA512=" in l)
    llm = FakeLLM({"edit_fix": [call("replace_in_file", path="Dockerfile", old="ARG DOTNET_SDK_VERSION=8.0.426",
                                     new="ARG DOTNET_SDK_VERSION=8.0.428"),
                                call("replace_in_file", path="Dockerfile", old="ARG DOTNET_ASPNET_MIN=8.0.32",
                                     new="ARG DOTNET_ASPNET_MIN=8.0.34"),
                                call("replace_in_file", path="Dockerfile", old=old_sha, new=SDK_SHA),
                                *extra, AIMessage(content="DONE: SDK 8.0.428")]})
    deps = make_deps(http=dotnet_world(), run=Shell(), llm=llm)
    deps.repo_root = repo
    state = prepared(repo, deps, plan(Recipe.DOTNET_SDK_BUMP, "system.text.json", "8.0.428",
                                      fix_type=FixType.DOTNET_SDK))
    return fixing.apply_fixes(state, deps)["applied"][0]


def test_a_dotnet_sdk_bump_may_move_an_existing_deps_json_sed_target(repo):
    a = dotnet_bump(repo, [call("replace_in_file", path="Dockerfile", old=ROSLYN_SED,
                                new=ROSLYN_SED.replace("17.14.28", "17.14.30"))])
    assert a.outcome == "applied", a.detail


@pytest.mark.parametrize("extra", [
    call("replace_in_file", path="Dockerfile", old="    done\n", new="    done\n" + NEW_DEPS_SED + "\n"),
    call("replace_in_file", path="Dockerfile", old=FOR_LIST, new=FOR_LIST + "\n" + EXTRA_DEPS_FILE),
    call("replace_in_file", path="Dockerfile", old=ROSLYN_SED,
         new=ROSLYN_SED.replace("|| true;", "&& sed -i 's/8\\.0\\.1/8.0.9/g' \"$f\" || true;")),
], ids=["new-sed", "sed-on-one-more-file", "second-expression"])
def test_a_dotnet_sdk_bump_cannot_add_or_extend_a_deps_json_sed(repo, extra):
    a = dotnet_bump(repo, [extra])
    assert a.outcome == "failed" and "appeasement" in a.detail and ".deps.json" in a.detail
