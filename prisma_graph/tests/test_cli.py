"""Phase 8: the CLI the Jenkins job drives - a run split across processes through a state
file, several stop points, the model override and the exit codes."""
import sqlite3
from contextlib import closing

import pytest

from prisma_graph.__main__ import EXIT_STOPPED, main
from prisma_graph.tests.fakes import FIXTURES, FakeClock, FakeLLM, FakeRun, artifacts, sample_csv, world
from prisma_graph.tests.helpers import NOW, _SESSION_DIR
from prisma_graph.tests.test_acquisition import VALID_SCAN


def factory(seen=None, http_world=True, env=None):
    """A deps factory for main(): the CLI's own config, credentials and guard, with fake I/O."""
    def build(config, credentials, guard):
        import tempfile
        from pathlib import Path
        from prisma_graph.config import Credentials
        from prisma_graph.deps import build_deps
        from prisma_graph.tests.helpers import FULL_ENV
        if seen is not None:
            seen.append((config, guard))
        http = artifacts(world(scans=[VALID_SCAN]), 391, csv=sample_csv()) if http_world else world()
        clock = FakeClock(NOW)
        return build_deps(config, Credentials.from_env(env or FULL_ENV), guard, http=http, sleep=clock.sleep, now=clock.now,
                          repo_root=FIXTURES / "repo", run=FakeRun(),
                          scratch_dir=Path(tempfile.mkdtemp(dir=_SESSION_DIR)), llm=FakeLLM())
    return build


def test_a_run_continues_in_a_new_process_from_the_state_file(tmp_path, capsys):
    state = tmp_path / "run.sqlite"
    assert main(["run", "--state-file", str(state), "--stop-after", "fetch_scan",
                 "--stop-after", "classify_findings"], deps_factory=factory()) == 0
    out = capsys.readouterr().out
    assert "next step would be: freshness_gate" in out and "classify_findings" not in out

    assert main(["run", "--state-file", str(state), "--resume", "--stop-after", "classify_findings"],
                deps_factory=factory()) == 0
    out = capsys.readouterr().out
    assert "resuming at: freshness_gate" in out and "next step would be: osv_recheck" in out
    assert "check_credentials" not in out                  # earlier steps are not re-run

    assert main(["run", "--state-file", str(state), "--resume"], deps_factory=factory()) == 0
    out = capsys.readouterr().out
    assert "CVEs in the scan. Fixable now:" in out

    assert main(["run", "--state-file", str(state), "--resume"], deps_factory=factory()) == 0
    assert "already finished" in capsys.readouterr().out


def test_no_secret_reaches_the_state_file(tmp_path):
    state = tmp_path / "run.sqlite"
    secrets = {"JENKINS_USERNAME": "sentinel-user-5c1f", "JENKINS_TOKEN": "sentinel-jenkins-9ad2",
               "GITHUB_TOKEN": "sentinel-github-77e0"}
    main(["run", "--state-file", str(state)], deps_factory=factory(env=secrets))
    with closing(sqlite3.connect(state)) as conn:
        blobs = b"".join(bytes(v) if isinstance(v, (bytes, memoryview)) else str(v).encode()
                         for row in conn.execute("SELECT * FROM checkpoints") for v in row
                         if v is not None)
    assert blobs and not any(v.encode() in blobs for v in secrets.values())


def test_state_file_misuse_is_refused(tmp_path, capsys):
    state = tmp_path / "run.sqlite"
    with pytest.raises(SystemExit):
        main(["run", "--resume"], deps_factory=factory())
    with pytest.raises(SystemExit):
        main(["run", "--resume", "--state-file", str(state)], deps_factory=factory())
    main(["run", "--state-file", str(state), "--stop-after", "fetch_scan"], deps_factory=factory())
    with pytest.raises(SystemExit):                           # a second new run would mix two runs
        main(["run", "--state-file", str(state)], deps_factory=factory())
    with pytest.raises(SystemExit):
        main(["run", "--state-file", str(state), "--resume", "--scan", "400"], deps_factory=factory())
    with pytest.raises(SystemExit):                           # the run keeps the mode it started with
        main(["run", "--state-file", str(state), "--resume", "--compare"], deps_factory=factory())


def test_compare_is_kept_in_the_run(tmp_path):
    import sqlite3
    from contextlib import closing
    from langgraph.checkpoint.sqlite import SqliteSaver
    from prisma_graph.config import load_config
    from prisma_graph.graph import build_graph, serializer
    from prisma_graph.guard import WriteGuard
    state = tmp_path / "run.sqlite"
    main(["run", "--compare", "--state-file", str(state), "--stop-after", "fetch_scan"], deps_factory=factory())
    with closing(sqlite3.connect(str(state), check_same_thread=False)) as conn:
        app = build_graph(factory()(load_config(None), None, WriteGuard()),
                          checkpointer=SqliteSaver(conn, serde=serializer()))
        assert app.get_state({"configurable": {"thread_id": "prisma-graph-run"}}).values["compare"] is True


def test_model_override_and_guard_flags_reach_the_deps(tmp_path):
    seen = []
    main(["run", "--model", "openai:some-model", "--allow", "git_push", "--stop-after", "check_credentials"],
         deps_factory=factory(seen))
    config, guard = seen[0]
    assert config.model_for("plan_fixes").model == "openai:some-model"
    assert guard.dry_run and [a.value for a in guard.allowed] == ["git_push"]


def test_a_stopped_run_exits_3_but_a_dry_run_block_exits_0(capsys):
    # no valid scan and the scan trigger is blocked in dry-run: how a shadow run ends
    assert main(["run"], deps_factory=factory(http_world=False)) == 0
    assert "dry-run: blocked jenkins_trigger" in capsys.readouterr().out
    assert main(["run"], deps_factory=factory(env={"JENKINS_USERNAME": "u"})) == EXIT_STOPPED


@pytest.mark.parametrize("stage, env, message", [
    ("fix", {"ALLOW_WRITES": "git_push,jira"}, "'jira' is not one of"),
    ("fix", {"SCAN_BUILD": "400;rm -rf /"}, "SCAN_BUILD must be a build number"),
    ("fix", {"COMPARE": "yes"}, "COMPARE must be true or false"),
    ("publish", {}, "unknown stage"),
])
def test_the_jenkins_stage_script_refuses_bad_input(tmp_path, stage, env, message):
    import os
    import subprocess
    script = FIXTURES.parents[1] / "jenkins" / "run-stage.sh"
    proc = subprocess.run([str(script), stage], capture_output=True, text=True,
                          env={**os.environ, "STATE_FILE": str(tmp_path / "s.sqlite"), **env})
    assert proc.returncode == 2 and message in proc.stderr



# ---------------------------------------------------------------- the Jenkins stage boundaries

NOTIFY = ["--stop-before", "notify_slack"]
STAGES = {   # the flags prisma_graph/jenkins/run-stage.sh passes
    "fix": ["--stop-before", "push_branch", "--stop-before", "pre_pr_recheck", *NOTIFY],
    "push": ["--resume", "--stop-before", "wait_branch_build", *NOTIFY],
    "wait": ["--resume", "--stop-after", "wait_branch_build", *NOTIFY],
    "deliver": ["--resume", *NOTIFY],
    "notify": ["--resume", "--only-at", "notify_slack"],
}


def staged_run(tmp_path, monkeypatch, outcomes):
    """Run the five stages with stubbed steps; returns {stage: (exit code, steps it ran)}.
    `outcomes` maps a step to the update it returns."""
    from prisma_graph import graph
    from prisma_graph.state import PrKind
    ran = []
    for name in graph.NODES:
        if name != "report":
            monkeypatch.setitem(graph.NODES, name,
                                lambda state, deps, _n=name: ran.append(_n) or dict(outcomes.get(_n, {})))
    monkeypatch.setattr(graph, "route_after_find_scan", lambda s: "notify_slack" if s.stop_reason else "fetch_scan")
    monkeypatch.setattr(graph, "route_after_freshness", lambda s: "identify_master_build")
    monkeypatch.setattr(graph, "route_after_plan", lambda s: "pre_pr_recheck" if s.stop_reason else "prepare_branch")
    monkeypatch.setattr(graph, "route_after_apply", lambda s: "pre_pr_recheck" if s.stop_reason else "unit_tests")
    outcomes.setdefault("decide_delivery", {"delivery": PrKind.R_ONLY})
    tmp_path.mkdir(parents=True, exist_ok=True)
    state, result = tmp_path / "run.sqlite", {}
    for stage, flags in STAGES.items():
        ran.clear()
        code = main(["run", "--state-file", str(state), *flags], deps_factory=factory())
        result[stage] = (code, list(ran))
    return result


DELIVERY_STEPS = ["write_lesson", "decide_delivery", "prepare_delivery", "commit_delivery", "push_delivery",
                  "create_pr"]


def test_the_fix_stage_never_pushes_and_the_wait_stage_never_delivers(tmp_path, monkeypatch):
    r = staged_run(tmp_path, monkeypatch, {})
    assert "push_branch" not in r["fix"][1] and r["fix"][1][-1] == "apply_review"
    assert r["push"][1] == ["push_branch", "trigger_branch_build"]
    assert r["wait"][1] == ["wait_branch_build"]
    assert r["deliver"][1] == ["branch_scan", "decision_gate", "pre_pr_recheck", "recount", *DELIVERY_STEPS]
    assert r["notify"][1] == ["notify_slack"]
    assert all(code == 0 for code, _ in r.values())


def test_a_blocked_trigger_is_delivered_in_the_push_stage_and_exits_0(tmp_path, monkeypatch):
    r = staged_run(tmp_path, monkeypatch, {"trigger_branch_build": {"stop_reason": "dry-run: blocked jenkins_trigger"}})
    assert r["push"][1] == ["push_branch", "trigger_branch_build", "pre_pr_recheck", "recount", *DELIVERY_STEPS]
    assert r["wait"] == (0, []) and r["deliver"] == (0, [])
    assert r["notify"] == (0, ["notify_slack"])


def test_a_unit_test_rejection_pauses_before_recount_and_is_delivered_with_a_fresh_token(tmp_path, monkeypatch):
    r = staged_run(tmp_path, monkeypatch, {"unit_tests": {"stop_reason": "unit tests failed", "unit_test_reject": True}})
    assert "pre_pr_recheck" not in r["fix"][1] and "recount" not in r["fix"][1] and r["fix"][0] == 0
    # the run's work ends in the push stage; its exit code comes from the stage that finishes it
    assert r["push"] == (0, ["pre_pr_recheck", "recount", *DELIVERY_STEPS])
    assert r["wait"] == (0, []) and r["deliver"] == (0, [])
    assert r["notify"] == (EXIT_STOPPED, ["notify_slack"])


def test_a_failed_branch_build_is_delivered_in_the_deliver_stage(tmp_path, monkeypatch):
    r = staged_run(tmp_path, monkeypatch, {"wait_branch_build": {"stop_reason": "taurus-branch-builder #9 FAILURE"}})
    assert r["wait"] == (0, ["wait_branch_build"])
    assert r["deliver"] == (0, ["pre_pr_recheck", "recount", *DELIVERY_STEPS])
    assert r["notify"] == (EXIT_STOPPED, ["notify_slack"])


def test_a_real_delivery_failure_exits_3_and_a_dry_run_preview_does_not(tmp_path, monkeypatch):
    blocked = staged_run(tmp_path / "a", monkeypatch, {"prepare_delivery": {
        "delivery_error": "dry-run: blocked git_push; the r-only PR was not opened"}})
    assert blocked["notify"][0] == 0
    failed = staged_run(tmp_path / "b", monkeypatch, {"create_pr": {"delivery_error": "create_pr failed: HTTP 422"}})
    assert failed["notify"][0] == EXIT_STOPPED


def test_the_notify_stage_refuses_a_run_paused_anywhere_else(tmp_path, monkeypatch, capsys):
    staged_run(tmp_path, monkeypatch, {})          # finished: notify ran
    state = tmp_path / "b.sqlite"
    assert main(["run", "--state-file", str(state), *STAGES["fix"]], deps_factory=factory()) == 0
    capsys.readouterr()
    assert main(["run", "--state-file", str(state), *STAGES["notify"]], deps_factory=factory()) == 1
    assert "not at notify_slack: refusing to resume it here" in capsys.readouterr().err


def test_only_at_needs_resume(capsys):
    with pytest.raises(SystemExit) as exc:
        main(["run", "--only-at", "notify_slack"], deps_factory=factory())
    assert exc.value.code == 2
