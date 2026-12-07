import pytest

from prisma_graph import graph as graph_module
from prisma_graph.graph import build_graph, route_after_find_scan, route_after_freshness
from prisma_graph.guard import Action
from prisma_graph.state import Freshness, RunState, ScanRef, ScanStatus

from prisma_graph.tests.helpers import make_deps


def _run(deps):
    app = build_graph(deps)
    thread = {"configurable": {"thread_id": "t"}}
    app.invoke(RunState(), thread)
    return RunState(**app.get_state(thread).values)


def test_stub_graph_runs_to_report():
    final = _run(make_deps())
    assert final.log[0] == "check_credentials: OK"
    assert any(l.startswith("report:") for l in final.log)
    assert final.stop_reason  # phase 0 stubs stop at trigger_scan


def test_missing_credentials_stop_before_any_scan_node():
    final = _run(make_deps(env={}))
    assert final.stop_reason.startswith("missing credentials")
    assert not any(l.startswith("find_valid_scan") for l in final.log)
    assert any(l.startswith("report:") for l in final.log)


def _scan(status, number=1):
    return ScanRef(image_url="blazemeter/taurus:unstable", status=status, build_number=number)


def test_route_after_find_scan():
    assert route_after_find_scan(RunState(scan=_scan(ScanStatus.SUCCESS), scan_valid=True)) == "fetch_scan"
    assert route_after_find_scan(RunState(scan=_scan(ScanStatus.BUILDING))) == "poll_scan"
    assert route_after_find_scan(RunState(scan=_scan(ScanStatus.QUEUED, None))) == "poll_scan"
    assert route_after_find_scan(RunState()) == "trigger_scan"
    assert route_after_find_scan(RunState(stop_reason="x")) == "report"


def test_route_after_find_scan_never_fetches_an_unfinished_or_failed_scan():
    assert route_after_find_scan(RunState(scan=_scan(ScanStatus.BUILDING), scan_valid=True)) == "poll_scan"
    assert route_after_find_scan(RunState(scan=_scan(ScanStatus.FAILURE), scan_valid=True)) == "trigger_scan"


def test_route_after_freshness_rebaselines_once():
    assert route_after_freshness(RunState(freshness=Freshness.STALE)) == "trigger_scan"
    assert route_after_freshness(RunState(freshness=Freshness.STALE, rebaselined=True)) == "report"
    assert route_after_freshness(RunState(freshness=Freshness.FRESH)) == "identify_master_build"
    assert route_after_freshness(RunState(freshness=Freshness.INCONCLUSIVE)) == "identify_master_build"


def test_scan_artifact_stem():
    assert _scan(ScanStatus.SUCCESS).artifact_stem == "taurus"
    digest = ScanRef(image_url="blazemeter/taurus@sha256:abc", status=ScanStatus.SUCCESS)
    assert digest.artifact_stem == "taurus@sha256"


def test_stop_after_pauses_before_the_next_step():
    app = build_graph(make_deps(), stop_after="find_valid_scan")
    thread = {"configurable": {"thread_id": "s"}}
    app.invoke(RunState(), thread)
    snapshot = app.get_state(thread)
    final = RunState(**snapshot.values)
    assert snapshot.next == ("trigger_scan",)
    assert final.log == ["check_credentials: OK", "find_valid_scan: not implemented yet (phase 0 stub)"]


def test_stop_after_unreached_step_runs_to_the_end():
    app = build_graph(make_deps(env={}), stop_after="fetch_scan")
    thread = {"configurable": {"thread_id": "u"}}
    app.invoke(RunState(), thread)
    snapshot = app.get_state(thread)
    assert snapshot.next == ()
    assert any(l.startswith("report:") for l in RunState(**snapshot.values).log)


def test_stop_after_rejects_unknown_step():
    with pytest.raises(ValueError):
        build_graph(make_deps(), stop_after="no_such_step")


def _trigger_that_writes(state, deps):
    deps.guard.require(Action.JENKINS_TRIGGER, "prisma-cloud-ondemand-scan")
    return {"log": ["trigger_scan: triggered"]}


def _trigger_that_crashes(state, deps):
    raise KeyError("Location")


def test_blocked_write_stops_the_run_and_report_still_runs(monkeypatch):
    monkeypatch.setitem(graph_module.NODES, "trigger_scan", _trigger_that_writes)
    final = _run(make_deps())
    assert final.stop_reason == "dry-run: blocked jenkins_trigger (prisma-cloud-ondemand-scan)"
    assert "report: dry-run, all writes blocked" in final.log


def test_allowed_write_goes_through_and_report_names_it(monkeypatch):
    monkeypatch.setitem(graph_module.NODES, "trigger_scan", _trigger_that_writes)
    final = _run(make_deps(allow=["jenkins_trigger"]))
    assert "trigger_scan: triggered" in final.log
    assert "report: dry-run, allowed: jenkins_trigger" in final.log


def test_unexpected_error_stops_the_run_and_report_still_runs(monkeypatch, capsys):
    monkeypatch.setitem(graph_module.NODES, "trigger_scan", _trigger_that_crashes)
    final = _run(make_deps())
    assert final.stop_reason == "trigger_scan failed: KeyError: 'Location'"
    assert any(l.startswith("report:") for l in final.log)
    assert "Traceback" in capsys.readouterr().err
