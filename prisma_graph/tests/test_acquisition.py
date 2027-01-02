"""Steps 1-4 end to end against a fake Jenkins + Docker Hub (see fakes.py)."""
from prisma_graph.state import Freshness, ScanStatus
from prisma_graph.tests.fakes import (NEW_CONFIG, NEW_MANIFEST, OLD_CONFIG, FakeClock, FakeLLM, FakeResponse,
                                      artifacts, ms, sample_csv, sample_json, scan_build, scan_status, world)
from prisma_graph.tests.helpers import NOW, make_deps, run_graph

VALID_SCAN = scan_build(391, "2026-12-03T23:34:12Z")       # after the 12:58 push, < 24h before NOW
QUEUE = "https://blazect-jenkins.blazemeter.com/queue/item/777/"


def _queue(http, number=400, waits=0):
    items = [FakeResponse(body={"executable": None})] * waits
    http.on("GET", r"/queue/item/777/api/json$", items + [FakeResponse(body={"executable": {"number": number}})])
    http.on("POST", r"/buildWithParameters\?", FakeResponse(201, headers={"Location": QUEUE}))
    return http


# the rebuild and plan steps answer nothing: the evidence steps' verdicts stand, planned rows stay inconclusive
NO_PLAN = FakeLLM({"judge_rebuild": {"judgments": []}, "plan_fixes": {"decisions": []}})


def test_valid_scan_is_reused_fresh_and_matched_to_its_master_build():
    http = artifacts(world(scans=[VALID_SCAN]), 391, csv=sample_csv())
    final, _ = run_graph(make_deps(http=http, llm=NO_PLAN))

    assert final.stop_reason is None and final.caveats == []
    assert final.scan.build_number == 391 and final.scan_valid
    assert final.freshness is Freshness.FRESH
    assert len(final.findings) == 5 and final.scan_image_id == NEW_CONFIG
    assert {f.path for f in final.findings} >= {"/var/lib/dpkg/status", "/usr/bin/k6"}
    assert final.master_build.number == 14948
    assert final.master_build.started_at.isoformat() == "2026-12-03T12:30:36.480000+00:00"
    assert http.posted() == []                                  # nothing triggered


def test_no_valid_scan_in_default_dry_run_stops_at_the_trigger_and_reports():
    old = scan_build(390, "2026-12-03T10:35:18Z")               # before the 12:58 push
    final, _ = run_graph(make_deps(http=world(scans=[old])))

    assert "ran before the last push" in " ".join(final.log)
    assert final.stop_reason.startswith("dry-run: blocked jenkins_trigger (prisma-cloud-ondemand-scan IMAGE_URL=")
    assert any(l.startswith("report: dry-run, all writes blocked") for l in final.log)


def test_scan_older_than_24h_is_not_valid():
    stale = scan_build(389, "2026-12-03T07:59:00Z")             # after a push, but > 24h before NOW
    http = world(scans=[stale])
    http.on("GET", r"hub\.docker\.com/.*/tags/unstable$", FakeResponse(body={"last_updated": "2026-12-03T07:00:00Z"}))
    final, _ = run_graph(make_deps(http=http))
    assert "older than 24h" in " ".join(final.log)
    assert final.stop_reason.startswith("dry-run: blocked jenkins_trigger")


def test_trigger_queue_poll_fetch_when_triggers_are_allowed():
    http = _queue(world(scans=[]), waits=2)
    scan_status(http, 400, ["building", "building", "SUCCESS"])
    artifacts(http, 400, csv=sample_csv())
    final, _ = run_graph(make_deps(http=http, allow=["jenkins_trigger"]))

    assert final.stop_reason is None
    assert http.posted() == ["https://blazect-jenkins.blazemeter.com/job/prisma-cloud-ondemand-scan/"
                             "buildWithParameters?IMAGE_URL=blazemeter%2Ftaurus%3Aunstable"]
    assert final.scan.build_number == 400 and final.scan.status is ScanStatus.SUCCESS
    assert final.scan.queue_url == QUEUE
    assert final.freshness is Freshness.FRESH and final.master_build.number == 14948


def test_valid_scan_wins_over_a_newer_running_scan():
    """SKILL.md step 2: a valid scan is used; a running one is only waited for when none is valid."""
    running = scan_build(392, "2026-12-04T07:40:00Z", image_url="blazemeter/taurus@sha256:" + "c" * 64, building=True)
    http = artifacts(world(scans=[running, VALID_SCAN]), 391, csv=sample_csv())
    final, _ = run_graph(make_deps(http=http))

    assert final.scan.build_number == 391 and final.stop_reason is None and len(final.findings) == 5
    assert not any("/392/" in u for _, u in http.calls)


def test_running_scan_is_waited_for_not_retriggered():
    running = scan_build(392, "2026-12-04T07:58:00Z", building=True)
    old = scan_build(390, "2026-12-03T10:35:18Z")              # not valid: before the push
    http = world(scans=[running, old])
    http.on("GET", r"/job/prisma-cloud-ondemand-scan/392/api/json\?", [
        FakeResponse(body={"number": 392, "timestamp": running["timestamp"], "building": True}),
        FakeResponse(body={"number": 392, "timestamp": running["timestamp"], "building": False, "result": "SUCCESS"})])
    artifacts(http, 392, csv=sample_csv())
    final, _ = run_graph(make_deps(http=http))

    assert final.scan.build_number == 392 and final.stop_reason is None
    assert http.posted() == []


def test_hung_scan_stops_with_no_pr_note_and_is_never_aborted():
    running = scan_build(392, "2026-12-04T07:50:00Z", building=True)   # 10 min old at NOW; hung at 15
    http = world(scans=[running])
    http.on("GET", r"/job/prisma-cloud-ondemand-scan/392/api/json\?",
            FakeResponse(body={"number": 392, "timestamp": running["timestamp"], "building": True}))
    final, _ = run_graph(make_deps(http=http))

    console = "https://blazect-jenkins.blazemeter.com/job/prisma-cloud-ondemand-scan/392/console"
    assert final.scan.status is ScanStatus.HUNG
    assert final.no_pr_note == f"scan #392 hung, no current baseline - {console}"
    assert http.posted() == []                                         # no abort, no new trigger


def test_failed_scan_without_artifacts_stops_with_console_url():
    http = _queue(world(scans=[]))
    scan_status(http, 400, ["FAILURE"])
    artifacts(http, 400)
    final, _ = run_graph(make_deps(http=http, allow=["jenkins_trigger"]))

    assert final.scan.status is ScanStatus.FAILURE
    assert final.no_pr_note.startswith("scan #400 failed, no current baseline - ")
    assert final.findings == []


def test_failed_scan_with_json_artifact_falls_back_to_json():
    http = _queue(world(scans=[]))
    scan_status(http, 400, ["FAILURE"])
    artifacts(http, 400, json_text=sample_json())
    final, _ = run_graph(make_deps(http=http, allow=["jenkins_trigger"]))

    assert final.stop_reason is None
    assert len(final.findings) == 5
    assert {f.path for f in final.findings} == {f.path for f in
                                                 run_graph(make_deps(http=artifacts(world(scans=[VALID_SCAN]), 391,
                                                                     csv=sample_csv())))[0].findings}


def test_stale_baseline_is_rescanned_by_manifest_digest_once():
    http = artifacts(world(scans=[VALID_SCAN]), 391, csv=sample_csv(image_id=OLD_CONFIG))   # mirror served old image
    _queue(http, number=401)
    scan_status(http, 401, ["SUCCESS"])
    artifacts(http, 401, csv=sample_csv(), stem="taurus@sha256")
    final, _ = run_graph(make_deps(http=http, allow=["jenkins_trigger"]))

    assert final.stop_reason is None
    assert http.posted() == ["https://blazect-jenkins.blazemeter.com/job/prisma-cloud-ondemand-scan/"
                             "buildWithParameters?IMAGE_URL=blazemeter%2Ftaurus%40" + NEW_MANIFEST.replace(":", "%3A")]
    assert final.rebaselined and final.freshness is Freshness.FRESH
    assert final.scan.build_number == 401 and final.scan.artifact_stem == "taurus@sha256"
    assert final.master_build.number == 14948


def test_still_stale_after_rebaseline_stops():
    http = artifacts(world(scans=[VALID_SCAN]), 391, csv=sample_csv(image_id=OLD_CONFIG))
    _queue(http, number=401)
    scan_status(http, 401, ["SUCCESS"])
    artifacts(http, 401, csv=sample_csv(image_id=OLD_CONFIG), stem="taurus@sha256")
    final, _ = run_graph(make_deps(http=http, allow=["jenkins_trigger"]))

    assert final.stop_reason.startswith("still stale after the re-scan by digest")
    assert len(http.posted()) == 1
    assert final.master_build is None


def test_registry_unavailable_is_inconclusive_never_fresh():
    http = artifacts(world(scans=[VALID_SCAN]), 391, csv=sample_csv())
    http.on("GET", r"registry-1\.docker\.io/v2/blazemeter/taurus/manifests/unstable$", FakeResponse(429))
    final, _ = run_graph(make_deps(http=http))

    assert final.freshness is Freshness.INCONCLUSIVE
    assert any("registry digest could not be resolved" in c for c in final.caveats)
    assert final.master_build is None and any("master build unknown" in c for c in final.caveats)
    assert any(l.startswith("report: CAVEAT") for l in final.log)


def test_image_not_built_by_master_is_reported_inconclusive():
    http = artifacts(world(scans=[VALID_SCAN], created="2026-12-02T01:00:00Z"), 391, csv=sample_csv())
    final, _ = run_graph(make_deps(http=http))
    assert final.master_build is None
    assert any("none of the last 50 taurus-community-master builds" in c for c in final.caveats)


def test_master_window_match_needs_the_pushed_digest_in_its_log():
    http = artifacts(world(scans=[VALID_SCAN], master_log_digest="sha256:" + "f" * 64), 391, csv=sample_csv())
    final, _ = run_graph(make_deps(http=http))
    assert final.master_build is None
    assert any("none pushed unstable" in c for c in final.caveats)


def test_multi_arch_index_resolves_the_amd64_child():
    http = artifacts(world(scans=[VALID_SCAN]), 391, csv=sample_csv())
    index = "sha256:" + "a" * 64
    http.on("GET", r"registry-1\.docker\.io/v2/blazemeter/taurus/manifests/unstable$", FakeResponse(
        body={"mediaType": "application/vnd.oci.image.index.v1+json", "manifests": [
            {"digest": "sha256:" + "b" * 64, "platform": {"architecture": "unknown", "os": "unknown"}},
            {"digest": NEW_MANIFEST, "platform": {"architecture": "amd64", "os": "linux"}}]},
        headers={"Docker-Content-Digest": index}))
    http.on("GET", rf"registry-1\.docker\.io/v2/blazemeter/taurus/manifests/{NEW_MANIFEST}$",
            FakeResponse(body={"config": {"digest": NEW_CONFIG}}))
    final, _ = run_graph(make_deps(http=http))

    assert final.image.manifest_digest == NEW_MANIFEST and final.image.index_digest == index
    assert final.freshness is Freshness.FRESH and final.master_build.number == 14948


def test_requested_scan_skips_the_age_checks():
    old = scan_build(380, "2026-11-20T23:34:00Z")
    http = world(scans=[])
    http.on("GET", r"/job/prisma-cloud-ondemand-scan/380/api/json\?", FakeResponse(body=old))
    artifacts(http, 380, csv=sample_csv())
    final, _ = run_graph(make_deps(http=http), requested_scan=380)

    assert final.scan.build_number == 380 and final.stop_reason is None
    assert "age and push-time checks skipped" in " ".join(final.log)
    assert not any("hub.docker.com" in u for _, u in http.calls)


def test_requested_scan_of_another_image_is_refused():
    http = world(scans=[])
    http.on("GET", r"/job/prisma-cloud-ondemand-scan/380/api/json\?",
            FakeResponse(body=scan_build(380, "2026-11-20T23:34:00Z", image_url="other/image:1")))
    final, _ = run_graph(make_deps(http=http), requested_scan=380)
    assert "is not a blazemeter/taurus scan" in final.stop_reason


def test_queue_timeout_stops_the_wait():
    http = world(scans=[])
    http.on("POST", r"/buildWithParameters\?", FakeResponse(201, headers={"Location": QUEUE}))
    http.on("GET", r"/queue/item/777/api/json$", FakeResponse(body={"executable": None}))
    clock = FakeClock(NOW)
    final, _ = run_graph(make_deps(http=http, allow=["jenkins_trigger"], clock=clock))
    assert final.stop_reason.startswith("scan of blazemeter/taurus:unstable still queued after 1800s")


def test_credentials_go_only_to_jenkins_and_never_in_urls():
    http = artifacts(world(scans=[VALID_SCAN]), 391, csv=sample_csv())
    run_graph(make_deps(http=http))
    for (method, url), kwargs in zip(http.calls, http.kwargs):
        assert "u:t@" not in url and "token=" not in url
        if url.startswith("https://blazect-jenkins.blazemeter.com/"):
            assert kwargs.get("auth") == ("u", "t")
        else:
            assert "auth" not in kwargs, url


# ---------------------------------------------------------------- paths added after the phase-1 review

def test_queue_item_cancelled_stops():
    http = world(scans=[])
    http.on("POST", r"/buildWithParameters\?", FakeResponse(201, headers={"Location": QUEUE}))
    http.on("GET", r"/queue/item/777/api/json$", FakeResponse(body={"cancelled": True}))
    final, _ = run_graph(make_deps(http=http, allow=["jenkins_trigger"]))
    assert final.stop_reason == "scan of blazemeter/taurus:unstable was cancelled in the Jenkins queue"


def test_triggered_scan_that_hangs_gets_no_pr_note():
    http = _queue(world(scans=[]))
    http.on("GET", r"/job/prisma-cloud-ondemand-scan/400/api/json\?",
            FakeResponse(body={"number": 400, "timestamp": ms(NOW), "building": True}))
    final, _ = run_graph(make_deps(http=http, allow=["jenkins_trigger"]))
    assert final.scan.status is ScanStatus.HUNG
    assert final.no_pr_note.startswith("scan #400 hung, no current baseline - ")


def test_running_scan_that_fails_stops_with_console_url():
    running = scan_build(392, "2026-12-04T07:58:00Z", building=True)
    http = world(scans=[running])
    scan_status(http, 392, ["FAILURE"])
    artifacts(http, 392)
    final, _ = run_graph(make_deps(http=http))
    assert final.no_pr_note.startswith("scan #392 failed, no current baseline - ")
    assert http.posted() == []


def test_aborted_scan_never_takes_the_json_fallback():
    http = _queue(world(scans=[]))
    scan_status(http, 400, ["ABORTED"])
    artifacts(http, 400, json_text=sample_json())
    final, _ = run_graph(make_deps(http=http, allow=["jenkins_trigger"]))
    assert final.scan.status is ScanStatus.FAILURE and final.findings == []
    assert any("ended ABORTED" in l for l in final.log)


def test_requested_scan_that_failed_with_json_is_used():
    http = world(scans=[])
    http.on("GET", r"/job/prisma-cloud-ondemand-scan/380/api/json\?",
            FakeResponse(body=scan_build(380, "2026-12-03T23:00:00Z", result="FAILURE")))
    artifacts(http, 380, json_text=sample_json())
    final, _ = run_graph(make_deps(http=http), requested_scan=380)
    assert final.stop_reason is None and len(final.findings) == 5


def test_requested_scan_still_building_is_waited_for():
    http = world(scans=[])
    http.on("GET", r"/job/prisma-cloud-ondemand-scan/380/api/json\?", [
        FakeResponse(body=scan_build(380, "2026-12-04T07:59:00Z", building=True)),
        FakeResponse(body=scan_build(380, "2026-12-04T07:59:00Z"))])
    artifacts(http, 380, csv=sample_csv())
    final, _ = run_graph(make_deps(http=http), requested_scan=380)
    assert final.scan.status is ScanStatus.SUCCESS and len(final.findings) == 5


def test_csv_with_several_image_ids_stops():
    two = sample_csv() + sample_csv(image_id=OLD_CONFIG).split("\n", 1)[1]
    final, _ = run_graph(make_deps(http=artifacts(world(scans=[VALID_SCAN]), 391, csv=two)))
    assert "several Image IDs" in final.stop_reason


def test_empty_csv_falls_back_to_json():
    header_only = sample_csv().split("\n", 1)[0] + "\n"
    http = artifacts(world(scans=[VALID_SCAN]), 391, csv=header_only, json_text=sample_json())
    final, _ = run_graph(make_deps(http=http))
    assert len(final.findings) == 5 and any("CSV empty" in l for l in final.log)


def test_missing_created_is_one_caveat():
    http = artifacts(world(scans=[VALID_SCAN], created=None), 391, csv=sample_csv())
    final, _ = run_graph(make_deps(http=http, llm=NO_PLAN))
    assert final.freshness is Freshness.FRESH and final.master_build is None
    assert len(final.caveats) == 1 and "master build unknown" in final.caveats[0]


def test_master_build_still_running_uses_now_as_window_end():
    http = artifacts(world(scans=[VALID_SCAN]), 391, csv=sample_csv())
    http.on("GET", r"/job/taurus-community-master/api/json\?", FakeResponse(body={"builds": [
        {"number": 14948, "timestamp": ms("2026-12-03T12:30:36.480Z"), "duration": 0, "building": True}]}))
    final, _ = run_graph(make_deps(http=http))
    assert final.master_build.number == 14948
    assert final.master_build.finished_at.isoformat() == "2026-12-04T08:00:00+00:00"


def test_docker_hub_failure_stops_with_a_clear_reason():
    http = world(scans=[VALID_SCAN])
    http.on("GET", r"hub\.docker\.com/", FakeResponse(503))
    final, _ = run_graph(make_deps(http=http))
    assert final.stop_reason.startswith("Docker Hub: cannot read when blazemeter/taurus:unstable was last pushed")


def test_registry_network_error_is_inconclusive_not_a_crash():
    http = artifacts(world(scans=[VALID_SCAN]), 391, csv=sample_csv())
    http.on("GET", r"registry-1\.docker\.io/v2/blazemeter/taurus/manifests/unstable$", ConnectionError("reset"))
    final, _ = run_graph(make_deps(http=http))
    assert final.stop_reason is None and final.freshness is Freshness.INCONCLUSIVE


def test_transient_poll_errors_are_ridden_out():
    http = _queue(world(scans=[]))
    http.on("GET", r"/job/prisma-cloud-ondemand-scan/400/api/json\?", [
        FakeResponse(502), FakeResponse(502), FakeResponse(502), FakeResponse(502), TimeoutError("read timed out"),
        FakeResponse(body={"number": 400, "timestamp": ms(NOW), "building": False, "result": "SUCCESS"})])
    artifacts(http, 400, csv=sample_csv())
    final, _ = run_graph(make_deps(http=http, allow=["jenkins_trigger"]))
    assert final.stop_reason is None and final.scan.status is ScanStatus.SUCCESS


def test_persistent_poll_errors_stop_without_aborting():
    http = _queue(world(scans=[]))
    http.on("GET", r"/job/prisma-cloud-ondemand-scan/400/api/json\?", FakeResponse(503))
    final, _ = run_graph(make_deps(http=http, allow=["jenkins_trigger"]))
    assert final.stop_reason.startswith("lost contact with Jenkins while waiting for scan #400")
    assert len(http.posted()) == 1


def test_queue_url_on_another_host_gets_no_credentials():
    http = world(scans=[])
    http.on("POST", r"/buildWithParameters\?", FakeResponse(201, headers={"Location": "https://evil.example/queue/item/1/"}))
    final, _ = run_graph(make_deps(http=http, allow=["jenkins_trigger"]))
    assert "refusing to send credentials" in final.stop_reason
    assert not any("evil.example" in u for _, u in http.calls)


def test_requested_scan_of_a_lookalike_repository_is_refused():
    http = world(scans=[])
    http.on("GET", r"/job/prisma-cloud-ondemand-scan/380/api/json\?",
            FakeResponse(body=scan_build(380, "2026-11-20T23:34:00Z", image_url="blazemeter/taurus-cloud:unstable")))
    final, _ = run_graph(make_deps(http=http), requested_scan=380)
    assert "is not a blazemeter/taurus scan" in final.stop_reason


def test_push_line_needs_the_exact_unstable_tag():
    from prisma_graph.nodes.acquisition import _PUSH_LINE
    line = "[2026-12-03T12:58:45.719Z] foo-unstable: digest: " + NEW_MANIFEST + " size: 1"
    assert _PUSH_LINE.findall(line) == []
    assert _PUSH_LINE.findall(line.replace("foo-unstable", "unstable")) == [NEW_MANIFEST]


# ---------------------------------------------------------------- phase 2: classification in the run

def test_full_run_classifies_every_finding_and_reports_the_step5_headline():
    http = artifacts(world(scans=[VALID_SCAN]), 391, csv=sample_csv())
    final, _ = run_graph(make_deps(http=http))
    assert all(x.classification is not None for x in final.findings)
    assert final.counts.raw_total == 5
    assert not final.counts.provisional          # every pending item was resolved by the evidence steps
    headline = [l for l in final.log if l.startswith("report: Fixable in taurus (this run): ")]
    assert headline and "provisional" not in headline[0] and "not re-checked" not in headline[0]
    assert not any("in the scan" in l for l in final.log if l.startswith("report: "))   # the raw total never leads
    report_lines = [l for l in final.log if l.startswith("report:")]
    assert report_lines.index(headline[0]) < next(i for i, l in enumerate(report_lines) if "raw scan rows" in l)


def test_stopped_run_never_classifies():
    old = scan_build(390, "2026-12-03T10:35:18Z")
    final, _ = run_graph(make_deps(http=world(scans=[old])))
    assert final.counts is None and not any(l.startswith("classify_findings") for l in final.log)


def test_table_lists_every_finding_in_severity_order_outside_the_log():
    from prisma_graph.nodes.report import render_table
    http = artifacts(world(scans=[VALID_SCAN]), 391, csv=sample_csv())
    final, _ = run_graph(make_deps(http=http))
    rows = render_table(final.findings)[1:]
    assert len(rows) == 5 and rows[0].split(" | ")[1] == "critical"
    assert not any(" | " in l for l in final.log)          # the table is not checkpointed
