"""Phase 3b/3c evidence: Ubuntu feed, OS rebuild-clearable gate, Node.js (NodeSource), .NET SDK."""
import io
import json
import re
import tarfile

from prisma_graph.classify import classify
from prisma_graph.evidence import dpkg
from prisma_graph.evidence.ubuntu import BuildLog, UbuntuFeed
from prisma_graph.nodes.evidence_runtime import dotnet_servicing, nodejs_upstream
from prisma_graph.nodes.evidence_ubuntu import os_r_gate, ubuntu_feed_recheck
from prisma_graph.state import Bucket, Finding, FixType, Label, MasterBuild, Pending, RunState
from prisma_graph.tests.fakes import FakeHttp, FakeResponse
from prisma_graph.tests.helpers import judged_as, make_deps

BUILD = MasterBuild(number=14948, started_at="2026-12-03T12:30:36Z", finished_at="2026-12-03T12:58:47Z")
LP = "https://api.launchpad.net/1.0/ubuntu"


def finding(path="/var/lib/dpkg/status", fix="needed", pkg="libheif", ver="1.17.6-1ubuntu4.6", cve="CVE-2026-5"):
    f = Finding(cve_id=cve, severity="high", cvss=7.5, package=pkg, version=ver, fix_status=fix, path=path)
    return f.model_copy(update={"classification": classify(f)})


def ev(f):
    return f.classification.evidence[-1]


def feed(http, cve, pkg, status, version="", pocket="security"):
    http.on("GET", re.escape(f"https://ubuntu.com/security/cves/{cve}.json") + "$", FakeResponse(body={"packages": [
        {"name": pkg, "statuses": [{"release_codename": "jammy", "status": "released", "description": "0"},
                                   {"release_codename": "noble", "status": status, "description": version,
                                    "pocket": pocket}]}]}))
    return http


# ---------------------------------------------------------------- dpkg ordering

def test_dpkg_ordering_matches_debian():
    for a, b, want in [("1.0~rc1", "1.0", -1), ("2.42-4ubuntu2.10", "2.42-4ubuntu2.6", 1), ("1:0.1", "2.0", 1),
                       ("1.24.2-1ubuntu4", "1.24.2-1ubuntu4+esm1", -1), ("1.0", "1.0.0", -1), ("1.0a", "1.0", 1)]:
        assert dpkg.compare(a, b) == want and dpkg.compare(b, a) == -want


# ---------------------------------------------------------------- Ubuntu feed

def test_feed_released_in_security_promotes_to_fixable_with_the_r_gate_next():
    # an ESM-only row Prisma records a fix for, which Ubuntu now also fixed outside ESM
    http = feed(FakeHttp(), "CVE-2026-5", "libheif", "released", "1.17.6-1ubuntu4.7")
    f = finding(fix="fixed in 1.17.6-1ubuntu4.6+esm1")
    out = ubuntu_feed_recheck(RunState(findings=[f]), make_deps(http=http))["findings"][0]
    c = out.classification
    assert (c.bucket, c.fix_type, c.fixed_versions, c.pending) == (Bucket.FIXABLE, FixType.OS_PACKAGE,
                                                                   ["1.17.6-1ubuntu4.7"], [Pending.R_GATE])
    assert not c.scanner_no_fix


def test_feed_fix_on_a_needed_row_is_a_suppression_candidate_never_r_or_a_fix():
    # build #19: perl read `needed` while Ubuntu had released the fix; a rebuild installs it and the
    # scan still flags it, so it is neither rebuild-clearable nor work for the plan step
    http = feed(FakeHttp(), "CVE-2026-148636", "perl", "released", "5.38.2-3.2ubuntu0.8")
    f = finding(pkg="perl", ver="5.38.2-3.2ubuntu0.7", cve="CVE-2026-148636")
    res = ubuntu_feed_recheck(RunState(findings=[f]), make_deps(http=http))
    c = res["findings"][0].classification
    assert (c.bucket, c.label, c.pending, c.scanner_no_fix) == (Bucket.FIXABLE, Label.NOT_LANDED, [], True)
    assert c.fixed_versions == ["5.38.2-3.2ubuntu0.8"] and "suppression candidate" in c.note
    e = ev(res["findings"][0])
    assert e.verdict == "scanner-no-fix" and "Prisma reads 'needed'" in e.detail
    assert "1 fixed by Ubuntu but with no fix in Prisma's record" in res["log"][0]
    from prisma_graph.nodes import plan
    assert not plan._needs_plan(res["findings"][0])


def test_feed_released_only_in_esm_stays_esm():
    http = feed(FakeHttp(), "CVE-2026-5", "libheif", "released", "1.17.6-1ubuntu4.6+esm1", "esm-apps")
    f = finding(fix="fixed in 1.17.6-1ubuntu4.6+esm1")
    out = ubuntu_feed_recheck(RunState(findings=[f]), make_deps(http=http))["findings"][0]
    assert out.classification.label is Label.UBUNTU_ESM and ev(out).verdict == "no-fix"


def test_feed_fix_at_or_below_installed_is_a_false_positive_not_a_fix():
    http = feed(FakeHttp(), "CVE-2026-5", "binutils", "released", "2.42-4ubuntu2.6")
    f = finding(pkg="binutils", ver="2.42-4ubuntu2.10")
    out = ubuntu_feed_recheck(RunState(findings=[f]), make_deps(http=http))["findings"][0]
    assert ev(out).verdict == "already-patched" and out.classification.bucket is Bucket.NOT_ACTIONABLE
    assert "suppression candidate" in out.classification.note


def test_feed_not_affected_is_a_suppression_candidate():
    http = feed(FakeHttp(), "CVE-2026-5", "libheif", "not-affected")
    out = ubuntu_feed_recheck(RunState(findings=[finding()]), make_deps(http=http))["findings"][0]
    assert "suppression candidate" in out.classification.note


def test_feed_failures_are_inconclusive_and_reported_never_unfixable():
    http = FakeHttp()
    http.on("GET", r"ubuntu\.com/security/cves/", FakeResponse(503))
    res = ubuntu_feed_recheck(RunState(findings=[finding()]), make_deps(http=http))
    assert ev(res["findings"][0]).verdict == "inconclusive"
    assert res["caveats"] and "INCONCLUSIVE" in res["caveats"][0]


def test_feed_aborts_when_15_of_the_first_20_fail(tmp_path):
    from prisma_graph.clients import WebClient
    http = FakeHttp()
    http.on("GET", r"ubuntu\.com/security/cves/", FakeResponse(503))
    f = UbuntuFeed(WebClient(http), tmp_path / "c.json", "scan-1", workers=1)
    _, unresolved, note = f.statuses([f"CVE-2026-{i}" for i in range(60)])
    assert len(unresolved) == 60 and "15 of the first 20" in note
    assert len([c for m, c in http.calls]) <= 20 * 3          # at most 20 lookups (3 attempts each), not 60


def test_feed_uses_the_cache(tmp_path):
    from prisma_graph.clients import WebClient
    http = feed(FakeHttp(), "CVE-2026-5", "libheif", "needed")
    UbuntuFeed(WebClient(http), tmp_path / "c.json", "scan-1").statuses(["CVE-2026-5"])
    again = FakeHttp()
    statuses, unresolved, _ = UbuntuFeed(WebClient(again), tmp_path / "c.json", "scan-1").statuses(["CVE-2026-5"])
    assert again.calls == [] and statuses["CVE-2026-5"]["libheif"]["status"] == "needed"


def test_feed_cache_is_not_reused_for_a_new_scan(tmp_path):
    """A monitor verdict lives one run: the next run (a new baseline scan) re-checks every CVE."""
    from prisma_graph.clients import WebClient
    UbuntuFeed(WebClient(feed(FakeHttp(), "CVE-2026-5", "libheif", "needed")), tmp_path / "c.json",
               "scan-1").statuses(["CVE-2026-5"])
    later = feed(FakeHttp(), "CVE-2026-5", "libheif", "released", "1.17.6-1ubuntu4.7")
    statuses, _, _ = UbuntuFeed(WebClient(later), tmp_path / "c.json", "scan-2").statuses(["CVE-2026-5"])
    assert later.calls and statuses["CVE-2026-5"]["libheif"]["status"] == "released"


# ---------------------------------------------------------------- OS R gate

LOG = """Step 1/72 : FROM ubuntu:24.04
Step 30/72 : RUN apt-get update && apt-get install -y --no-install-recommends libheif-dev ca-certificates
Setting up libheif1:amd64 (1.17.6-1ubuntu4.6) ...
Setting up openssl (3.0.13-0ubuntu3.12) ...
Step 58/72 : RUN bzt -install-tools -v
Setting up libsoup-3.0-0:amd64 (3.4.4-5ubuntu0.11) ...
Step 72/72 : CMD ["bzt"]
"""


def os_world(binaries, published=None):
    http = FakeHttp()
    http.on("GET", re.escape(f"{LP}/+archive/primary?ws.op=getPublishedSources") + ".*source_name=libheif&",
            FakeResponse(body={"entries": [{"pocket": "Security", "self_link": "https://lp/src/1"}]}))
    http.on("GET", re.escape("https://lp/src/1?ws.op=getPublishedBinaries"),
            FakeResponse(body={"entries": [{"binary_package_name": b} for b in binaries] +
                                          [{"binary_package_name": "libheif1-dbgsym"}]}))
    http.on("GET", r"/job/taurus-community-master/14948/consoleText$", FakeResponse(text=LOG))
    http.on("GET", re.escape(f"{LP}/+archive/primary?ws.op=getPublishedBinaries&binary_name=libheif1"),
            FakeResponse(body={"entries": [{"date_published": d} for d in (published or [])]}))
    return http


class DockerRun:
    def __init__(self, base=None, drag=None):
        self.base, self.drag, self.calls = base or {}, drag or {}, []

    def __call__(self, cmd, **kwargs):
        import subprocess
        self.calls.append(cmd)
        script = cmd[-1]
        if "dpkg-query" in script:
            out = "".join(f"{b} {v}\n" for b, v in self.base.items() if b in script)
        else:
            out = "".join(f"Inst {b} [old] ({v} Ubuntu:24.04/noble-security [amd64])\n" for b, v in self.drag.items())
            out += f"{len(self.drag)} upgraded, 0 newly installed, 0 to remove and 0 not upgraded.\n"
        return subprocess.CompletedProcess(cmd, 0, out, "")


def gate_row():
    f = finding(fix="fixed in 1.17.6-1ubuntu4.7")
    assert f.classification.pending == [Pending.R_GATE]
    return f


def test_build_log_parsing():
    log = BuildLog(LOG)
    assert log.complete
    assert log.events("libsoup-3.0-0") == [("setup", "RUN bzt -install-tools -v", "3.4.4-5ubuntu0.11")]
    assert log.events("libc6") == []


# SKILL.md's worked example (scan #203): build started 12:06:22Z, pushed 12:30:07Z, fix published 12:36:56Z
LIBHEIF_BUILD = MasterBuild(number=14948, started_at="2026-08-19T12:06:22Z", finished_at="2026-08-19T12:30:07Z")


def test_os_gate_fix_published_after_the_push_is_rebuild_clearable():
    http = os_world(["libheif1"], ["2026-08-19T12:36:56Z", "2026-08-20T01:00:00Z"])
    out = os_r_gate(RunState(findings=[gate_row()], master_build=LIBHEIF_BUILD), make_deps(http=http, run=DockerRun()))
    f = out["findings"][0]
    assert ev(f).verdict == "rebuild-clearable" and f.classification.label is Label.REBUILD_CLEARABLE
    assert "2026-08-19T12:36:56" in ev(f).detail          # the EARLIEST publication decides


def test_os_gate_fix_published_inside_the_build_window_is_inconclusive():
    http = os_world(["libheif1"], ["2026-08-19T12:20:00Z"])
    f = os_r_gate(RunState(findings=[gate_row()], master_build=LIBHEIF_BUILD),
                  make_deps(http=http, run=DockerRun()))["findings"][0]
    assert ev(f).verdict == "inconclusive" and "inside the build window" in ev(f).detail and not ev(f).missing
    assert ev(f).window
    judged, log = judged_as([f], "rebuild-clearable", LIBHEIF_BUILD)
    assert judged[0].classification.label is Label.INCONCLUSIVE and "build window" in " ".join(log)


def test_launchpad_queries_encode_plus_signs():
    http = os_world(["libheif1"], ["2026-08-20T00:00:00Z"])
    f = finding(fix="fixed in 4.5.1+git230720-4ubuntu2.6", pkg="libheif", ver="4.5.1+git230720-4ubuntu2.5")
    os_r_gate(RunState(findings=[f], master_build=LIBHEIF_BUILD), make_deps(http=http, run=DockerRun()))
    pub = [u for _, u in http.calls if "binary_name=libheif1" in u]
    assert pub and "version=4.5.1%2Bgit230720-4ubuntu2.6" in pub[0] and "+" not in pub[0].split("?", 1)[1]


def test_os_gate_failed_drag_check_is_inconclusive_not_needs_fix():
    import subprocess

    class FailingDrag(DockerRun):
        def __call__(self, cmd, **kwargs):
            if "apt-get install -s" in cmd[-1]:
                return subprocess.CompletedProcess(cmd, 3, "APT-UPDATE-FAILED\n", "")
            return super().__call__(cmd, **kwargs)

    http = os_world(["libheif1", "libheif-plugin"], ["2026-12-04T00:00:00Z"])
    run = FailingDrag(base={"libheif-plugin": "1.17.6-1ubuntu4.6"})
    f = os_r_gate(RunState(findings=[gate_row()], master_build=BUILD), make_deps(http=http, run=run))["findings"][0]
    assert ev(f).verdict == "inconclusive" and "apt-get install -s" in ev(f).detail


def test_os_gate_docker_always_pulls_ubuntu():
    run = DockerRun(base={"libheif-plugin": "1.17.6-1ubuntu4.7"})
    http = os_world(["libheif1", "libheif-plugin"], ["2026-12-04T00:00:00Z"])
    http.on("GET", r"hub\.docker\.com/v2/repositories/library/ubuntu/tags/24\.04$",
            FakeResponse(body={"last_updated": "2026-12-04T00:00:00Z"}))
    os_r_gate(RunState(findings=[gate_row()], master_build=BUILD), make_deps(http=http, run=run))
    assert run.calls and all("--pull=always" in c for c in run.calls)


def test_os_gate_mixed_logged_and_base_rows_need_both_dates_after_the_push():
    run = DockerRun(base={"libheif-plugin": "1.17.6-1ubuntu4.7"})
    http = os_world(["libheif1", "libheif-plugin"], ["2026-12-04T00:00:00Z"])
    http.on("GET", r"hub\.docker\.com/v2/repositories/library/ubuntu/tags/24\.04$",
            FakeResponse(body={"last_updated": "2026-11-01T00:00:00Z"}))   # base already had it at build time
    f = os_r_gate(RunState(findings=[gate_row()], master_build=BUILD), make_deps(http=http, run=run))["findings"][0]
    assert ev(f).verdict == "inconclusive"


def test_os_gate_with_only_esm_fixes_is_inconclusive():
    f = finding(fix="fixed in 1.17.6-1ubuntu4.7")
    f = f.model_copy(update={"classification": f.classification.model_copy(
        update={"fixed_versions": ["1.17.6-1ubuntu4.6+esm1"]})})
    out = os_r_gate(RunState(findings=[f], master_build=BUILD), make_deps(http=os_world(["libheif1"])))
    assert "no non-ESM fixed version" in ev(out["findings"][0]).detail


def test_os_gate_covered_but_published_before_build_start_is_inconclusive_never_a_pin():
    http = os_world(["libheif1"], ["2026-11-01T00:00:00Z"])
    f = os_r_gate(RunState(findings=[gate_row()], master_build=BUILD), make_deps(http=http, run=DockerRun()))["findings"][0]
    assert ev(f).verdict == "inconclusive" and "add no entry" in ev(f).detail and not ev(f).missing
    judged, log = judged_as([f], "needs-fix", BUILD)       # covered + ambiguous: add nothing, never a pin
    assert judged[0].classification.label is Label.INCONCLUSIVE and "without a lesson" in " ".join(log)


def test_os_gate_base_image_package_still_at_the_flagged_version_needs_an_upgrade_entry():
    http = os_world(["libheif1", "libheif-plugin"], ["2026-12-04T00:00:00Z"])
    run = DockerRun(base={"libheif-plugin": "1.17.6-1ubuntu4.6"})
    f = os_r_gate(RunState(findings=[gate_row()], master_build=BUILD), make_deps(http=http, run=run))["findings"][0]
    assert ev(f).verdict == "needs-fix" and "--only-upgrade" in ev(f).detail
    assert f.classification.binaries == ["libheif-plugin"] and not f.classification.pins


def test_os_gate_strict_dependency_drag_counts_as_covered():
    http = os_world(["libheif1", "libheif-plugin"], ["2026-12-04T00:00:00Z"])
    run = DockerRun(base={"libheif-plugin": "1.17.6-1ubuntu4.6"}, drag={"libheif-plugin": "1.17.6-1ubuntu4.7"})
    f = os_r_gate(RunState(findings=[gate_row()], master_build=BUILD), make_deps(http=http, run=run))["findings"][0]
    assert ev(f).verdict == "rebuild-clearable"


def test_os_gate_without_master_build_or_with_an_incomplete_log_is_inconclusive():
    f = os_r_gate(RunState(findings=[gate_row()]), make_deps(http=FakeHttp()))["findings"][0]
    assert ev(f).verdict == "inconclusive" and ev(f).missing
    http = os_world(["libheif1"])
    http.on("GET", r"/job/taurus-community-master/14948/consoleText$", FakeResponse(text="Step 1/72 : FROM x\n"))
    f = os_r_gate(RunState(findings=[gate_row()], master_build=BUILD), make_deps(http=http))["findings"][0]
    assert "incomplete" in ev(f).detail and ev(f).missing


def test_os_gate_source_outside_the_ubuntu_archive_is_inconclusive():
    http = FakeHttp()
    http.on("GET", r"getPublishedSources", FakeResponse(body={"entries": []}))
    http.on("GET", r"/job/taurus-community-master/14948/consoleText$", FakeResponse(text=LOG))
    f = os_r_gate(RunState(findings=[gate_row()], master_build=BUILD), make_deps(http=http))["findings"][0]
    assert "not a noble source" in ev(f).detail and ev(f).missing


def test_os_gate_launchpad_without_a_publication_is_missing_evidence_never_r():
    # SKILL.md: `entries: []` is INCONCLUSIVE; the model may not call it rebuild-clearable
    http = os_world(["libheif1"], [])
    f = os_r_gate(RunState(findings=[gate_row()], master_build=BUILD),
                  make_deps(http=http, run=DockerRun()))["findings"][0]
    assert "Launchpad has no publication" in ev(f).detail and ev(f).missing
    judged, log = judged_as([f], "rebuild-clearable", BUILD)
    assert judged[0].classification.label is Label.INCONCLUSIVE and "missing evidence" in " ".join(log)


PIN_STEP = "RUN apt-get update && apt-get install -y --no-install-recommends libheif1=1.17.6-1ubuntu4.6 ca-certificates"
PIN_LOG = f"""Step 1/72 : FROM ubuntu:24.04
Step 30/72 : {PIN_STEP}
Setting up libheif1:amd64 (1.17.6-1ubuntu4.6) ...
Step 72/72 : CMD ["bzt"]
"""


def pinned_world(pockets=("Updates",)):
    http = os_world(["libheif1"])
    http.on("GET", r"/job/taurus-community-master/14948/consoleText$", FakeResponse(text=PIN_LOG))
    http.on("GET", re.escape(f"{LP}/+archive/primary?ws.op=getPublishedBinaries&binary_name=libheif1"),
            FakeResponse(body={"entries": [{"pocket": p, "date_published": "2026-11-01T00:00:00Z",
                                            "distro_arch_series_link": f"{LP}/noble/amd64"} for p in pockets]}))
    return http


def test_os_gate_exact_pin_records_the_pinned_binaries_and_their_step():
    # slice2 #41: the pinned branch returned needs-fix without binaries, so no applier could act on it
    f = os_r_gate(RunState(findings=[gate_row()], master_build=BUILD),
                  make_deps(http=pinned_world(), run=DockerRun()))["findings"][0]
    c = f.classification
    assert ev(f).verdict == "needs-fix" and c.label is None
    assert c.binaries == ["libheif1"] and c.pins == {"libheif1": PIN_STEP}
    assert "exact pin" in ev(f).detail and "raise the pin to 1.17.6-1ubuntu4.7" in ev(f).detail


def test_os_gate_exact_pin_whose_fix_is_not_in_a_noble_pocket_is_inconclusive():
    f = os_r_gate(RunState(findings=[gate_row()], master_build=BUILD),
                  make_deps(http=pinned_world(pockets=("Proposed",)), run=DockerRun()))["findings"][0]
    assert ev(f).verdict == "inconclusive" and "no noble pocket publishes libheif1" in ev(f).detail
    assert f.classification.label is Label.INCONCLUSIVE and not f.classification.pins


def test_os_gate_rebuild_clearable_rows_record_their_binaries():
    # a judge that turns the row into needs-fix leaves the applier names to upgrade
    http = os_world(["libheif1"], ["2026-08-19T12:36:56Z"])
    f = os_r_gate(RunState(findings=[gate_row()], master_build=LIBHEIF_BUILD),
                  make_deps(http=http, run=DockerRun()))["findings"][0]
    assert ev(f).verdict == "rebuild-clearable" and f.classification.binaries == ["libheif1"]
    # and the master build log's step that installed them (settle_rebuild: could a cached layer hold it?)
    assert len(f.classification.install_steps) == 1 and f.classification.install_steps[0].startswith("RUN ")


# ---------------------------------------------------------------- Node.js (NodeSource)

def node_world(adv):
    http = FakeHttp()
    http.on("GET", r"nodejs/security-wg/main/vuln/core/index\.json$", FakeResponse(body={"1": adv}))
    http.on("GET", r"nodejs\.org/dist/index\.json$", FakeResponse(body=[{"version": "v22.24.0", "date": "2026-12-05"}]))
    http.on("GET", r"deb\.nodesource\.com/node_22\.x/", FakeResponse(text="Package: nodejs\nVersion: 22.24.0-1nodesource1\n"))
    return http


def node_row(cve="CVE-2026-48930"):
    return finding(pkg="nodejs", ver="22.23.5-1nodesource1", cve=cve)


def test_node_installed_past_the_fix_is_a_false_positive():
    http = node_world({"cve": ["CVE-2026-48930"], "vulnerable": "22.x || 24.x", "patched": "^22.23.0 || ^24.17.0"})
    f = nodejs_upstream(RunState(findings=[node_row()]), make_deps(http=http))["findings"][0]
    assert ev(f).verdict == "already-patched" and "suppression candidate" in f.classification.note


def test_node_line_outside_the_vulnerable_range_is_a_false_positive():
    http = node_world({"cve": ["CVE-2026-48930"], "vulnerable": "18.x || 20.x", "patched": "^18.20.1 || ^20.12.1"})
    f = nodejs_upstream(RunState(findings=[node_row()]), make_deps(http=http))["findings"][0]
    assert ev(f).verdict == "already-patched"


def test_node_same_major_fix_released_after_build_start_is_rebuild_clearable():
    http = node_world({"cve": ["CVE-2026-48930"], "vulnerable": "22.x", "patched": "^22.24.0"})
    f = nodejs_upstream(RunState(findings=[node_row()], master_build=BUILD), make_deps(http=http))["findings"][0]
    assert ev(f).verdict == "rebuild-clearable" and f.classification.bucket is Bucket.FIXABLE


def test_node_fix_released_inside_the_build_window_is_flagged_window_never_r():
    http = node_world({"cve": ["CVE-2026-48930"], "vulnerable": "22.x", "patched": "^22.24.0"})
    build = MasterBuild(number=1, started_at="2026-12-04T23:00:00Z", finished_at="2026-12-05T01:00:00Z")
    f = nodejs_upstream(RunState(findings=[node_row()], master_build=build), make_deps(http=http))["findings"][0]
    assert ev(f).verdict == "inconclusive" and ev(f).window and not ev(f).missing
    judged, _ = judged_as([f], "rebuild-clearable", build)
    assert judged[0].classification.label is Label.INCONCLUSIVE


def test_node_fix_only_in_a_later_major_is_manual():
    http = node_world({"cve": ["CVE-2026-48930"], "vulnerable": "22.x || 24.x", "patched": "^24.17.0"})
    f = nodejs_upstream(RunState(findings=[node_row()]), make_deps(http=http))["findings"][0]
    assert ev(f).verdict == "no-fix" and "manual" in f.classification.note


def test_node_cve_missing_from_the_index_is_inconclusive():
    http = node_world({"cve": ["CVE-OTHER"], "vulnerable": "22.x", "patched": "^22.24.0"})
    f = nodejs_upstream(RunState(findings=[node_row()]), make_deps(http=http))["findings"][0]
    assert ev(f).verdict == "inconclusive" and ev(f).missing


def test_node_date_test_that_cannot_run_is_missing_evidence_never_r():
    http = node_world({"cve": ["CVE-2026-48930"], "vulnerable": "22.x", "patched": "^22.24.0"})
    f = nodejs_upstream(RunState(findings=[node_row()]), make_deps(http=http))["findings"][0]
    assert "date test cannot run" in ev(f).detail and ev(f).missing
    judged, _ = judged_as([f], "rebuild-clearable")
    assert judged[0].classification.label is Label.INCONCLUSIVE


# ---------------------------------------------------------------- .NET SDK

SDK_PATH = "/usr/share/dotnet/sdk/8.0.426/DotnetTools/dotnet-format/dotnet-format.deps.json"


def dotnet_row():
    return finding(path=SDK_PATH, fix="fixed in 11.0.0-rc.2, 10.0.13, 9.0.21,...",
                   pkg="system.security.cryptography.pkcs", ver="8.0.1", cve="CVE-2026-84008")


def dotnet_world(cves, shipped):
    http = FakeHttp()
    url = "https://builds.dotnet.microsoft.com/dotnet/Sdk/8.0.428/dotnet-sdk-8.0.428-linux-x64.tar.gz"
    http.on("GET", r"release-metadata/8\.0/releases\.json$", FakeResponse(body={"releases": [
        {"release-version": "8.0.34", "sdk": {"version": "8.0.428", "files": [
            {"name": "dotnet-sdk-linux-x64.tar.gz", "url": url}]}, "cve-list": [{"cve-id": c} for c in cves]},
        {"release-version": "8.0.32", "sdk": {"version": "8.0.426", "files": []}, "cve-list": []}]}))
    deps_json = {"libraries": {f"System.Security.Cryptography.Pkcs/{shipped}": {
        "path": f"system.security.cryptography.pkcs/{shipped}"}}}
    buf = io.BytesIO()
    with tarfile.open(fileobj=buf, mode="w:gz") as tar:
        data = json.dumps(deps_json).encode()
        info = tarfile.TarInfo("./sdk/8.0.428/DotnetTools/dotnet-format/dotnet-format.deps.json")
        info.size = len(data)
        tar.addfile(info, io.BytesIO(data))
    http.on("GET", re.escape(url) + "$", FakeResponse(content=buf.getvalue()))
    return http


def test_dotnet_no_newer_release_names_the_cve_stays_manual():
    f = dotnet_servicing(RunState(findings=[dotnet_row()]), make_deps(http=dotnet_world([], "8.0.1")))["findings"][0]
    assert ev(f).verdict == "no-fix" and f.classification.label is Label.DOTNET_NO_SERVICING


def test_dotnet_named_but_still_shipping_the_old_version_stays_manual():
    f = dotnet_servicing(RunState(findings=[dotnet_row()]),
                         make_deps(http=dotnet_world(["CVE-2026-84008"], "8.0.1")))["findings"][0]
    assert ev(f).verdict == "no-fix" and "still ships" in ev(f).detail


def test_dotnet_named_and_shipping_a_newer_version_is_an_sdk_bump():
    f = dotnet_servicing(RunState(findings=[dotnet_row()]),
                         make_deps(http=dotnet_world(["CVE-2026-84008"], "8.0.2")))["findings"][0]
    c = f.classification
    assert ev(f).verdict == "fix-found" and (c.bucket, c.fixed_versions) == (Bucket.FIXABLE, ["8.0.2"])
    assert "8.0.428" in c.note


def test_feed_without_a_noble_entry_is_inconclusive():
    http = FakeHttp()
    http.on("GET", r"ubuntu\.com/security/cves/CVE-2026-5\.json$", FakeResponse(body={"packages": [
        {"name": "other", "statuses": [{"release_codename": "noble", "status": "needed"}]}]}))
    out = ubuntu_feed_recheck(RunState(findings=[finding()]), make_deps(http=http))["findings"][0]
    assert ev(out).verdict == "inconclusive"


def test_node_range_with_a_bare_major_bound():
    from prisma_graph.evidence.runtimes import satisfies
    assert satisfies("22.23.5", "<=22") and not satisfies("23.0.0", "<=22") and satisfies("22.1.0", ">=22")


def test_dotnet_fix_must_reach_the_listed_fix_for_its_line():
    f = finding(path=SDK_PATH, fix="fixed in 8.0.3", pkg="system.security.cryptography.pkcs", ver="8.0.1",
                cve="CVE-2026-84008")
    out = dotnet_servicing(RunState(findings=[f]), make_deps(http=dotnet_world(["CVE-2026-84008"], "8.0.2")))
    assert ev(out["findings"][0]).verdict == "no-fix"          # 8.0.2 is newer than 8.0.1 but below the 8.0.3 fix


def test_feed_cache_dir_is_created(tmp_path):
    from prisma_graph.clients import WebClient
    cache = tmp_path / "not-yet" / "c.json"
    UbuntuFeed(WebClient(feed(FakeHttp(), "CVE-2026-5", "libheif", "needed")), cache, "scan-1").statuses(["CVE-2026-5"])
    assert cache.exists()


def test_build_19_perl_ends_as_a_listed_suppression_candidate_with_no_pr():
    """Replay of build #19's row (scan #416): feed -> rebuild judgment's scanner check -> counts ->
    delivery -> report. Before: rebuild-clearable and an R-only PR whose merge cleared nothing."""
    from prisma_graph.classify import count
    from prisma_graph.nodes import deliver, judge
    from prisma_graph.nodes.report import manual_items
    from prisma_graph.tests.test_deliver import deps_for
    http = feed(FakeHttp(), "CVE-2026-148636", "perl", "released", "5.38.2-3.2ubuntu0.8")
    f = finding(pkg="perl", ver="5.38.2-3.2ubuntu0.7", cve="CVE-2026-148636")
    findings = ubuntu_feed_recheck(RunState(findings=[f]), make_deps(http=http))["findings"]
    findings, _ = judge.scanner_guard(findings)
    counts = count((r, r.classification) for r in findings)
    assert (counts.fixable, counts.fixed, counts.rebuild_clearable) == (1, 0, 0)
    assert deliver.decide_delivery(RunState(findings=findings, counts=counts), deps_for())["delivery"] is None
    text = "\n".join(manual_items(findings))
    assert "CVE-2026-148636; high; CVSS 7.5; perl 5.38.2-3.2ubuntu0.7" in text
    assert "why manual: scanner-no-fix" in text and "the image still runs the vulnerable version" in text
    assert "not vulnerable" not in text
