"""Phase 3a evidence: npm-internal lockfile, `bzt -install-tools` rebuild check, Python
case 6, OSV promotion, and R counting. All hermetic (fake HTTP, fake subprocess)."""
import json
import re

from prisma_graph.classify import classify, count
from prisma_graph.evidence.npm import dockerfile_instructions, npm_spec, tool_dir_overrides
from prisma_graph.nodes.evidence import npm_python_evidence, osv_recheck
from prisma_graph.state import Bucket, Finding, FixType, Label, MasterBuild, Pending, RunState
from prisma_graph.tests.fakes import FIXTURES, FakeHttp, FakeResponse, FakeRun, npm_registry, osv
from prisma_graph.tests.helpers import judged_as, make_deps

BUILD = MasterBuild(number=14948, started_at="2026-12-03T12:30:36Z", finished_at="2026-12-03T12:58:47Z")
GH = "https://api.github.com/repos/npm/cli/releases/tags/v"
RAW = "https://raw.githubusercontent.com/npm/cli/v"


def finding(path, fix="fixed in 8.0.0", pkg="tar", ver="7.5.22", cve="CVE-2026-1"):
    f = Finding(cve_id=cve, severity="high", cvss=7.5, package=pkg, version=ver, fix_status=fix, path=path)
    return f.model_copy(update={"classification": classify(f)})


def state(*findings, build=BUILD):
    return RunState(findings=list(findings), master_build=build)


def npm_cli(http, releases):
    """releases: {version: (published_at, {lockfile key: version})}"""
    npm_registry(http, "npm", list(releases) + ["12.2.3"])
    for v, (when, bundled) in releases.items():
        http.on("GET", re.escape(f"{GH}{v}") + "$", FakeResponse(body={"published_at": when}))
        http.on("GET", re.escape(f"{RAW}{v}/package-lock.json") + "$",
                FakeResponse(body={"packages": {k: {"version": ver} for k, ver in bundled.items()}}))
    return http


TAR = "/usr/lib/node_modules/npm/node_modules/tar"


def ev(f):
    return f.classification.evidence[-1]


# ---------------------------------------------------------------- Dockerfile parsing (real Dockerfile snapshot)

def test_dockerfile_parsing_on_the_real_dockerfile():
    d = (FIXTURES / "repo" / "Dockerfile").read_text()
    assert npm_spec(d) == (11, None)
    overrides, guard = tool_dir_overrides(d, "/root/.bzt/newman")
    assert guard == ("newman", "6.2.3") and overrides["httpntlm"] == {"underscore": "^1.13.8"}
    assert tool_dir_overrides(d, "/root/.bzt/selenium-taurus/mocha") == ({"serialize-javascript": "^7.0.5"}, None)
    assert npm_spec("RUN npm i -g npm@11.6.2") == (11, "11.6.2")
    assert [" ".join(i.split()) for i in dockerfile_instructions("RUN a \\\n b\n# c\nRUN d")] == ["RUN a b", "RUN d"]


def test_configured_tool_dirs_match_the_package_names_in_javascript_py():
    """config.yaml's npm_tool_dirs must follow bzt/modules/javascript.py (the real file)."""
    from pathlib import Path
    from prisma_graph.config import load_config
    src = (Path(__file__).resolve().parents[2] / "bzt/modules/javascript.py").read_text()
    names = dict(re.findall(r"class (\w+)\(NPM\w*Package\):\s*\n\s*PACKAGE_NAME = \"([^\"]+)\"", src))
    dirs = load_config().evidence.npm_tool_dirs
    assert dirs["/root/.bzt/selenium-taurus/mocha"] == [names["Mocha"], names["JSSeleniumWebdriver"]]
    assert dirs["/root/.bzt/newman"] == [names["Newman"]]


# ---------------------------------------------------------------- npm-internal

def test_npm_internal_upstream_not_bundled():
    http = npm_cli(FakeHttp(), {"11.21.3": ("2026-11-19T21:13:40Z", {"node_modules/tar": "7.5.22"})})
    out = npm_python_evidence(state(finding(TAR)), make_deps(http=http))["findings"][0]
    assert ev(out).verdict == "upstream-not-bundled" and out.classification.label is Label.UPSTREAM_NOT_BUNDLED
    assert out.classification.pending == []


def test_npm_internal_rebuild_clearable_when_a_later_npm_bundles_the_fix():
    http = npm_cli(FakeHttp(), {"11.21.2": ("2026-11-01T00:00:00Z", {"node_modules/tar": "7.5.22"}),
                                "11.21.3": ("2026-12-05T00:00:00Z", {"node_modules/tar": "8.0.1"})})
    out = npm_python_evidence(state(finding(TAR)), make_deps(http=http))["findings"][0]
    assert ev(out).verdict == "rebuild-clearable" and out.classification.label is Label.REBUILD_CLEARABLE
    assert "installed npm 11.21.2" in ev(out).detail


def test_npm_internal_inconclusive_when_the_build_already_had_the_fixed_npm():
    http = npm_cli(FakeHttp(), {"11.21.3": ("2026-11-19T21:13:40Z", {"node_modules/tar": "8.0.1"})})
    out = npm_python_evidence(state(finding(TAR)), make_deps(http=http))["findings"][0]
    assert ev(out).verdict == "inconclusive" and "already bundled" in ev(out).detail
    assert not ev(out).missing                     # every fact is known: the judge may weigh it


def test_npm_internal_without_build_start_is_inconclusive():
    http = npm_cli(FakeHttp(), {"11.21.3": ("2026-12-05T00:00:00Z", {"node_modules/tar": "8.0.1"})})
    out = npm_python_evidence(state(finding(TAR), build=None), make_deps(http=http))["findings"][0]
    assert ev(out).verdict == "inconclusive" and ev(out).missing
    judged, log = judged_as([out], "rebuild-clearable")
    assert judged[0].classification.label is Label.INCONCLUSIVE and "missing evidence" in " ".join(log)


def test_npm_internal_falls_back_to_the_tarball_when_the_tag_is_missing():
    import io, tarfile
    buf = io.BytesIO()
    with tarfile.open(fileobj=buf, mode="w:gz") as tar:
        data = json.dumps({"version": "7.5.22"}).encode()
        info = tarfile.TarInfo("package/node_modules/tar/package.json"); info.size = len(data)
        tar.addfile(info, io.BytesIO(data))
    http = npm_registry(FakeHttp(), "npm", ["11.21.0"])
    http.on("GET", re.escape(f"{RAW}11.21.0/package-lock.json") + "$", FakeResponse(404))
    http.on("GET", r"registry\.npmjs\.org/npm/11\.21\.0$",
            FakeResponse(body={"dist": {"tarball": "https://registry.npmjs.org/npm/-/npm-11.21.0.tgz"}}))
    http.on("GET", r"npm-11\.21\.0\.tgz$", FakeResponse(content=buf.getvalue()))
    out = npm_python_evidence(state(finding(TAR)), make_deps(http=http))["findings"][0]
    assert ev(out).verdict == "upstream-not-bundled" and "bundles tar 7.5.22" in ev(out).detail


# ---------------------------------------------------------------- bzt -install-tools (Newman / Mocha)

CSV_PARSE = "/root/.bzt/newman/node_modules/csv-parse"
GLOB = "/root/.bzt/selenium-taurus/mocha/node_modules/glob"


def newman_world(latest_newman="6.2.3", csv_time="2026-12-05T00:00:00Z"):
    http = npm_registry(FakeHttp(), "newman", ["6.2.2", latest_newman])
    return npm_registry(http, "csv-parse", ["4.16.3", "7.0.2"], times={"7.0.2": csv_time})


def test_tool_rebuild_resolving_the_vulnerable_version_needs_a_fix():
    run = FakeRun({("newman",): {"node_modules/csv-parse": {"version": "4.16.3"}}})
    out = npm_python_evidence(state(finding(CSV_PARSE, "fixed in 7.0.2", "csv-parse", "4.16.3")),
                              make_deps(http=newman_world(), run=run))["findings"][0]
    assert ev(out).verdict == "needs-fix" and out.classification.label is None
    assert out.classification.bucket is Bucket.FIXABLE
    assert run.calls[0][1]["overrides"]["qs"] == "^6.16.0"          # the Dockerfile's overrides were applied


def test_the_tool_check_records_every_package_that_requires_the_flagged_one():
    """Build #20: semver flagged under newman and postman-collection-transformer; postman-collection
    pins it too but sits at no flagged path (deduped). The pinners come from today's resolved tree."""
    run = FakeRun({("newman",): {
        "": {"dependencies": {"newman": "^6.2.3"}},
        "node_modules/newman": {"version": "6.2.3", "dependencies": {"semver": "7.6.3", "postman-collection": "4.4.0"}},
        "node_modules/postman-collection": {"version": "4.4.0", "dependencies": {"semver": "7.5.4"}},
        "node_modules/postman-collection-transformer": {"version": "4.1.8", "dependencies": {"semver": "7.5.4"}},
        "node_modules/semver": {"version": "7.6.3"},
        "node_modules/postman-collection/node_modules/semver": {"version": "7.5.4"},
        "node_modules/qs": {"version": "6.16.0"}}})
    out = npm_python_evidence(state(finding("/root/.bzt/newman/node_modules/semver", "fixed in 7.8.6", "semver",
                                            "7.6.3")), make_deps(http=newman_world(), run=run))["findings"][0]
    assert ev(out).verdict == "needs-fix"
    assert [(p.package, p.version, p.spec) for p in out.classification.pinners] == [
        ("newman", "6.2.3", "7.6.3"), ("postman-collection", "4.4.0", "7.5.4"),
        ("postman-collection-transformer", "4.1.8", "7.5.4")]


def test_tool_rebuild_resolving_a_fix_published_after_build_start_is_rebuild_clearable():
    run = FakeRun({("newman",): {"node_modules/csv-parse": {"version": "7.0.3"}}})
    out = npm_python_evidence(state(finding(CSV_PARSE, "fixed in 7.0.2", "csv-parse", "4.16.3")),
                              make_deps(http=newman_world(), run=run))["findings"][0]
    assert ev(out).verdict == "rebuild-clearable" and out.classification.label is Label.REBUILD_CLEARABLE


def test_tool_rebuild_fix_published_before_build_start_is_inconclusive():
    run = FakeRun({("newman",): {"node_modules/csv-parse": {"version": "7.0.3"}}})
    out = npm_python_evidence(state(finding(CSV_PARSE, "fixed in 7.0.2", "csv-parse", "4.16.3")),
                              make_deps(http=newman_world(csv_time="2026-11-01T00:00:00Z"), run=run))["findings"][0]
    assert ev(out).verdict == "inconclusive" and "before the build" in ev(out).detail


def test_newman_overrides_are_skipped_when_the_dockerfile_guard_would_skip_them():
    run = FakeRun({("newman",): {"node_modules/csv-parse": {"version": "4.16.3"}}})
    out = npm_python_evidence(state(finding(CSV_PARSE, "fixed in 7.0.2", "csv-parse", "4.16.3")),
                              make_deps(http=newman_world(latest_newman="6.2.4"), run=run))["findings"][0]
    assert "overrides" not in run.calls[0][1]
    assert "skips these overrides because newman is 6.2.4" in ev(out).detail


def test_mocha_dir_installs_both_packages_once_for_all_its_rows():
    run = FakeRun({("mocha@11.7.5", "selenium-webdriver@4.23.0"): {
        "node_modules/glob": {"version": "10.5.0"}, "node_modules/minimatch": {"version": "9.0.9"}}})
    rows = [finding(GLOB, "fixed in 14.0.6", "glob", "10.5.0"),
            finding("/root/.bzt/selenium-taurus/mocha/node_modules/minimatch", "fixed in 11.0.1", "minimatch", "9.0.9")]
    out = npm_python_evidence(state(*rows), make_deps(http=FakeHttp(), run=run))["findings"]
    assert [ev(f).verdict for f in out] == ["needs-fix", "needs-fix"]
    assert len(run.calls) == 1 and run.calls[0][1]["overrides"] == {"serialize-javascript": "^7.0.5"}


def test_failed_npm_simulation_is_inconclusive_for_every_row_of_that_dir():
    out = npm_python_evidence(state(finding(GLOB, "fixed in 14.0.6", "glob", "10.5.0")),
                              make_deps(http=FakeHttp(), run=FakeRun(fail="ETIMEDOUT")))
    f = out["findings"][0]
    assert ev(f).verdict == "inconclusive" and "ETIMEDOUT" in ev(f).detail and ev(f).missing
    assert any("could not run" in l for l in out["log"])
    judged, _ = judged_as([f], "rebuild-clearable", BUILD)
    assert judged[0].classification.label is Label.INCONCLUSIVE


# ---------------------------------------------------------------- Python case 6

BZT_PY = "/root/.bzt/python-packages/3.12.3/urllib3-2.7.0.dist-info"


def pypi(http, name, version, uploaded):
    http.on("GET", re.escape(f"https://pypi.org/pypi/{name}/{version}/json") + "$",
            FakeResponse(body={"urls": [{"upload_time_iso_8601": uploaded}]}))
    return http


def test_bzt_tools_python_fix_uploaded_after_build_start_is_rebuild_clearable():
    http = pypi(FakeHttp(), "urllib3", "2.8.0", "2026-12-05T00:00:00Z")
    out = npm_python_evidence(state(finding(BZT_PY, "fixed in 2.8.0", "urllib3", "2.7.0")), make_deps(http=http))
    assert ev(out["findings"][0]).verdict == "rebuild-clearable"


def test_bzt_tools_python_fix_uploaded_before_build_start_needs_a_constraint():
    http = pypi(FakeHttp(), "urllib3", "2.8.0", "2026-11-01T00:00:00Z")
    f = npm_python_evidence(state(finding(BZT_PY, "fixed in 2.8.0", "urllib3", "2.7.0")), make_deps(http=http))
    assert ev(f["findings"][0]).verdict == "needs-fix" and "pip_constraints" in ev(f["findings"][0]).detail


def test_bzt_tools_python_fix_uploaded_inside_the_build_window_is_flagged_window():
    http = pypi(FakeHttp(), "urllib3", "2.8.0", "2026-12-03T12:45:00Z")
    f = npm_python_evidence(state(finding(BZT_PY, "fixed in 2.8.0", "urllib3", "2.7.0")),
                            make_deps(http=http))["findings"][0]
    assert ev(f).verdict == "inconclusive" and ev(f).window and not ev(f).missing


def test_bzt_tools_python_without_a_pypi_upload_time_is_missing_evidence_never_r():
    http = FakeHttp()
    http.on("GET", re.escape("https://pypi.org/pypi/urllib3/2.8.0/json") + "$", FakeResponse(body={"urls": []}))
    f = npm_python_evidence(state(finding(BZT_PY, "fixed in 2.8.0", "urllib3", "2.7.0")),
                            make_deps(http=http))["findings"][0]
    assert ev(f).verdict == "inconclusive" and "no PyPI upload time" in ev(f).detail and ev(f).missing
    judged, _ = judged_as([f], "rebuild-clearable", BUILD)
    assert judged[0].classification.label is Label.INCONCLUSIVE


def test_bzt_tools_python_pinned_by_pip_constraints_needs_a_fix():
    f = finding("/root/.bzt/python-packages/3.12.3/setuptools-79.0.1.dist-info", "fixed in 83.0.0",
                "setuptools", "79.0.1")
    out = npm_python_evidence(state(f), make_deps(http=FakeHttp()))["findings"][0]
    assert ev(out).verdict == "needs-fix" and "pip_constraints (79.0.1)" in ev(out).detail


# ---------------------------------------------------------------- OSV

MOCHA_PKG = "/root/.bzt/selenium-taurus/mocha/node_modules/foo"


def test_osv_proven_fix_promotes_to_fixable_with_the_r_gate_next():
    vuln = {"id": "GHSA-aaaa", "aliases": ["CVE-2026-9"], "affected": [
        {"package": {"name": "foo", "ecosystem": "npm"}, "ranges": [{"events": [{"introduced": "0"}, {"fixed": "2.0.1"}]}]}]}
    http = osv(npm_registry(FakeHttp(), "foo", ["1.0.0", "2.0.0", "2.0.1"]), {("foo", "1.0.0"): [vuln]})
    f = finding(MOCHA_PKG, "needed", "foo", "1.0.0", "CVE-2026-9")
    assert f.classification.pending == [Pending.OSV]
    out = osv_recheck(state(f), make_deps(http=http))["findings"][0]
    c = out.classification
    assert (c.bucket, c.fix_type, c.fixed_versions, c.pending) == (Bucket.FIXABLE, FixType.NPM_OVERRIDE_MOCHA,
                                                                   ["2.0.1"], [Pending.R_GATE])
    assert ev(out).verdict == "fix-found"


def test_osv_last_affected_means_the_next_published_version_is_clean():
    vuln = {"id": "GHSA-bbbb", "aliases": ["CVE-2026-9"], "affected": [
        {"package": {"name": "foo", "ecosystem": "npm"},
         "ranges": [{"events": [{"introduced": "0"}, {"last_affected": "1.4.0"}]}]}]}
    http = osv(npm_registry(FakeHttp(), "foo", ["1.3.0", "1.4.0", "1.4.1", "2.0.0"]), {("foo", "1.3.0"): [vuln]})
    out = osv_recheck(state(finding(MOCHA_PKG, "open", "foo", "1.3.0", "CVE-2026-9")), make_deps(http=http))
    assert out["findings"][0].classification.fixed_versions == ["1.4.1"]


def test_osv_candidate_still_listed_stays_no_released_patch():
    vuln = {"id": "GHSA-cccc", "aliases": ["CVE-2026-9"], "affected": [
        {"package": {"name": "foo", "ecosystem": "npm"}, "ranges": [{"events": [{"introduced": "0"}, {"fixed": "2.0.1"}]}]}]}
    http = osv(npm_registry(FakeHttp(), "foo", ["1.0.0", "2.0.1"]), {("foo", "1.0.0"): [vuln], ("foo", "2.0.1"): [vuln]})
    out = osv_recheck(state(finding(MOCHA_PKG, "needed", "foo", "1.0.0", "CVE-2026-9")), make_deps(http=http))
    c = out["findings"][0].classification
    assert c.bucket is Bucket.NOT_ACTIONABLE and c.label is Label.NO_RELEASED_PATCH and ev(out["findings"][0]).verdict == "no-fix"


def test_osv_not_listing_the_cve_proves_nothing():
    http = osv(npm_registry(FakeHttp(), "foo", ["1.0.0"]), {})
    out = osv_recheck(state(finding(MOCHA_PKG, "needed", "foo", "1.0.0", "CVE-2026-9")), make_deps(http=http))
    assert out["findings"][0].classification.bucket is Bucket.NOT_ACTIONABLE


def test_jartool_osv_is_reported_inconclusive_not_guessed():
    f = finding("/root/.bzt/selenium-taurus/testng-7.11.0.jar", "needed", "testng", "7.11.0", "CVE-2026-9")
    out = osv_recheck(state(f), make_deps(http=FakeHttp()))["findings"][0]
    assert ev(out).verdict == "inconclusive" and out.classification.pending == []


# ---------------------------------------------------------------- counting

def test_rebuild_clearable_counts_distinct_cves_inside_x():
    a = finding(TAR, cve="CVE-A")
    a = a.model_copy(update={"classification": a.classification.model_copy(update={"label": Label.REBUILD_CLEARABLE})})
    b = finding(TAR, cve="CVE-A")
    # SKILL.md: R is what a rebuild clears - a copy still needing a fix keeps the CVE out of R
    c = count([(x, x.classification) for x in (a, b)])
    assert (c.fixable, c.rebuild_clearable) == (1, 0)
    c = count([(x, x.classification) for x in (a, a.model_copy(update={"path": "/other"}))])
    assert (c.fixable, c.rebuild_clearable) == (1, 1)


def test_full_run_resolves_npm_evidence_and_reports_r():
    """End to end on the fake world: scan sample -> classify -> evidence -> recount -> report."""
    from prisma_graph.tests.fakes import artifacts, sample_csv, scan_build, world
    from prisma_graph.tests.helpers import run_graph
    http = artifacts(world(scans=[scan_build(391, "2026-12-03T23:34:12Z")]), 391, csv=sample_csv())
    npm_registry(http, "newman", ["6.2.3"])
    npm_registry(http, "@faker-js/faker", ["5.5.3", "10.5.0"], times={"10.5.0": "2026-12-03T20:00:00Z"})
    run = FakeRun({("newman",): {"node_modules/@faker-js/faker": {"version": "10.5.0"}}})
    final, _ = run_graph(make_deps(http=http, run=run))
    faker = next(f for f in final.findings if f.package == "@faker-js/faker")
    assert faker.classification.label is Label.REBUILD_CLEARABLE
    assert final.counts.rebuild_clearable == 1
    assert any(l.startswith("report: Rebuild-clearable: 1 - no code change") for l in final.log)
    assert any(l.startswith("recount: X") for l in final.log)


# ---------------------------------------------------------------- added after the phase-3 review

def test_fixing_version_minor_lines():
    from prisma_graph.evidence.versions import fixing_version
    assert fixing_version("0.2.0", ["0.1.5", "0.2.4"]) is None
    assert fixing_version("4.2.0", ["4.1.13", "4.2.8"]) is None and fixing_version("4.2.9", ["4.1.13", "4.2.8"]) == "4.2.8"
    assert fixing_version("4.3.0", ["4.1.13", "4.2.8"]) == "4.2.8" and fixing_version("4.0.5", ["4.1.13", "4.2.8"]) is None


def test_pep440_and_numeric_prerelease_ordering():
    from prisma_graph.evidence.versions import compare, is_prerelease
    assert compare("2.0.post1", "2.0") == 1 and compare("1.0rc10", "1.0rc2") == 1 and compare("1.0rc2", "1.0") == -1
    assert not is_prerelease("2.0.post1") and is_prerelease("1.0rc1")


def test_npm_internal_missing_lockfile_key_is_inconclusive_not_upstream_not_bundled():
    http = npm_cli(FakeHttp(), {"11.21.3": ("2026-11-19T21:13:40Z", {"node_modules/other": "1.0.0"})})
    out = npm_python_evidence(state(finding(TAR)), make_deps(http=http))["findings"][0]
    assert ev(out).verdict == "inconclusive" and "has no node_modules/tar" in ev(out).detail


def test_npm_internal_fixed_npm_released_inside_the_build_window_is_inconclusive():
    http = npm_cli(FakeHttp(), {"11.21.2": ("2026-11-01T00:00:00Z", {"node_modules/tar": "7.5.22"}),
                                "11.21.3": ("2026-12-03T12:40:00Z", {"node_modules/tar": "8.0.1"})})
    out = npm_python_evidence(state(finding(TAR)), make_deps(http=http))["findings"][0]
    assert ev(out).verdict == "inconclusive" and "inside the build window" in ev(out).detail and ev(out).window


def test_tool_rebuild_fix_published_inside_the_window_is_inconclusive():
    run = FakeRun({("newman",): {"node_modules/csv-parse": {"version": "7.0.3"}}})
    out = npm_python_evidence(state(finding(CSV_PARSE, "fixed in 7.0.2", "csv-parse", "4.16.3")),
                              make_deps(http=newman_world(csv_time="2026-12-03T12:45:00Z"), run=run))["findings"][0]
    assert ev(out).verdict == "inconclusive" and "inside the build window" in ev(out).detail and ev(out).window


def test_npm_simulation_uses_the_images_npm_major_and_an_isolated_cache():
    run = FakeRun({("newman",): {"node_modules/csv-parse": {"version": "4.16.3"}}})
    deps = make_deps(http=newman_world(), run=run)
    npm_python_evidence(state(finding(CSV_PARSE, "fixed in 7.0.2", "csv-parse", "4.16.3")), deps)
    assert run.calls[0][0][:3] == ["npx", "--yes", "npm@11"]


def test_newman_guard_follows_the_latest_dist_tag_not_the_highest_semver():
    http = newman_world(latest_newman="7.0.0-beta.1")
    http.on("GET", r"registry\.npmjs\.org/newman$", FakeResponse(body={
        "versions": {"6.2.3": {}, "7.0.0": {}}, "dist-tags": {"latest": "6.2.3"}}))
    run = FakeRun({("newman",): {"node_modules/csv-parse": {"version": "4.16.3"}}})
    npm_python_evidence(state(finding(CSV_PARSE, "fixed in 7.0.2", "csv-parse", "4.16.3")), make_deps(http=http, run=run))
    assert "overrides" in run.calls[0][1]        # latest dist-tag is 6.2.3: the build applies the overrides


def test_osv_pagination_is_followed():
    from prisma_graph.clients import WebClient
    from prisma_graph.evidence.pypi_osv import osv_vulns

    class Paged(FakeHttp):
        def request(self, method, url, **kwargs):
            if method == "POST":
                self.calls.append((method, url))
                token = kwargs["json"].get("page_token")
                body = {"vulns": [{"id": "A"}], "next_page_token": "p2"} if not token else {"vulns": [{"id": "B"}]}
                return FakeResponse(body=body)
            return super().request(method, url, **kwargs)

    assert [v["id"] for v in osv_vulns(WebClient(Paged()), "foo", "npm", "1.0.0")] == ["A", "B"]
