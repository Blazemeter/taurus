"""Classification rules (SKILL.md categories 0-3) and step-5 counting."""
import pytest

from prisma_graph.classify import classify, count, fixed_versions, table_order
from prisma_graph.scanparse import parse_csv
from prisma_graph.state import Bucket, Finding, FixType, Label, Pending
from prisma_graph.tests.fakes import FIXTURES


def f(path, fix="fixed in 1.2.3", cve="CVE-2026-1", pkg="pkg", ver="1.0.0", sev="high", cvss=7.5, raw_type=None):
    return Finding(cve_id=cve, severity=sev, cvss=cvss, package=pkg, version=ver, fix_status=fix, path=path,
                   raw={"packageType": raw_type} if raw_type else {})


def test_fixed_versions_parsing():
    assert fixed_versions("fixed in 2.7.0") == ["2.7.0"]
    assert fixed_versions("fixed in 14.0.2, 13.0.7") == ["14.0.2", "13.0.7"]
    assert fixed_versions("fixed in 11.0.0-rc.2, 10.0.13, 9.0.21,...") == ["11.0.0-rc.2", "10.0.13", "9.0.21"]
    assert fixed_versions("needed") == [] and fixed_versions("") == []


# ---------------------------------------------------------------- category 0

def test_ubuntu_esm_only_is_z_with_feed_recheck():
    c = classify(f("/var/lib/dpkg/status", "fixed in 1.24.2-1ubuntu4+esm1"))
    assert (c.bucket, c.category, c.label) == (Bucket.NOT_ACTIONABLE, "0", Label.UBUNTU_ESM)
    assert c.pending == [Pending.UBUNTU_FEED]


def test_esm_with_a_non_esm_alternative_is_not_prefiltered():
    c = classify(f("/var/lib/dpkg/status", "fixed in 1.2-1ubuntu0.3, 1.2-1ubuntu0.2+esm1"))
    assert (c.bucket, c.fix_type) == (Bucket.FIXABLE, FixType.OS_PACKAGE)
    assert c.pending == [Pending.R_GATE]


def test_tilde_esm_is_esm():
    assert classify(f("/var/lib/dpkg/status", "fixed in 7:6.1.1-3ubuntu5~esm2")).label is Label.UBUNTU_ESM


def test_k6_internal_regardless_of_fix_status():
    assert classify(f("/usr/bin/k6", "fixed in 1.47.0")).label is Label.K6_INTERNAL
    assert classify(f("/usr/bin/k6", "needed")).label is Label.K6_INTERNAL


def test_distro_pip_only_for_the_apt_copy():
    assert classify(f("/usr/lib/python3/dist-packages/pip-24.0.dist-info", "fixed in 26.2")).label is Label.DISTRO_PIP
    c = classify(f("/usr/local/lib/python3.12/dist-packages/pip-25.0.dist-info", "fixed in 26.2"))
    assert (c.bucket, c.fix_type) == (Bucket.FIXABLE, FixType.PYTHON_REQUIREMENTS)


def test_jdk_later_major_only():
    jdk = "/usr/lib/jvm/java-11-openjdk-amd64"
    assert classify(f(jdk, "fixed in 22.0.1, 18, 12", ver="11.0.31")).label is Label.JDK_LATER_MAJOR
    c = classify(f(jdk, "fixed in 11.0.32, 17.0.1", ver="11.0.31"))
    assert (c.bucket, c.fix_type) == (Bucket.FIXABLE, FixType.OS_PACKAGE)


# ---------------------------------------------------------------- category 1

@pytest.mark.parametrize("path", ["/root/.bzt/jmeter-taurus/5.5/lib/tika-core-1.28.3.jar",
                                  "/root/.bzt/gatling-taurus/3.9.5/lib/netty-codec-http-4.1.92.Final.jar",
                                  "/tmp/jmeter-plugins-manager-1.11.jar8296132425104962714.jar"])
def test_jmeter_gatling_is_out_of_scope_whatever_the_fix_status(path):
    for fix in ("fixed in 9.9.9", "open", "needed"):
        c = classify(f(path, fix))
        assert (c.bucket, c.category, c.label) == (Bucket.NOT_ACTIONABLE, "1", Label.JMETER_GATLING)


# ---------------------------------------------------------------- no released patch

def test_no_released_patch_os_row_waits_on_the_ubuntu_feed():
    c = classify(f("/var/lib/dpkg/status", "needed"))
    assert (c.bucket, c.label, c.pending) == (Bucket.NOT_ACTIONABLE, Label.NO_RELEASED_PATCH, [Pending.UBUNTU_FEED])


def test_no_released_patch_npm_row_waits_on_osv_but_prisma_ids_never_do():
    path = "/root/.bzt/selenium-taurus/mocha/node_modules/mocha"
    assert classify(f(path, "open", cve="GHSA-xxxx-yyyy-zzzz")).pending == [Pending.OSV]
    assert classify(f(path, "open", cve="PRISMA-2022-0335")).pending == []


# ---------------------------------------------------------------- category 2

def test_dotnet_sdk_component_is_provisional_manual():
    c = classify(f("/usr/share/dotnet/sdk/8.0.426/DotnetTools/dotnet-format/dotnet-format.deps.json",
                   "fixed in 11.0.0-rc.2, 10.0.13, 9.0.21,..."))
    assert (c.bucket, c.category, c.label) == (Bucket.NOT_ACTIONABLE, "2", Label.DOTNET_NO_SERVICING)
    assert c.pending == [Pending.DOTNET_SERVICING] and "truncated" in c.note


def test_dotnet_runtime_is_an_sdk_bump():
    c = classify(f("/usr/share/dotnet/dotnet", "fixed in 8.0.30"))
    assert (c.bucket, c.fix_type, c.pending) == (Bucket.FIXABLE, FixType.DOTNET_SDK, [])


# ---------------------------------------------------------------- category 3

@pytest.mark.parametrize("path, fix_type, pending", [
    ("/root/.bzt/newman/node_modules/csv-parse", FixType.NPM_OVERRIDE_NEWMAN, [Pending.R_GATE]),
    ("/root/.bzt/selenium-taurus/mocha/node_modules/glob", FixType.NPM_OVERRIDE_MOCHA, [Pending.R_GATE]),
    ("/root/.bzt/selenium-taurus/wdio/node_modules/foo", FixType.NPM_DIRECT, [Pending.R_GATE]),
    ("/root/.bzt/selenium-taurus/testng-7.11.0.jar", FixType.JARTOOL, []),
    ("/usr/lib/node_modules/npm/node_modules/tar", FixType.NPM_INTERNAL, [Pending.NPM_LOCKFILE]),
    ("/usr/local/rbenv/versions/3.4.13/lib/ruby/gems/3.4.0/specifications/default", FixType.RUBY_GEM, []),
    ("/root/.bzt/python-packages/3.12.3/urllib3-2.8.0.dist-info", FixType.PYTHON_BZT_TOOLS, [Pending.R_GATE]),
    ("/usr/local/lib/python3.12/dist-packages/urwid-3.0.5.dist-info", FixType.PYTHON_REQUIREMENTS, []),
    ("/usr/local/lib/python3.12/dist-packages/setuptools/_vendor/wheel-0.45.1.dist-info",
     FixType.PYTHON_SETUPTOOLS_VENDORED, []),
    ("/usr/lib/python3/dist-packages/certifi-2023.11.17.egg-info", FixType.PYTHON_DISTRO, [Pending.R_GATE]),
    ("/var/lib/dpkg/status", FixType.OS_PACKAGE, [Pending.R_GATE]),
    ("", FixType.OS_PACKAGE, [Pending.R_GATE]),
    ("/usr/lib/x86_64-linux-gnu/libfoo.so.1", FixType.OS_PACKAGE, [Pending.R_GATE]),
])
def test_category_3_fix_type_by_path(path, fix_type, pending):
    c = classify(f(path))
    assert (c.bucket, c.category, c.fix_type, c.pending) == (Bucket.FIXABLE, "3", fix_type, pending)


def test_npm_internal_is_never_read_as_an_os_package():
    assert classify(f("/usr/lib/node_modules/npm/node_modules/undici")).fix_type is FixType.NPM_INTERNAL


@pytest.mark.parametrize("path", ["/bin/tar", "/usr/bin/perl", "/usr/sbin/login", "/usr/share/perl/5.38/Foo.pm"])
def test_os_paths_outside_usr_lib_are_os_packages(path):
    """SKILL.md "OS packages": a system package's path is in /usr/, /lib/ or /bin/, not only /usr/lib/."""
    c = classify(f(path))
    assert (c.bucket, c.fix_type) == (Bucket.FIXABLE, FixType.OS_PACKAGE)


@pytest.mark.parametrize("path, raw_type", [("/usr/local/bin/tool", None), ("/usr/share/java/foo.jar", "jar"),
                                            ("/usr/bin/gotool", "go")])
def test_usr_local_and_non_package_binaries_are_not_read_as_os_packages(path, raw_type):
    assert classify(f(path, raw_type=raw_type)).bucket is Bucket.UNCLASSIFIED


def test_unknown_path_is_unclassified_not_guessed():
    c = classify(f("/opt/something/else.bin"))
    assert (c.bucket, c.category) == (Bucket.UNCLASSIFIED, "?") and "/opt/something/else.bin" in c.note


# ---------------------------------------------------------------- counting

def test_a_cve_with_any_fixable_occurrence_counts_in_x_only():
    pairs = [(x, classify(x)) for x in [
        f("/usr/lib/node_modules/npm/node_modules/brace-expansion", cve="CVE-A"),
        f("/root/.bzt/jmeter-taurus/5.5/lib/a.jar", cve="CVE-A"),
        f("/root/.bzt/jmeter-taurus/5.5/lib/b.jar", cve="CVE-B"),
        f("/var/lib/dpkg/status", "needed", cve="CVE-B"),
        f("/var/lib/dpkg/status", "needed", cve="CVE-C"),
    ]]
    c = count(pairs)
    assert (c.fixable, c.not_actionable, c.raw_total) == (1, 2, 5)
    assert c.z_breakdown == {"jmeter-gatling": 1, "no-released-patch": 1}   # CVE-B once, first label wins
    assert c.provisional


def test_table_order_is_severity_then_cvss():
    rows = [f("", sev="medium", cvss=9.0, cve="M"), f("", sev="critical", cvss=7.0, cve="C"),
            f("", sev="high", cvss=8.0, cve="H1"), f("", sev="high", cvss=9.0, cve="H2"),
            f("", sev="", cvss=None, cve="U")]
    assert [x.cve_id for x, _ in table_order((x, None) for x in rows)] == ["C", "H2", "H1", "M", "U"]


def test_scan_400_regression():
    """All 477 rows of the real scan #400 (2026-12-07): the classification of a known scan
    must not drift without a reason. Checked by hand against SKILL.md at the time."""
    findings, _ = parse_csv((FIXTURES / "scan_400_full.csv").read_text())
    c = count((x, classify(x)) for x in findings)
    assert (c.raw_total, c.fixable, c.not_actionable, c.unclassified) == (477, 34, 408, 0)
    assert c.z_breakdown == {"jmeter-gatling": 115, "k6-internal": 2, "distro-pip": 1,
                             "no-released-patch": 173, "ubuntu-esm": 115, "dotnet-no-servicing": 2}
    assert c.pending == {"ubuntu-feed": 282, "nodejs-upstream": 7, "r-gate": 8, "npm-lockfile": 26,
                         "dotnet-servicing": 2}
    assert c.provisional
    assert c.raw_by_severity == {"critical": 7, "high": 81, "medium": 339, "low": 46, "negligible": 4}


# ---------------------------------------------------------------- added after the phase-2 review

def test_nodesource_nodejs_needs_the_upstream_check_not_the_ubuntu_feed():
    c = classify(f("/var/lib/dpkg/status", "needed", cve="CVE-2024-27983", pkg="nodejs", ver="22.23.5-1nodesource1"))
    assert (c.label, c.pending) == (Label.NO_RELEASED_PATCH, [Pending.NODEJS_UPSTREAM])


def test_empty_path_is_an_os_package_only_for_os_package_types():
    os_row = f("", raw_type="package")
    jar_row = f("", raw_type="jar")
    assert classify(os_row).fix_type is FixType.OS_PACKAGE
    assert classify(jar_row).bucket is Bucket.UNCLASSIFIED


def test_truncated_jdk_list_is_not_proof_of_later_major_only():
    c = classify(f("/usr/lib/jvm/java-11-openjdk-amd64", "fixed in 25, 21.0.5, 17.0.13,...", ver="11.0.31"))
    assert c.bucket is Bucket.UNCLASSIFIED and "truncated" in c.note


def test_dotnet_sdk_row_without_a_fix_is_still_category_2():
    c = classify(f("/usr/share/dotnet/sdk/8.0.426/x.deps.json", "needed"))
    assert (c.category, c.label, c.pending) == ("2", Label.DOTNET_NO_SERVICING, [Pending.DOTNET_SERVICING])


def test_counts_are_final_only_when_nothing_is_pending_or_unclassified():
    done = count([(x, classify(x)) for x in [f("/root/.bzt/jmeter-taurus/5.5/lib/a.jar"), f("/usr/bin/k6")]])
    assert not done.provisional
    assert count([(x, classify(x)) for x in [f("/opt/x")]]).provisional


def test_scan_400_golden_per_row():
    """Every row of scan #400 against its recorded verdict, so a row moving between labels or
    pending kinds shows up even when the totals stay the same."""
    import json
    findings, _ = parse_csv((FIXTURES / "scan_400_full.csv").read_text())
    golden = json.loads((FIXTURES / "scan_400_golden.json").read_text())
    actual = [_verdict(x, classify(x)) for x in findings]
    assert len(actual) == len(golden)
    diffs = [(g, a) for g, a in zip(golden, actual) if g != a]
    assert diffs == [], diffs[:5]


def _verdict(x, c):
    return {"cve": x.cve_id, "package": x.package, "version": x.version, "path": x.path,
            "bucket": c.bucket.value, "category": c.category,
            "label": c.label.value if c.label else None,
            "fix_type": c.fix_type.value if c.fix_type else None,
            "pending": [p.value for p in c.pending]}
