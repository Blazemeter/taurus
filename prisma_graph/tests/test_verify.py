"""Phase 6: branch build, branch scan from the console's twistcli JSON, and the decision gate."""
import json
import re

import pytest

from prisma_graph.classify import classify, count
from prisma_graph.nodes import verify
from prisma_graph.state import (AppliedFix, BranchBuild, Bucket, Classification, Evidence, Finding, FixType,
                                GateResult, Label, Pending, PlannedFix, Recipe, RunState,
                                ScanRef, ScanStatus)
from prisma_graph.tests.fakes import FIXTURES, FakeHttp, FakeResponse, osv
from prisma_graph.tests.helpers import make_deps

J = "https://blazect-jenkins.blazemeter.com"
BB = f"{J}/job/taurus-branch-builder"
SCAN = f"{J}/job/prisma-cloud-ondemand-scan"
QUEUE = f"{J}/queue/item/55/"
BRANCH = "CVE-fixes_2026-12-07"
IMAGE = f"us.gcr.io/verdant-bulwark-278/taurus:{BRANCH.lower()}-700"
URLLIB3_PATH = "/usr/local/lib/python3.12/dist-packages/urllib3-2.8.0.dist-info"
BZT_URLLIB3 = "/root/.bzt/python-packages/3.12.3/urllib3-2.8.0.dist-info"


def twistcli(vulns, pkgs, image_id="sha256:branch", tag=f"{BRANCH.lower()}-700"):
    """vulns: [(cve, name, version, type, severity)], pkgs: [(type, name, version, path)]"""
    groups = {}
    for typ, name, version, path in pkgs:
        groups.setdefault(typ, []).append({"name": name, "version": version, "path": path})
    return {"results": [{"entityInfo": {
        "id": image_id, "repoTag": {"registry": "us.gcr.io", "repo": "verdant-bulwark-278/taurus", "tag": tag},
        "vulnerabilities": [{"cve": c, "packageName": n, "packageVersion": v, "packageType": t, "severity": s,
                             "cvss": 7.5, "status": "fixed in 9"} for c, n, v, t, s in vulns],
        "packages": [{"pkgsType": t, "pkgs": p} for t, p in groups.items()]}}]}


def console(data, total=None, extra=""):
    total = len(data["results"][0]["entityInfo"]["vulnerabilities"]) if total is None else total
    return (f"Step 1\n{extra}\nVulnerabilities found for image {IMAGE}: total - {total}, critical - 0\n"
            f"=====DATA{json.dumps(data)}\nFinished: SUCCESS\n")


BASE_PKGS = [("python", "urllib3", "2.8.0", URLLIB3_PATH), ("python", "urllib3", "2.8.0", BZT_URLLIB3),
             ("package", "libfoo", "1.0-1", "/var/lib/dpkg/status")]
AFTER = [("python", "urllib3", "2.9.0", URLLIB3_PATH.replace("2.8.0", "2.9.0")), BASE_PKGS[1], BASE_PKGS[2]]


def world(branch_console="", base_pkgs=BASE_PKGS, http=None, result="SUCCESS"):
    http = http or FakeHttp()
    http.on("GET", rf"{re.escape(SCAN)}/400/artifact/taurus\.json$",
            FakeResponse(text=json.dumps(twistcli([], base_pkgs, "sha256:base"))))
    http.on("POST", rf"{re.escape(BB)}/buildWithParameters\?", FakeResponse(201, headers={"Location": QUEUE}))
    http.on("GET", r"/queue/item/55/api/json$", FakeResponse(body={"executable": {"number": 700}}))
    http.on("GET", rf"{re.escape(BB)}/700/api/json\?", FakeResponse(body={"number": 700, "building": False,
                                                                          "result": result}))
    http.on("GET", rf"{re.escape(BB)}/700/consoleText$", FakeResponse(text=branch_console))
    return http


def row(cve="CVE-1", pkg="urllib3", ver="2.8.0", path=URLLIB3_PATH, fix="fixed in 2.9.0"):
    f = Finding(cve_id=cve, severity="high", cvss=7.5, package=pkg, version=ver, fix_status=fix, path=path)
    return f.model_copy(update={"classification": classify(f)})


def fixed_state(recipe=Recipe.REQUIREMENTS_PIN, pkg="urllib3", ver="2.8.0", path=URLLIB3_PATH,
                fix_type=FixType.PYTHON_REQUIREMENTS, target="2.9.0", findings=None):
    group = f"{fix_type.value}|{pkg}|{ver}|{path}"
    plan = PlannedFix(group=group, fix_type=fix_type, package=pkg, version=ver, path=path, cves=["CVE-1"],
                      recipe=recipe, target_version=target, reason="r")
    applied = AppliedFix(group=group, recipe=recipe, package=pkg, target_version=target, cves=["CVE-1"],
                         outcome="applied", files=["requirements.txt"])
    rows = findings or [row(pkg=pkg, ver=ver, path=path)]
    rows = [r.model_copy(update={"classification": r.classification.model_copy(
        update={"fix_type": fix_type, "pending": [], "label": None})}) if r.cve_id == "CVE-1" and r.path == path else r
        for r in rows]
    return RunState(fix_plan=[plan], applied=[applied], findings=rows, fix_branch=BRANCH,
                    scan=ScanRef(image_url="blazemeter/taurus:unstable", status=ScanStatus.SUCCESS, build_number=400),
                    branch_build=BranchBuild(number=700, image=IMAGE))


def gate(state, http):
    deps = make_deps(http=http)
    state = state.model_copy(update=verify.branch_scan(state, deps))
    out = verify.decision_gate(state, deps)
    return out, state.model_copy(update=out)


def verdicts(out):
    return [v.verdict for v in out["gate"].fixes]


# ---------------------------------------------------------------- step 14

def build(state, http, allow=("jenkins_trigger",)):
    deps = make_deps(http=http, allow=allow)
    state = state.model_copy(update=verify.trigger_branch_build(state, deps))
    return verify.wait_branch_build(state, deps), state


def test_branch_build_is_guarded_and_uses_the_skill_parameters():
    http = world()
    with pytest.raises(Exception, match="blocked jenkins_trigger"):
        verify.trigger_branch_build(RunState(fix_branch=BRANCH), make_deps(http=http))
    out, triggered = build(RunState(fix_branch=BRANCH), http)
    [post] = http.posted()
    assert "branch_name=CVE-fixes_2026-12-07" in post and "public_docker=false" in post and "PERFORM_PRISMA_SCAN=true" in post
    assert triggered.branch_build.queue_url == QUEUE            # checkpointed before the wait
    assert out["branch_build"].image == IMAGE


def test_a_resumed_wait_never_triggers_a_second_build():
    http = world()
    state = RunState(fix_branch=BRANCH, branch_build=BranchBuild(queue_url=QUEUE))
    verify.wait_branch_build(state, make_deps(http=http))
    assert http.posted() == []


def test_a_failed_branch_build_is_a_failed_fix():
    out, _ = build(fixed_state(), world(result="FAILURE"))
    assert out["gate"].outcome == "failed" and "ended FAILURE" in out["stop_reason"] and BB in out["stop_reason"]
    assert out["findings"][0].classification.label is Label.NOT_LANDED


@pytest.mark.parametrize("result", ["ABORTED", "NOT_BUILT", "UNSTABLE"])
def test_an_aborted_or_unstable_build_proves_nothing(result):
    out, _ = build(fixed_state(), world(result=result))
    assert out["gate"].outcome == "inconclusive" and "findings" not in out      # no labels, no lesson


def test_a_branch_build_that_never_finishes_is_not_aborted():
    http = world()
    http.on("GET", rf"{re.escape(BB)}/700/api/json\?", FakeResponse(body={"number": 700, "building": True}))
    out, _ = build(fixed_state(), http)
    assert "still building" in out["stop_reason"] and "not aborted" in out["stop_reason"]
    assert len(http.posted()) == 1


def test_queue_cancel_timeout_and_transient_errors():
    http = world()
    http.on("GET", r"/queue/item/55/api/json$", FakeResponse(body={"cancelled": True}))
    assert "cancelled" in build(fixed_state(), http)[0]["stop_reason"]
    http = world()
    http.on("GET", r"/queue/item/55/api/json$", FakeResponse(body={"executable": None}))
    assert "never left the queue" in build(fixed_state(), http)[0]["stop_reason"]
    http = world()
    http.on("GET", rf"{re.escape(BB)}/700/api/json\?", [FakeResponse(502)] * 4 + [
        FakeResponse(body={"number": 700, "building": False, "result": "SUCCESS"})])
    assert build(fixed_state(), http)[0]["branch_build"].result == "SUCCESS"


# ---------------------------------------------------------------- step 15: scan

def test_real_603_excerpt_parses_and_only_the_printed_ruby_line_counts():
    text = (FIXTURES / "branch_build_603_excerpt.txt").read_text()
    findings, image_id, inventory, total = verify.parse_console(
        text, "us.gcr.io/verdant-bulwark-278/taurus:cve-fixes_2026-11-11-603")
    assert len({(f.cve_id, f.package, f.version) for f in findings}) == total == 5
    assert any(k.startswith("json\x002.9.1") for k in inventory)
    assert [m.group(1)[:36] for m in verify.RUBY_OK.finditer(text)] == ["ruby=3.4.12 (min 3.4.12) json=2.19.9"]
    with pytest.raises(ValueError, match="no twistcli result for this image"):
        verify.parse_console(text, "us.gcr.io/verdant-bulwark-278/taurus:another-1")


def test_console_without_twistcli_json_is_an_error():
    with pytest.raises(ValueError, match="no twistcli result"):
        verify.parse_console("=====DATA{not json\nFinished: SUCCESS\n")


def test_a_count_mismatch_with_the_console_total_is_a_caveat():
    data = twistcli([("CVE-9", "libfoo", "1.0-1", "package", "high")], BASE_PKGS)
    out = verify.branch_scan(fixed_state(), make_deps(http=world(console(data, total=2))))
    assert out["caveats"] and "total - 2" in out["caveats"][0]


# ---------------------------------------------------------------- check 1

def test_gate_passes_when_the_fixed_copy_is_gone_and_counts_y():
    out, final = gate(fixed_state(), world(console(twistcli([], AFTER))))
    assert out["gate"].outcome == "passed" and verdicts(out) == ["landed"]
    c = count((f, f.classification) for f in final.findings)
    assert (c.fixable, c.fixed) == (1, 1)


def test_the_bzt_second_copy_does_not_mask_a_landed_fix():
    data = twistcli([("CVE-1", "urllib3", "2.8.0", "python", "high")], AFTER)
    out, _ = gate(fixed_state(), world(console(data)))
    assert out["gate"].outcome == "passed"


def test_y_needs_every_fixable_copy_of_the_cve_fixed():
    findings = [row(), row(path=BZT_URLLIB3)]
    out, final = gate(fixed_state(findings=findings), world(console(twistcli([], AFTER))))
    c = count((f, f.classification) for f in final.findings)
    assert out["gate"].outcome == "passed" and (c.fixable, c.fixed) == (1, 0)     # still on the .bzt copy


def test_gate_fails_when_the_fixed_copy_is_still_installed():
    data = twistcli([("CVE-1", "urllib3", "2.8.0", "python", "high")], BASE_PKGS)
    out, final = gate(fixed_state(), world(console(data)))
    assert out["gate"].outcome == "failed" and verdicts(out) == ["not-landed"]
    assert final.findings[0].classification.label is Label.NOT_LANDED


@pytest.mark.parametrize("recipe, fix_type, old_path, new_path, pkg, ver, target", [
    (Recipe.RUBY_VERSION_BUMP, FixType.RUBY_GEM,
     "/usr/local/rbenv/versions/3.4.12/lib/ruby/gems/3.4.0/specifications/default",
     "/usr/local/rbenv/versions/3.4.13/lib/ruby/gems/3.4.0/specifications/default", "json", "2.9.1", "3.4.13"),
    (Recipe.DOTNET_SDK_BUMP, FixType.DOTNET_SDK,
     "/usr/share/dotnet/sdk/8.0.426/DotnetTools/dotnet-format/dotnet-format.deps.json",
     "/usr/share/dotnet/sdk/8.0.428/DotnetTools/dotnet-format/dotnet-format.deps.json",
     "system.security.cryptography.pkcs", "8.0.1", "8.0.428"),
])
def test_a_root_moving_bump_that_still_ships_the_old_version_did_not_land(recipe, fix_type, old_path, new_path, pkg,
                                                                           ver, target):
    """Review finding 1: the old version re-appears under the new SDK / Ruby directory."""
    typ = "gem" if pkg == "json" else "nuget"
    data = twistcli([("CVE-1", pkg, ver, typ, "high")], [(typ, pkg, ver, new_path)])
    state = fixed_state(recipe, pkg, ver, old_path, fix_type, target)
    out, final = gate(state, world(console(data), base_pkgs=[(typ, pkg, ver, old_path)]))
    assert out["gate"].outcome == "failed" and verdicts(out) == ["not-landed"]
    c = count((f, f.classification) for f in final.findings)
    assert c.fixed == 0


def test_ruby_only_fix_is_a_runtime_patch_not_a_pr():
    path = "/usr/local/rbenv/versions/3.4.13/lib/ruby/gems/3.4.0/specifications/default"
    data = twistcli([("CVE-1", "json", "2.9.1", "gem", "high")], [("gem", "json", "2.9.1", path)])
    state = fixed_state(Recipe.RUBY_GEM_INSTALL, "json", "2.9.1", path, FixType.RUBY_GEM, "2.19.9")
    text = console(data, extra='#21 [runtimes 5/6] RUN ruby -e \'puts "Ruby CVE check OK: x"\'\n'
                               "#21 5.471 Ruby CVE check OK: ruby=3.4.13 json=2.19.9 resolv=0.7.2")
    out, final = gate(state, world(text, base_pkgs=[("gem", "json", "2.9.1", path)]))
    assert out["gate"].outcome == "runtime-patch-only" and out["no_pr_note"].startswith("runtime patch verified for json")
    assert final.findings[0].classification.label is Label.RUNTIME_PATCHED


def test_the_echoed_ruby_source_or_another_version_is_not_proof():
    path = "/usr/local/rbenv/versions/3.4.13/lib/ruby/gems/3.4.0/specifications/default"
    data = twistcli([("CVE-1", "json", "2.9.1", "gem", "high")], [("gem", "json", "2.9.1", path)])
    state = fixed_state(Recipe.RUBY_GEM_INSTALL, "json", "2.9.1", path, FixType.RUBY_GEM, "2.19.9")
    for extra in ('#21 [runtimes 5/6] RUN ruby -e \'puts "Ruby CVE check OK: json=2.19.9"\'',
                  "#21 5.471 Ruby CVE check OK: ruby=3.4.13 json=2.19.8"):
        out, _ = gate(state, world(console(data, extra=extra), base_pkgs=[("gem", "json", "2.9.1", path)]))
        assert out["gate"].outcome == "failed" and verdicts(out) == ["not-landed"], extra


# ---------------------------------------------------------------- check 2

def new_cve(out):
    return [(n.cve, n.verdict) for n in out["gate"].new_cves]


def test_a_new_cve_on_an_edited_package_fails_the_gate():
    data = twistcli([("CVE-NEW", "urllib3", "2.9.0", "python", "high")], AFTER)
    out, _ = gate(fixed_state(), world(console(data)))
    assert out["gate"].outcome == "failed" and new_cve(out) == [("CVE-NEW", "gate-failing")]
    assert "edited by this run" in out["gate"].new_cves[0].cause


def test_a_new_cve_on_an_unchanged_copy_is_reported_only():
    """Review finding 3: a feed update on the untouched .bzt copy is not the edit's fault."""
    data = twistcli([("PRISMA-2026-1", "urllib3", "2.8.0", "python", "high")], AFTER)
    out, _ = gate(fixed_state(), world(console(data)))
    assert out["gate"].outcome == "passed" and new_cve(out) == [("PRISMA-2026-1", "moved")]


def test_scanner_drift_is_not_gate_failing():
    data = twistcli([("CVE-NEW", "urllib3", "2.9.0", "python", "high")], AFTER)
    http = osv(world(console(data)), {("urllib3", "2.8.0"): [{"id": "GHSA-x", "aliases": ["CVE-NEW"]}]})
    out, _ = gate(fixed_state(), http)
    assert out["gate"].outcome == "passed" and new_cve(out) == [("CVE-NEW", "drift")]


def test_os_drift_through_the_ubuntu_feed():
    state = fixed_state(Recipe.OS_ONLY_UPGRADE, "libfoo", "1.0-1", "/var/lib/dpkg/status", FixType.OS_PACKAGE, "1.0-2")
    data = twistcli([("CVE-OS", "libfoo", "1.0-2", "package", "high")],
                    [("package", "libfoo", "1.0-2", "/var/lib/dpkg/status")] + BASE_PKGS[:2])
    http = world(console(data))
    http.on("GET", r"ubuntu\.com/security/cves/CVE-OS\.json$", FakeResponse(body={"packages": [
        {"name": "libfoo", "statuses": [{"release_codename": "noble", "status": "needed", "description": ""}]}]}))
    out, _ = gate(state, http)
    assert out["gate"].outcome == "passed" and new_cve(out) == [("CVE-OS", "drift")]


def test_only_the_overridden_npm_tree_is_in_scope():
    """Review finding 4: an override on Newman does not put Mocha's tree in scope."""
    newman = "/root/.bzt/newman/node_modules/lodash"
    state = fixed_state(Recipe.NPM_OVERRIDE, "lodash", "4.18.0", newman, FixType.NPM_OVERRIDE_NEWMAN, "4.18.2")
    data = twistcli([("CVE-M", "glob", "10.5.1", "nodejs", "high"), ("CVE-N", "qs", "6.16.1", "nodejs", "high")],
                    [("nodejs", "lodash", "4.18.2", newman),
                     ("nodejs", "glob", "10.5.1", "/root/.bzt/selenium-taurus/mocha/node_modules/glob"),
                     ("nodejs", "qs", "6.16.1", "/root/.bzt/newman/node_modules/qs")])
    base = [("nodejs", "lodash", "4.18.0", newman),
            ("nodejs", "glob", "10.5.0", "/root/.bzt/selenium-taurus/mocha/node_modules/glob"),
            ("nodejs", "qs", "6.16.0", "/root/.bzt/newman/node_modules/qs")]
    out, _ = gate(state, world(console(data), base_pkgs=base))
    assert dict(new_cve(out)) == {"CVE-M": "moved", "CVE-N": "gate-failing"}


def test_a_new_cve_inside_a_new_sdk_tree_fails_the_gate():
    """Review finding 5: a .NET bump re-resolves the whole SDK tree."""
    old = "/usr/share/dotnet/sdk/8.0.426/x.deps.json"
    state = fixed_state(Recipe.DOTNET_SDK_BUMP, "system.text.json", "8.0.1", old, FixType.DOTNET_SDK, "8.0.428")
    data = twistcli([("CVE-D", "newlib", "9.0.0", "nuget", "high")],
                    [("nuget", "newlib", "9.0.0", "/usr/share/dotnet/sdk/8.0.428/y.deps.json")])
    out, _ = gate(state, world(console(data), base_pkgs=[("nuget", "system.text.json", "8.0.1", old),
                                                          ("nuget", "newlib", "8.9.0", old)]))
    assert ("CVE-D", "gate-failing") in new_cve(out)


def test_a_newly_installed_package_outside_every_edited_tree_fails_the_gate():
    """Audit slice 3 #37: a new package fails unless a cause other than the edit is named; an Ubuntu
    `needed` entry is no drift for it (there is no baseline version the advisory could cover)."""
    data = twistcli([("CVE-N", "brandnew", "1.0", "package", "medium")],
                    AFTER + [("package", "brandnew", "1.0", "/var/lib/dpkg/status")])
    http = world(console(data))
    http.on("GET", r"ubuntu\.com/security/cves/CVE-N\.json$", FakeResponse(body={"packages": [
        {"name": "brandnew", "statuses": [{"release_codename": "noble", "status": "needed", "description": ""}]}]}))
    out, _ = gate(fixed_state(), http)
    assert out["gate"].outcome == "failed" and new_cve(out) == [("CVE-N", "gate-failing")]
    assert "newly installed" in out["gate"].new_cves[0].cause


def os_upgrade_state():
    return fixed_state(Recipe.OS_ONLY_UPGRADE, "libfoo", "1.0-1", "/var/lib/dpkg/status", FixType.OS_PACKAGE, "1.0-2")


def test_a_new_os_package_an_apt_only_upgrade_pulls_in_fails_the_gate():
    """Audit slice 3 #36: --only-upgrade re-resolves every OS package, so a new dependency is in scope."""
    dpkg_path = "/var/lib/dpkg/status"
    data = twistcli([("CVE-B", "libbar1", "2.0-1", "package", "high")],
                    [("package", "libfoo", "1.0-2", dpkg_path), ("package", "libbar1", "2.0-1", dpkg_path)]
                    + BASE_PKGS[:2])
    out, _ = gate(os_upgrade_state(), world(console(data)))
    assert out["gate"].outcome == "failed" and new_cve(out) == [("CVE-B", "gate-failing")]
    assert "newly installed" in out["gate"].new_cves[0].cause


def test_an_os_package_that_moves_beside_an_apt_only_upgrade_is_reported_only():
    # SKILL.md step 15: packages that moved without an edit (rebuild re-resolution) are reported, never
    # gate-failing; the re-resolved trees are the npm overrides parent's and the wheel's requirements tree only
    dpkg_path = "/var/lib/dpkg/status"
    data = twistcli([("CVE-B", "libbar1", "2.1-1", "package", "high")],
                    [("package", "libfoo", "1.0-2", dpkg_path), ("package", "libbar1", "2.1-1", dpkg_path)]
                    + BASE_PKGS[:2])
    base = BASE_PKGS + [("package", "libbar1", "2.0-1", dpkg_path)]
    out, _ = gate(os_upgrade_state(), world(console(data), base_pkgs=base))
    assert out["gate"].outcome == "passed" and new_cve(out) == [("CVE-B", "moved")]


def test_a_feed_update_on_an_unchanged_os_package_still_passes_an_apt_only_upgrade():
    dpkg_path = "/var/lib/dpkg/status"
    data = twistcli([("CVE-F", "libqux", "3.0-1", "package", "high")],
                    [("package", "libfoo", "1.0-2", dpkg_path), ("package", "libqux", "3.0-1", dpkg_path)]
                    + BASE_PKGS[:2])
    out, _ = gate(os_upgrade_state(), world(console(data), base_pkgs=BASE_PKGS + [("package", "libqux", "3.0-1",
                                                                                     dpkg_path)]))
    assert out["gate"].outcome == "passed" and new_cve(out) == [("CVE-F", "moved")]
    assert out["gate"].new_cves[0].cause.startswith("unchanged package and paths")


def test_a_new_gem_a_gem_install_pulls_in_fails_the_gate():
    """Audit slice 3 #36: a dependency gem new to the image fails the gate unless another cause is named."""
    spec = "/usr/local/rbenv/versions/3.4.13/lib/ruby/gems/3.4.0/specifications"
    state = fixed_state(Recipe.RUBY_GEM_INSTALL, "json", "2.9.1", f"{spec}/default", FixType.RUBY_GEM, "2.19.9")
    data = twistcli([("CVE-1", "json", "2.9.1", "gem", "high"), ("CVE-G", "newdep", "1.0.0", "gem", "high")],
                    [("gem", "json", "2.9.1", f"{spec}/default"), ("gem", "newdep", "1.0.0", spec)])
    text = console(data, extra="#21 5.471 Ruby CVE check OK: ruby=3.4.13 json=2.19.9")
    out, _ = gate(state, world(text, base_pkgs=[("gem", "json", "2.9.1", f"{spec}/default")]))
    assert out["gate"].outcome == "failed" and verdicts(out) == ["runtime-patched"]
    assert new_cve(out) == [("CVE-G", "gate-failing")] and "newly installed" in out["gate"].new_cves[0].cause


def test_a_newly_installed_package_inside_an_edited_tree_fails_the_gate():
    path = "/usr/local/lib/python3.12/dist-packages/brandnew-1.0.dist-info"
    data = twistcli([("CVE-N", "brandnew", "1.0", "python", "medium")], AFTER + [("python", "brandnew", "1.0", path)])
    out, _ = gate(fixed_state(), world(console(data)))
    assert out["gate"].outcome == "failed" and new_cve(out) == [("CVE-N", "gate-failing")]


# ---------------------------------------------------------------- Y and labels

def test_a_failed_gate_counts_no_y_even_for_fixes_that_are_gone():
    data = twistcli([("CVE-NEW", "urllib3", "2.9.0", "python", "high")], AFTER)
    out, final = gate(fixed_state(), world(console(data)))
    assert out["gate"].outcome == "failed" and verdicts(out) == ["landed"]
    assert count((f, f.classification) for f in final.findings).fixed == 0


def test_only_the_planned_rows_get_marked():
    """Review finding 8c: a rebuild-clearable row on the same package is not touched."""
    other = row(cve="CVE-R")
    other = other.model_copy(update={"classification": other.classification.model_copy(
        update={"label": Label.REBUILD_CLEARABLE, "fix_type": FixType.PYTHON_REQUIREMENTS, "pending": []})})
    out, final = gate(fixed_state(findings=[row(), other]), world(console(twistcli([], AFTER))))
    labels = {f.cve_id: (f.classification.label, f.classification.fixed) for f in final.findings}
    assert labels == {"CVE-1": (None, True), "CVE-R": (Label.REBUILD_CLEARABLE, False)}


def test_a_missing_baseline_inventory_is_an_error():
    http = world(console(twistcli([], AFTER)))
    http.on("GET", rf"{re.escape(SCAN)}/400/artifact/taurus\.json$", FakeResponse(404))
    with pytest.raises(ValueError, match="no taurus.json inventory"):
        gate(fixed_state(), http)


def test_the_report_shows_every_section_of_the_gate():
    from prisma_graph.nodes.report import report
    data = twistcli([("PRISMA-2026-1", "urllib3", "2.8.0", "python", "high")], AFTER)
    _, final = gate(fixed_state(), world(console(data)))
    lines = report(final, make_deps())["log"]
    assert any(l.startswith("report: decision gate: passed") for l in lines)
    assert any(l.startswith("report:   landed: urllib3 2.8.0 -> 2.9.0") for l in lines)
    assert any(l.startswith("report:   moved, reported only: PRISMA-2026-1") for l in lines)


# ---------------------------------------------------------------- the branch rebuild settles R (build #17)

def os_row(cve, pkg, ver, label, gate_verdict="rebuild-clearable", fixed=("9",), path="/var/lib/dpkg/status"):
    """A row left to the rebuild: rebuild-clearable, or the rebuild gate was inconclusive."""
    f = Finding(cve_id=cve, severity="medium", package=pkg, version=ver, fix_status="needed", path=path)
    c = Classification(bucket=Bucket.FIXABLE, category="4", label=label, fix_type=FixType.OS_PACKAGE,
                       fixed_versions=list(fixed), evidence=[Evidence(kind=Pending.R_GATE, verdict=gate_verdict,
                                                                      detail="d")])
    return f.model_copy(update={"classification": c})


def settled(rows, flagged, outcome="passed"):
    out, final = gate(fixed_state(findings=[row(), *rows]), world(console(twistcli(flagged, AFTER))))
    assert out["gate"].outcome == outcome
    return out, final, {f.package: f.classification for f in final.findings}


def test_the_branch_rebuild_settles_every_row_left_to_the_rebuild():
    """Build #17: tar was R and cups inconclusive; branch build #607 installed both fixes and
    Prisma still flagged them. R must be 0, not 2. A row the rebuild cleared stays (or becomes) R."""
    rows = [os_row("CVE-T", "tar", "1.35-0.4", Label.REBUILD_CLEARABLE, fixed=("1.35-0.5",)),
            os_row("CVE-C", "cups", "2.4-7.14", Label.INCONCLUSIVE, "inconclusive", fixed=("2.4-7.16",)),
            os_row("CVE-K", "keep", "1.0", Label.REBUILD_CLEARABLE),
            os_row("CVE-G", "gone", "1.0", Label.INCONCLUSIVE, "inconclusive"),
            os_row("CVE-N", "npmish", "1.0", Label.INCONCLUSIVE, "needs-fix")]       # not left by the R gate
    flagged = [("CVE-T", "tar", "1.35-0.5", "package", "medium"), ("CVE-C", "cups", "2.4-7.16", "package", "medium"),
               ("CVE-K", "keep", "1.0", "package", "medium"), ("CVE-N", "npmish", "1.0", "package", "medium")]
    out, final, by = settled(rows, flagged)
    assert by["tar"].label is Label.NOT_LANDED and by["tar"].scanner_lag
    assert by["tar"].note.startswith("branch build #700 installed 1.35-0.5 (fixed in 1.35-0.5), but the scanner")
    assert by["cups"].label is Label.NOT_LANDED and by["cups"].scanner_lag
    # same version on the branch: maybe cached layers (master builds --no-cache), not proof either way
    assert by["keep"].label is Label.INCONCLUSIVE and not by["keep"].scanner_lag
    assert by["gone"].label is Label.REBUILD_CLEARABLE                             # the rebuild cleared it
    assert by["gone"].evidence[-1].verdict == "rebuild-clearable"                  # the PR line shows why
    assert by["npmish"].label is Label.INCONCLUSIVE                                # untouched
    c = count((f, f.classification) for f in final.findings)
    assert c.rebuild_clearable == 1
    assert "settle_rebuild: installed but still flagged: cups, tar" in out["log"]
    assert [d.split(" (")[0] for d in out["disproved"]] == ["tar 1.35-0.4", "cups 2.4-7.14"]
    assert out["disproved"][0].startswith("tar 1.35-0.4 (CVE-T): judged rebuild-clearable; branch build #700")


def test_the_same_version_on_a_cached_branch_build_is_inconclusive_never_disproved():
    """slice5 #48: taurus-branch-builder reuses cached layers, master builds --no-cache. A row still at the
    same version on the branch is not proof a rebuild does not fix it: inconclusive, no lesson input,
    and never counted R (so no R-only PR is opened on it)."""
    from prisma_graph.nodes import deliver
    from prisma_graph.tests.test_deliver import deps_for
    rows = [os_row("CVE-K", "keep", "1.0", Label.REBUILD_CLEARABLE),
            os_row("CVE-I", "inc", "1.0", Label.INCONCLUSIVE, "inconclusive")]
    flagged = [("CVE-K", "keep", "1.0", "package", "medium"), ("CVE-I", "inc", "1.0", "package", "medium")]
    out, final, by = settled(rows, flagged)
    for pkg in ("keep", "inc"):
        assert by[pkg].label is Label.INCONCLUSIVE and not by[pkg].scanner_lag
        assert "may have reused cached layers" in by[pkg].note
        assert by[pkg].evidence[-1].verdict == "inconclusive"
    assert out["disproved"] == []
    assert "settle_rebuild: same version on the branch, maybe cached layers: inc, keep" in out["log"]
    counts = count((f, f.classification) for f in final.findings)
    assert counts.rebuild_clearable == 0
    # no fix PR (the gate is set aside) and nothing rebuild-clearable left: no R-only PR
    state = final.model_copy(update={"gate": None, "counts": counts})
    assert deliver.decide_delivery(state, deps_for())["delivery"] is not deliver.PrKind.R_ONLY


BRANCH_STEPS = """[2026-12-28T10:00:01.000Z] #7 [system-deps 2/9] RUN apt-get update &&     apt-get install -y libran
#7 0.512 Setting up libran (1.0) ...
#7 DONE 12.3s
#8 [system-deps 3/9] RUN apt-get install -y libcached
#8 CACHED
#9 [system-deps 4/9] RUN curl -fsSL https://deb.example/setup_22.x &&     apt-get install -y nodejs
#9 DONE 3.0s
#10 [a 1/2] RUN apt-get install -y libtwice
#10 DONE 1.0s
#11 [b 1/2] RUN apt-get install -y libtwice
#11 CACHED
#12 [b 2/2] RUN apt-get install -y libfailed
#12 ERROR: process did not complete successfully
"""
RAN = "RUN apt-get update &&     apt-get install -y libran"        # the master log keeps the indent
CACHED = "RUN apt-get install -y libcached"
NODE = "RUN curl -fsSL https://deb.example/setup_${NODE_VERSION}.x &&     apt-get install -y nodejs"


def test_build_steps_reads_buildkit_and_classic_consoles():
    steps = verify.build_steps(BRANCH_STEPS)
    assert steps["RUN apt-get update && apt-get install -y libran"] == "ran"
    assert steps["RUN apt-get install -y libcached"] == "cached"
    assert steps["RUN apt-get install -y libtwice"] == "cached"         # one occurrence cached: not proof
    assert steps["RUN apt-get install -y libfailed"] == "unknown"
    classic = ("Step 4/9 : RUN apt-get install -y liba\n ---> Running in 1f2e3d\nSetting up liba (1.0) ...\n"
               "Step 5/9 : RUN apt-get install -y libb\n ---> Using cache\n ---> 0a1b2c\n"
               "Step 6/9 : COPY x /x\n")
    assert verify.build_steps(classic) == {"RUN apt-get install -y liba": "ran", "RUN apt-get install -y libb": "cached",
                                           "COPY x /x": "unknown"}
    # the real taurus-branch-builder console (BuildKit): a step with output but no DONE in the excerpt
    real = verify.build_steps((FIXTURES / "branch_build_603_excerpt.txt").read_text())
    assert list(real.values()) == ["unknown"] and next(iter(real)).startswith('RUN eval "$(/usr/local/rbenv/bin/rbenv')


def test_the_same_version_is_proof_only_on_a_step_the_branch_build_ran():
    """Review of db58f397: taurus-branch-builder keeps its layer cache and the graph re-applies the same
    unmerged fix every run, so a step after the edit can be a cache hit. The same version is proof
    (not-landed, disproved) only when the console shows the row's install step ran; a CACHED step, one
    the console does not show, one cached in another stage or an unknown step stays inconclusive."""
    def step_row(pkg, steps):
        r = os_row(f"CVE-{pkg}", pkg, "1.0", Label.REBUILD_CLEARABLE)
        r.classification.install_steps = steps
        return r
    rows = [step_row("ran", [RAN]), step_row("node", [NODE]), step_row("cached", [CACHED]),
            step_row("both", [RAN, CACHED]), step_row("twice", ["RUN apt-get install -y libtwice"]),
            step_row("missing", ["RUN apt-get install -y libelsewhere"]), step_row("unknown", [])]
    flagged = [(f"CVE-{r.package}", r.package, "1.0", "package", "medium") for r in rows]
    out, final = gate(fixed_state(findings=[row(), *rows]),
                      world(console(twistcli(flagged, AFTER), extra=BRANCH_STEPS)))
    by = {f.package: f.classification for f in final.findings}
    for pkg in ("ran", "node"):                 # BuildKit prints ${NODE_VERSION} expanded: still the step
        assert by[pkg].label is Label.NOT_LANDED and "ran its install step, not a cached layer" in by[pkg].note
    assert sorted(d.split(" (")[0] for d in out["disproved"]) == ["node 1.0", "ran 1.0"]
    for pkg in ("cached", "both", "twice", "missing", "unknown"):
        assert by[pkg].label is Label.INCONCLUSIVE and "may have reused cached layers" in by[pkg].note
    # no step lines in the console (or none kept): every same-version row may be cached
    out, final = gate(fixed_state(findings=[row(), *rows]), world(console(twistcli(flagged, AFTER))))
    assert out["disproved"] == [] and final.branch_steps == {}


def test_an_exactly_pinned_row_at_the_same_version_is_not_landed_never_cached():
    """The pin forces the same version on master too: the cached-layer caveat does not apply."""
    pinned = os_row("CVE-P", "pinned", "1.0", Label.INCONCLUSIVE, "inconclusive")
    pinned.classification.pins = {"pinned": "RUN apt-get install -y pinned=1.0"}
    _, _, by = settled([pinned], [("CVE-P", "pinned", "1.0", "package", "medium")])
    assert by["pinned"].label is Label.NOT_LANDED and "exact apt pin" in by["pinned"].note


def test_an_in_window_row_stays_inconclusive_even_when_the_branch_scan_shows_it_gone():
    """A fix published inside the master build window is inconclusive, never R (SKILL.md): gone from
    the branch scan, the gate passed and this run did not edit it still does not promote it."""
    w = os_row("CVE-W", "inwin", "1.0", Label.INCONCLUSIVE, "inconclusive")
    w.classification.evidence[-1].window = True
    g = os_row("CVE-G", "outwin", "1.0", Label.INCONCLUSIVE, "inconclusive")
    _, _, by = settled([w, g], [])
    assert by["inwin"].label is Label.INCONCLUSIVE
    assert by["outwin"].label is Label.REBUILD_CLEARABLE


def test_a_new_version_still_below_the_fix_or_with_no_known_fix_is_never_a_suppression_candidate():
    rows = [os_row("CVE-B", "below", "1.0-1", Label.REBUILD_CLEARABLE, fixed=("1.0-5",)),
            os_row("CVE-U", "unknown", "1.0-1", Label.REBUILD_CLEARABLE, fixed=())]
    flagged = [("CVE-B", "below", "1.0-3", "package", "medium"), ("CVE-U", "unknown", "1.0-3", "package", "medium")]
    _, _, by = settled(rows, flagged)
    assert by["below"].label is Label.NOT_LANDED and not by["below"].scanner_lag
    assert "still below the fix (1.0-5)" in by["below"].note
    assert not by["unknown"].scanner_lag        # no fix list: the branch row's "fixed in 9" is used, 1.0-3 is below
    pkg = rows[0].model_copy(update={"classification": rows[0].classification.model_copy(
        update={"fix_type": FixType.NPM_DIRECT})})
    assert verify._at_or_past_fix(pkg, "not-a-version", ["1.0"]) is None       # cannot tell: never a suppression


def test_another_copy_of_the_cve_says_nothing_about_this_one():
    """The bundled copy is cleared by the rebuild; the same CVE in another tool's tree stays. R stays R."""
    rows = [os_row("CVE-M", "minimatch", "3.0", Label.REBUILD_CLEARABLE, path="/usr/lib/node_modules/npm/x")]
    flagged = [("CVE-M", "minimatch", "3.0", "nodejs", "medium")]
    pkgs = AFTER + [("nodejs", "minimatch", "3.0", "/usr/lib/node_modules/newman/y")]
    out, final = gate(fixed_state(findings=[row(), *rows]), world(console(twistcli(flagged, pkgs))))
    by = {f.package: f.classification for f in final.findings}
    assert by["minimatch"].label is Label.REBUILD_CLEARABLE


def test_no_promotion_to_r_when_the_gate_failed_or_this_run_edited_the_package():
    rows = [os_row("CVE-G", "gone", "1.0", Label.INCONCLUSIVE, "inconclusive")]
    failing = [("CVE-1", "urllib3", "2.8.0", "python", "high")]                     # the fix did not land
    out, final = gate(fixed_state(findings=[row(), *rows]), world(console(twistcli(failing, BASE_PKGS))))
    assert out["gate"].outcome == "failed"
    assert {f.package: f.classification for f in final.findings}["gone"].label is Label.INCONCLUSIVE
    # an inconclusive copy of the package this run edited: its edit, not the rebuild, cleared it
    edited = [os_row("CVE-E", "urllib3", "2.8.0", Label.INCONCLUSIVE, "inconclusive", path=URLLIB3_PATH)]
    _, _, by = settled(edited, [])
    assert by["urllib3"].label is Label.INCONCLUSIVE


def test_no_branch_scan_leaves_rebuild_rows_alone():
    rows = [row(), os_row("CVE-T", "tar", "1.35-0.4", Label.REBUILD_CLEARABLE)]
    state = fixed_state(findings=rows).model_copy(update={"branch_build": None})
    findings, log, disproved = verify.settle_rebuild(state, state.findings, GateResult(outcome="passed"))
    assert findings == state.findings and log == [] and disproved == []


def test_a_disproved_model_call_names_the_model_and_its_lesson_for_the_lesson_step():
    judged = os_row("CVE-J", "libj", "1.0", Label.REBUILD_CLEARABLE, "inconclusive")
    c = judged.classification
    judged = judged.model_copy(update={"classification": c.model_copy(update={"evidence": c.evidence + [
        Evidence(kind=Pending.JUDGMENT, verdict="rebuild-clearable", detail="published after the push "
                 "(lesson: libj clears on rebuild)")]})})
    out, _, by = settled([judged], [("CVE-J", "libj", "1.1", "package", "medium")])     # still below the fix 9
    assert by["libj"].label is Label.NOT_LANDED
    assert out["disproved"][0].startswith("libj 1.0 (CVE-J): judged rebuild-clearable (the model's call, not the "
                                          "evidence steps': published after the push (lesson: libj clears on rebuild))")


def test_a_model_overruling_an_inconclusive_gate_leaves_the_row_out_of_the_settle():
    c = os_row("CVE-1", "x", "1.0", Label.INCONCLUSIVE, "inconclusive").classification
    assert verify._rebuild_candidate(c)
    later = c.model_copy(update={"evidence": c.evidence + [Evidence(kind=Pending.JUDGMENT, verdict="needs-fix",
                                                                    detail="d")]})
    assert not verify._rebuild_candidate(later)       # the plan step owns it now, not the rebuild
