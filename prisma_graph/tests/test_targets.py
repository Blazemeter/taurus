"""Phase 9 follow-up: fix targets are checked to exist before the edit agent writes them."""
import pytest

from prisma_graph.classify import classify
from prisma_graph.fixes import targets
from prisma_graph.nodes import plan
from prisma_graph.nodes.plan import Decision, RepoFacts
from prisma_graph.state import Finding, Label
from prisma_graph.tests.fakes import FakeHttp, FakeResponse, ruby_world
from prisma_graph.tests.helpers import make_deps

TOOLS_PY = '''
class Json(JarTool):
    REMOTE_PATH = "org/json/json/20260719/json-20260719.jar"
class TestNG(JarTool):
    VERSION = "7.10.2"
    REMOTE_PATH = "org/testng/testng/{version}/testng-{version}.jar"
'''


def web(http):
    return make_deps(http=http).web


def test_ruby_tags():
    assert targets.ruby_tag("3.4.14") == "v3_4_14" and targets.ruby_tag("4.0.9") == "v4.0.9"
    assert targets.ruby_tag("3.5.0-preview1") == "v3_5_0_preview1"


def test_a_ruby_bump_with_no_advisory_fix_to_check_is_refused():
    with pytest.raises(targets.TargetMissing, match="no advisory fix version"):
        targets.check_ruby_version(web(ruby_world()), "3.4.14", "json", [])


def test_a_ruby_release_ruby_build_does_not_have_is_refused():
    with pytest.raises(targets.TargetMissing, match="ruby-build has no Ruby 3.4.99"):
        targets.check_ruby_version(web(ruby_world()), "3.4.99", "json", ["2.19.9"])


def test_a_ruby_that_bundles_an_unfixed_gem_is_refused_and_a_fixed_one_passes():
    with pytest.raises(targets.TargetMissing, match="bundles json 2.9.1, which is not fixed"):
        targets.check_ruby_version(web(ruby_world(bundled_json="2.9.1")), "3.4.14", "json", ["2.19.9"])
    assert targets.check_ruby_version(web(ruby_world()), "3.4.14", "json", ["2.19.9"]) == "2.19.9"


def test_a_bundled_gem_version_is_read_from_bundled_gems():
    http = ruby_world()
    http.on("GET", r"gems/bundled_gems$", FakeResponse(content=b"# comment\nnet-imap 0.5.15 https://x\n"))
    assert targets.bundled_gem_version(web(http), "3.4.14", "net-imap") == "0.5.15"


def test_an_unpublished_gem_version_is_refused():
    with pytest.raises(targets.TargetMissing, match="rubygems.org has no json 2.19.99"):
        targets.check_gem_version(web(ruby_world()), "json", "2.19.99")
    targets.check_gem_version(web(ruby_world()), "json", "2.19.9")


def test_jar_versions_are_checked_on_maven_central():
    http = FakeHttp()
    http.on("GET", r"maven2/org/testng/testng/7\.11\.0/testng-7\.11\.0\.pom$", FakeResponse(content=b"<project/>"))
    http.on("GET", r"maven2/org/testng/testng/9\.9\.9/", FakeResponse(status_code=404))
    jar = "/root/.bzt/selenium-taurus/testng-7.10.2.jar"
    assert targets.maven_coordinate(TOOLS_PY, jar) == ("org/testng", "testng")
    assert targets.maven_coordinate(TOOLS_PY, "/root/.bzt/selenium-taurus/json.jar") == ("org/json", "json")
    targets.check_jar_version(web(http), TOOLS_PY, jar, "7.11.0")
    with pytest.raises(targets.TargetMissing, match="Maven Central has no org.testng:testng:9.9.9"):
        targets.check_jar_version(web(http), TOOLS_PY, jar, "9.9.9")
    junit_first = 'REMOTE_PATH = "junit/junit/{version}/junit-{version}.jar"\n' + \
        'REMOTE_PATH = "org/junit/jupiter/junit-jupiter-api/{version}/junit-jupiter-api-{version}.jar"\n'
    assert targets.maven_coordinate(junit_first, "/x/junit-jupiter-api-5.10.3.jar") == \
        ("org/junit/jupiter", "junit-jupiter-api")
    with pytest.raises(targets.TargetMissing, match="no JarTool REMOTE_PATH"):
        targets.check_jar_version(web(http), TOOLS_PY, "/root/.bzt/selenium-taurus/other-1.0.jar", "1.1")


def test_a_lookup_that_cannot_be_made_refuses_the_target():
    with pytest.raises(targets.TargetMissing, match="cannot check"):
        targets.check_gem_version(web(FakeHttp()), "json", "2.19.9")


def test_a_gem_install_the_dockerfile_already_has_is_runtime_patched():
    f = Finding(cve_id="CVE-1", severity="high", package="json", version="2.9.1", fix_status="fixed in 2.19.9",
                path="/usr/local/rbenv/versions/3.4.13/lib/ruby/gems/3.4.0/specifications/default")
    f = f.model_copy(update={"classification": classify(f).model_copy(update={"pending": []})})
    d = Decision(group="g1", action="apply", recipe="ruby-gem-install", target_version="2.19.9", reason="r")
    facts = RepoFacts(ruby_version="3.4.13", gem_installs={"json": "2.19.9"})
    verdict, label, planned, note = plan.validate(d, [f], facts)
    assert (verdict, label, planned) == ("defer", Label.RUNTIME_PATCHED, None) and "already installed" in note
    verdict, _, planned, _ = plan.validate(d.model_copy(update={"target_version": "2.19.10"}), [f], facts)
    assert verdict == "apply" and planned is not None
    # a newer advisory: the installed 2.19.9 is no longer the fix, so it is not "already patched"
    newer = f.model_copy(update={"classification": f.classification.model_copy(update={"fixed_versions": ["2.19.10"]})})
    verdict, label, _, note = plan.validate(d, [newer], facts)
    assert (verdict, label) == ("inconclusive", Label.INCONCLUSIVE) and "does not reach" in note


def test_repo_facts_read_the_gem_installs(tmp_path):
    deps = make_deps()
    assert "json" in plan.repo_facts(deps).gem_installs
    (tmp_path / "Dockerfile").write_text('# gem install json -v 2.0.0 (old note)\nRUN gem install json -v "2.19.9"\n')
    deps.repo_root = tmp_path
    assert plan.repo_facts(deps).gem_installs == {"json": "2.19.9"}
