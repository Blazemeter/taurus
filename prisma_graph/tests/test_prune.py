"""SKILL.md step 7 pruning, report only: find the temporary fixes, check their removal condition."""
import json

from langchain_core.messages import AIMessage

from prisma_graph.nodes import prune, report
from prisma_graph.state import Finding, PruneCheck, RunState
from prisma_graph.tests.fakes import FakeHttp, FakeLLM, FakeResponse
from prisma_graph.tests.helpers import FIXTURES, make_deps

RUBY_BUILD = "https://api.github.com/repos/rbenv/ruby-build/contents/share/ruby-build/3.4.14"
DOCKERFILE = (FIXTURES / "repo" / "Dockerfile").read_text()


def call(name, **args):
    return AIMessage(content="", tool_calls=[{"name": name, "args": args, "id": f"c-{name}-{len(str(args))}"}])


def answer(**kw):
    base = {"cves": ["CVE-2026-54696"], "verdict": "not-met", "evidence": "no Ruby bundles json 2.19.9",
            "sources": [RUBY_BUILD]}
    return AIMessage(content=json.dumps({**base, **kw}))


def deps_with(turns, http=None):
    http = http or FakeHttp().on("GET", RUBY_BUILD, FakeResponse(body={"name": "3.4.14"}))
    return make_deps(llm=FakeLLM({"prune_check": turns}), http=http)


def json_marker():
    return next(m for m in prune.find_markers(DOCKERFILE) if m.line == 292)


# ---------------------------------------------------------------------------------- finding the markers

def test_the_three_temporary_fixes_on_master_are_found_with_their_step():
    markers = prune.find_markers(DOCKERFILE)
    assert [m.line for m in markers] == [64, 292, 413]
    npm, ruby, brotli = markers
    assert npm.marker.startswith("TODO: remove upgrade of npm to npm@11 when version")
    assert npm.marker.endswith("of npm included in nodejs is >= 10.5.0 (or >= 11.1.0)")    # its next line too
    assert "npm i -g npm@11" in npm.step
    assert ruby.marker.startswith("remove when a Ruby available in ruby-build bundles json >= 2.19.9")
    assert "CVE-2026-54696" in ruby.block and "gem install json -v 2.19.9" in ruby.step
    assert ruby.step.startswith("RUN eval") and brotli.step.startswith("RUN GATLING_LIB=")
    assert brotli.marker == "remove this step once the default Gatling bundles brotli4j >= 1.24.0."


def test_a_marker_without_a_continued_step_stops_at_the_instruction():
    text = "# CVE-2099-1 workaround\n# remove when foo ships 2.0\nRUN a && \\\n    b\nRUN c\n"
    [m] = prune.find_markers(text)
    assert m.line == 2 and m.step == "RUN a && \\\n    b"


def test_a_comment_inside_a_continuation_does_not_end_the_step():
    [m] = prune.find_markers("# remove when z ships 2\nRUN x && \\\n  # inner\n  y\nRUN other\n")
    assert m.step == "RUN x && \\\n  # inner\n  y"


def test_two_markers_in_one_block_are_checked_once():
    [m] = prune.find_markers("# remove when a ships 2.\n# also remove the pin when b ships 3.\nRUN x\n")
    assert m.marker == "remove when a ships 2. / also remove the pin when b ships 3."


def test_no_marker_reports_nothing(tmp_path):
    (tmp_path / "Dockerfile").write_text("FROM ubuntu:24.04\nRUN true\n")
    deps = make_deps()
    deps.repo_root = tmp_path
    out = prune.prune_check(RunState(), deps)
    assert "prune_checks" not in out and "no temporary fix" in out["log"][0]


# ---------------------------------------------------------------------------------- checking a condition

def test_a_verdict_from_a_fetched_page_is_kept():
    deps = deps_with([call("fetch_url", url=RUBY_BUILD), answer(verdict="met", evidence="3.4.14 bundles 2.19.9")])
    scan = {"CVE-2026-54696"}
    check = prune._check(json_marker(), "ARG RUBY_VERSION=3.4.13", scan, deps)
    assert (check.verdict, check.sources, check.cves, check.in_scan) == (
        "met", [RUBY_BUILD], ["CVE-2026-54696"], ["CVE-2026-54696"])


def test_met_without_fetching_the_source_is_unknown():
    check = prune._check(json_marker(), "", set(), deps_with([answer(verdict="met")]))
    assert check.verdict == "unknown" and check.sources == [] and "not only from pages it fetched" in check.evidence


def test_a_404_is_evidence():
    missing = "https://api.github.com/repos/rbenv/ruby-build/contents/share/ruby-build/3.4.99"
    http = FakeHttp().on("GET", "ruby-build/3.4.99", FakeResponse(status_code=404))
    deps = deps_with([call("fetch_url", url=missing), answer(sources=[missing])], http=http)
    check = prune._check(json_marker(), "", set(), deps)
    assert check.verdict == "not-met" and check.sources == [missing]


def test_a_url_outside_the_allowlist_is_refused_and_not_a_source():
    evil = "https://example.com/ruby"
    deps = deps_with([call("fetch_url", url=evil), answer(verdict="met", sources=[evil])])
    check = prune._check(json_marker(), "", set(), deps)
    assert check.verdict == "unknown" and evil not in [u for _, u in deps.web.http.calls]


def test_not_met_without_fetching_the_source_is_unknown_too():
    check = prune._check(json_marker(), "", set(), deps_with([answer()]))
    assert check.verdict == "unknown" and "answered not-met, but not only from pages it fetched" in check.evidence


def test_cves_not_in_the_markers_block_are_dropped():
    check = prune._check(json_marker(), "", set(), deps_with([call("fetch_url", url=RUBY_BUILD),
                                                               answer(cves=["CVE-2026-54696", "CVE-1999-0001"])]))
    assert check.cves == ["CVE-2026-54696"] and check.in_scan == []


def test_a_failed_check_is_unknown_and_never_stops_the_run():
    check = prune._check(json_marker(), "", set(), deps_with(RuntimeError("model down")))
    assert check.verdict == "unknown" and "model down" in check.evidence


def test_read_repo_file_stays_inside_the_repository():
    tools = prune._Tools(make_deps())
    assert tools.read_repo_file("../../etc/passwd").startswith("REFUSED")
    assert tools.read_repo_file("/etc/passwd").startswith("REFUSED")
    assert "FROM ubuntu" in tools.read_repo_file("Dockerfile")


def test_the_node_checks_every_marker():
    fetch = call("fetch_url", url=RUBY_BUILD)
    turns = [fetch, answer(cves=[]), fetch, answer(), fetch,
             answer(cves=["CVE-2026-111497"], evidence="Gatling 3.9.5 still bundles 1.11.0")]
    out = prune.prune_check(RunState(findings=[Finding(cve_id="CVE-2026-54696", severity="high", package="json",
                                                      version="2.9.1", path="/p")]), deps_with(turns))
    npm, ruby, brotli = out["prune_checks"]
    assert npm.verdict == "not-met" and npm.cves == []
    assert ruby.verdict == "not-met" and ruby.in_scan == ["CVE-2026-54696"]
    assert brotli.cves == ["CVE-2026-111497"] and brotli.in_scan == []


# ---------------------------------------------------------------------------------- the report

def test_the_report_says_nothing_was_removed():
    checks = [PruneCheck(line=292, marker="remove when a Ruby bundles json >= 2.19.9", cves=["CVE-2026-54696"],
                         in_scan=["CVE-2026-54696"], verdict="met", evidence="3.4.14 bundles 2.19.9",
                         sources=[RUBY_BUILD]),
              PruneCheck(line=413, marker="remove once Gatling bundles brotli4j >= 1.24.0", verdict="unknown")]
    text = "\n".join(report.report(RunState(prune_checks=checks), make_deps())["log"])
    assert "TEMPORARY FIXES - removal check (report only, nothing was removed)" in text
    assert "Dockerfile line 292: can be removed" in text
    assert "for: CVE-2026-54696 (still in the scan: CVE-2026-54696)" in text
    assert f"evidence: 3.4.14 bundles 2.19.9 ({RUBY_BUILD})" in text
    assert "Dockerfile line 413: keep - could not check" in text


def test_a_cut_page_says_it_was_cut():
    from prisma_graph.fixes.edit_agent import MAX_TOOL_OUTPUT, AgentTools
    tools = AgentTools(FIXTURES / "repo", allowed="", fetch=lambda url: "x" * (MAX_TOOL_OUTPUT + 5))
    out = tools.fetch_url(RUBY_BUILD)
    assert out.endswith("\n[truncated: 5 more characters]") and out.count("x") == MAX_TOOL_OUTPUT


def test_npm_and_nodejs_lookups_return_only_the_fields_and_count_as_sources():
    http = FakeHttp().on("GET", "nodejs.org/dist/index.json", FakeResponse(body=[
        {"version": "v24.1.0", "npm": "11.3.0"}, {"version": "v22.21.1", "npm": "10.9.4", "date": "2026-11-01"},
        {"version": "v22.21.0", "npm": "10.9.3"}]))
    http.on("GET", "registry.npmjs.org/npm/10.9.4", FakeResponse(body={"dependencies": {"glob": "^10.4.5"}}))
    tools = prune._Tools(make_deps(http=http))
    assert json.loads(tools.nodejs_release(22))["npm"] == "10.9.4"
    assert json.loads(tools.npm_dependency("10.9.4", "glob"))["range"] == "^10.4.5"
    assert tools.fetched == {prune.NODE_INDEX, "https://registry.npmjs.org/npm/10.9.4"}
    assert tools.npm_dependency("../x", "glob").startswith("REFUSED")
    assert tools.fetch_url("https://registry.npmjs.org/npm/10.9.4").startswith("REFUSED")   # only via the lookup


def test_a_verdict_needs_every_source_fetched():
    deps = deps_with([call("fetch_url", url=RUBY_BUILD), answer(sources=[RUBY_BUILD, "https://nodejs.org/x"])])
    check = prune._check(json_marker(), "", set(), deps)
    assert check.verdict == "unknown" and check.sources == [RUBY_BUILD]


def lookups(index=None, npm=None, status=200):
    http = FakeHttp()
    http.on("GET", "nodejs.org/dist/index.json", FakeResponse(status_code=status, **index) if index
            else FakeResponse(body=[{"version": "v22.1.0", "npm": "10.9.4"}, {"version": "v2.0.0", "npm": "1.0.0"}]))
    http.on("GET", "registry.npmjs.org/npm/", FakeResponse(**npm) if npm else FakeResponse(status_code=404))
    return prune._Tools(make_deps(http=http))


def test_a_page_that_does_not_parse_is_no_source():
    tools = lookups(index={"content": b"<html>busy</html>"}, npm={"body": ["not", "a", "dict"]})
    assert tools.nodejs_release(22).startswith("ERROR") and tools.npm_dependency("10.9.4", "glob").startswith("ERROR")
    assert tools.fetched == set()
    tools = lookups(index={"body": ["v22.1.0"]})
    assert tools.nodejs_release(22).startswith("ERROR") and tools.fetched == set()


def test_the_node_lookup_matches_the_whole_major():
    tools = lookups()
    assert json.loads(tools.nodejs_release(2))["version"] == "v2.0.0"
    assert tools.nodejs_release(99) == f"no Node.js 99.x release in {prune.NODE_INDEX}"


def test_an_npm_404_or_a_missing_dependency_is_said():
    assert lookups().npm_dependency("10.9.4", "glob") == "404: no npm 10.9.4"
    tools = lookups(npm={"body": {"dependencies": {"glob": "^10.5.0"}}})
    assert tools.npm_dependency("10.9.4", "minimatch").startswith("minimatch is not a direct dependency of npm 10.9.4")
