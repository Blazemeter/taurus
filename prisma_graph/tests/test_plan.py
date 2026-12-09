"""Phase 4a: the plan step - the model's decisions and the code checks on them."""
from prisma_graph.classify import classify
from prisma_graph.nodes.plan import LESSONS, plan_fixes
from prisma_graph.state import Bucket, Finding, Label, Recipe, RunState
from prisma_graph.tests.fakes import FakeLLM
from prisma_graph.tests.helpers import make_deps

URWID = "/usr/local/lib/python3.12/dist-packages/urwid-3.0.5.dist-info"
URLLIB3 = "/usr/local/lib/python3.12/dist-packages/urllib3-2.6.3.dist-info"


def row(path, pkg, ver, fix, cve="CVE-2026-1"):
    f = Finding(cve_id=cve, severity="high", cvss=7.5, package=pkg, version=ver, fix_status=fix, path=path)
    return f.model_copy(update={"classification": classify(f)})


def run(llm, *rows):
    deps = make_deps(llm=llm)
    return plan_fixes(RunState(findings=list(rows)), deps), llm


def test_defer_with_a_lesson_label():
    llm = FakeLLM({"plan_fixes": {"decisions": [{"group": "g1", "action": "defer", "label": "major-jump",
                                                 "reason": "urwid 4 deleted modules console.py imports",
                                                 "lesson": "urwid is capped at <4.0.0 on purpose"}]}})
    out, _ = run(llm, row(URWID, "urwid", "3.0.5", "fixed in 4.0.7"))
    f = out["findings"][0]
    assert f.classification.label is Label.MAJOR_JUMP and out["fix_plan"] == []
    assert "urwid 4 deleted" in f.classification.note


def test_apply_is_recorded_as_a_planned_fix():
    llm = FakeLLM({"plan_fixes": {"decisions": [{"group": "g1", "action": "apply", "recipe": "requirements-pin",
                                                 "target_version": "2.7.0", "reason": "patch bump of an == pin"}]}})
    out, _ = run(llm, row(URLLIB3, "urllib3", "2.6.3", "fixed in 2.7.0", "CVE-A"),
                 row(URLLIB3, "urllib3", "2.6.3", "fixed in 2.7.0", "CVE-B"))
    [p] = out["fix_plan"]
    assert (p.recipe, p.target_version, p.cves) == (Recipe.REQUIREMENTS_PIN, "2.7.0", ["CVE-A", "CVE-B"])
    assert all(f.classification.label is None and "planned: requirements-pin -> 2.7.0" in f.classification.note
               for f in out["findings"])


def test_a_recipe_that_does_not_fit_the_fix_type_is_rejected():
    llm = FakeLLM({"plan_fixes": {"decisions": [{"group": "g1", "action": "apply", "recipe": "npm-override",
                                                 "target_version": "2.7.0", "reason": "x"}]}})
    out, _ = run(llm, row(URLLIB3, "urllib3", "2.6.3", "fixed in 2.7.0"))
    f = out["findings"][0]
    assert f.classification.label is Label.INCONCLUSIVE and out["fix_plan"] == []
    assert "does not fit python-requirements" in f.classification.note


def test_a_target_below_the_advisory_fix_is_rejected():
    llm = FakeLLM({"plan_fixes": {"decisions": [{"group": "g1", "action": "apply", "recipe": "requirements-pin",
                                                 "target_version": "2.6.4", "reason": "x"}]}})
    out, _ = run(llm, row(URLLIB3, "urllib3", "2.6.3", "fixed in 2.7.0"))
    assert "does not reach the advisory's fix" in out["findings"][0].classification.note


def test_an_unknown_label_or_a_missing_answer_is_inconclusive():
    llm = FakeLLM({"plan_fixes": {"decisions": [{"group": "g1", "action": "defer", "label": "too-hard", "reason": "x"}]}})
    out, _ = run(llm, row(URWID, "urwid", "3.0.5", "fixed in 4.0.7"),
                 row(URLLIB3, "urllib3", "2.6.3", "fixed in 2.7.0"))
    assert [f.classification.label for f in out["findings"]] == [Label.INCONCLUSIVE, Label.INCONCLUSIVE]
    assert "invalid label" in out["findings"][0].classification.note
    assert "no decision" in out["findings"][1].classification.note


def test_a_model_failure_is_a_caveat_not_a_crash():
    out, _ = run(FakeLLM({"plan_fixes": RuntimeError("overloaded")}), row(URWID, "urwid", "3.0.5", "fixed in 4.0.7"))
    assert out["findings"][0].classification.label is Label.INCONCLUSIVE
    assert out["caveats"] and "overloaded" in out["caveats"][0]


def test_the_prompt_carries_the_lessons_the_evidence_and_the_repo_context():
    llm = FakeLLM({"plan_fixes": {"decisions": []}})
    run(llm, row(URWID, "urwid", "3.0.5", "fixed in 4.0.7"))
    (node, messages), = llm.calls
    system, human = messages[0][1], messages[1][1]
    assert node == "plan_fixes" and LESSONS.read_text()[:200] in system
    assert '"allowed_recipes": [\n   "requirements-pin"\n  ]' in human
    assert "requirements.txt: urwid>=3.0.2,<4.0.0; setuptools==80.10.2" in human


def test_rows_that_need_no_decision_never_reach_the_model():
    llm = FakeLLM()      # unscripted: any call would raise
    labelled = row("/usr/lib/node_modules/npm/node_modules/tar", "tar", "7.5.22", "fixed in 8.0.0")
    labelled = labelled.model_copy(update={"classification": labelled.classification.model_copy(
        update={"label": Label.UPSTREAM_NOT_BUNDLED, "pending": []})})
    jmeter = row("/root/.bzt/jmeter-taurus/5.5/lib/a.jar", "a", "1", "fixed in 2")
    out, _ = run(llm, labelled, jmeter)
    assert llm.calls == [] and "no fixable package needs a decision" in out["log"][0]


def test_lessons_file_says_it_is_binding_and_holds_only_fix_reasoning():
    text = LESSONS.read_text()
    assert "These lessons are binding" in text
    for process_topic in ("Measured job durations", "release tag", "Image ID"):
        assert process_topic not in text


# ---------------------------------------------------------------- code checks on targets (review finding 4)

def decide(**kw):
    from prisma_graph.nodes.plan import Decision
    return Decision(group="g1", reason="r", **kw)


def test_a_target_crossing_a_major_is_rejected():
    from prisma_graph.nodes.plan import validate
    rows = [row(URLLIB3, "urllib3", "2.6.3", "fixed in 2.7.0")]
    verdict, label, planned, note = validate(decide(action="apply", recipe="requirements-pin", target_version="3.0.0"), rows)
    assert planned is None and "crosses a major" in note


def test_ruby_target_must_stay_on_the_current_minor_line():
    from prisma_graph.nodes.plan import RepoFacts, validate
    rows = [row("/usr/local/rbenv/versions/3.4.13/lib/ruby/gems/3.4.0/specifications/default", "json", "2.9.1",
                "fixed in 2.19.9")]
    facts = RepoFacts(ruby_version="3.4.13")
    for bad in ("4.0.1", "3.5.0", "3.4.12"):
        assert validate(decide(action="apply", recipe="ruby-version-bump", target_version=bad), rows, facts)[2] is None
    assert validate(decide(action="apply", recipe="ruby-version-bump", target_version="3.4.14"), rows, facts)[2]


def test_setuptools_target_must_stay_below_82():
    from prisma_graph.nodes.plan import validate
    rows = [row("/usr/local/lib/python3.12/dist-packages/setuptools/_vendor/wheel-0.45.1.dist-info", "wheel",
                "0.45.1", "fixed in 0.46.2")]
    assert "removed pkg_resources" in validate(decide(action="apply", recipe="setuptools-pin-bump",
                                                      target_version="82.0.1"), rows)[3]


def test_dotnet_target_must_be_a_newer_sdk_on_the_channel():
    from prisma_graph.nodes.plan import RepoFacts, validate
    rows = [row("/usr/share/dotnet/dotnet", "asp.net-core", "8.0.29", "fixed in 8.0.30")]
    facts = RepoFacts(dotnet_sdk="8.0.426")
    assert validate(decide(action="apply", recipe="dotnet-sdk-bump", target_version="9.0.100"), rows, facts)[2] is None
    assert validate(decide(action="apply", recipe="dotnet-sdk-bump", target_version="8.0.428"), rows, facts)[2]


def test_structured_falls_back_when_the_native_call_fails():
    from pydantic import BaseModel
    from prisma_graph.llm import structured

    class Answer(BaseModel):
        x: int

    class Reply:
        content = 'Here you go:\n```json\n{"x": 3}\n```'

    class Model:
        def with_structured_output(self, schema, **kw):
            class R:
                def invoke(self, messages):
                    raise RuntimeError("400 json_schema not supported")
            return R()

        def invoke(self, messages):
            return Reply()

    assert structured(Model(), Answer, [("human", "q")]).x == 3


def test_structured_reports_every_failure():
    import pytest
    from pydantic import BaseModel
    from prisma_graph.llm import structured

    class Answer(BaseModel):
        x: int

    class Model:
        def with_structured_output(self, schema, **kw):
            raise NotImplementedError

        def invoke(self, messages):
            class R:
                content = "no json here"
            return R()

    with pytest.raises(ValueError, match="no valid structured answer"):
        structured(Model(), Answer, [("human", "q")])
