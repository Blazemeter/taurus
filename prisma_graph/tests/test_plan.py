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


def test_a_deferral_the_lessons_call_a_suppression_candidate_reaches_the_manual_list():
    """vulnerability_history.md: csv-parse 4.16.3 is a version-match false positive, a suppression candidate."""
    from prisma_graph.nodes.report import manual_items
    csv = row("/root/.bzt/newman/node_modules/csv-parse", "csv-parse", "4.16.3", "fixed in 7.0.2")
    csv.classification.pending = []
    faker = row("/root/.bzt/newman/node_modules/@faker-js/faker", "@faker-js/faker", "5.5.3", "fixed in 6.6.6",
                cve="CVE-2026-2")
    faker.classification.pending = []
    llm = FakeLLM({"plan_fixes": {"decisions": [
        {"group": "g1", "action": "defer", "label": "major-jump", "reason": "4 -> 7 breaks Newman's -d CSV data"},
        {"group": "g2", "action": "defer", "label": "major-jump", "reason": "exact pin by postman-collection"}]}})
    out, _ = run(llm, csv, faker)
    csv_c, faker_c = (f.classification for f in out["findings"])
    assert csv_c.label is Label.MAJOR_JUMP and "suppression candidate (lessons_learned.md: `csv-parse`" in csv_c.note
    assert csv_c.note.rsplit("plan: ", 1)[-1] == "4 -> 7 breaks Newman's -d CSV data"      # the reason stays last
    assert "suppression candidate" not in faker_c.note
    text = "\n".join(manual_items(out["findings"]))
    assert "csv-parse 4.16.3" in text and "faker" not in text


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


# ---------------------------------------------------------------- build #18: per-CVE fixes, contradicted lessons

MOCHA_GLOB = "/root/.bzt/selenium-taurus/mocha/node_modules/glob"
GLOB_LESSON = "Standing deferrals (overrides would break the tool)"


def _glob_rows():
    """The Mocha glob rows after the evidence steps: needs-fix, nothing pending."""
    rows = (row(MOCHA_GLOB, "glob", "10.5.0", "fixed in 14.0.6", "CVE-2026-144291"),
            row(MOCHA_GLOB, "glob", "10.5.0", "fixed in 14.0.2, 13.0.7", "CVE-2026-118773"))
    return tuple(r.model_copy(update={"classification": r.classification.model_copy(update={"pending": []})})
                 for r in rows)


def test_the_model_sees_every_cves_own_fixed_versions():
    llm = FakeLLM({"plan_fixes": {"decisions": []}})
    run(llm, *_glob_rows())
    human = llm.calls[0][1][1][1]
    assert '"cve": "CVE-2026-118773"' in human and '"13.0.7"' in human
    assert '"cve": "CVE-2026-144291"' in human and '"14.0.6"' in human


def test_a_target_must_reach_every_cves_fix_in_the_group():
    from prisma_graph.nodes.plan import validate
    a, b = (row(URLLIB3, "urllib3", "2.6.3", "fixed in 2.6.5", "CVE-A"),
            row(URLLIB3, "urllib3", "2.6.3", "fixed in 2.6.9", "CVE-B"))
    for order in ((a, b), (b, a)):          # the first row no longer decides
        verdict, _, planned, note = validate(decide(action="apply", recipe="requirements-pin",
                                                    target_version="2.6.5"), list(order))
        assert verdict == "inconclusive" and planned is None and "for CVE-B" in note
    verdict, _, planned, _ = validate(decide(action="apply", recipe="requirements-pin", target_version="2.6.9"), [a, b])
    assert verdict == "apply" and planned.cves == ["CVE-A", "CVE-B"]


def test_a_contradicted_lesson_reaches_write_lesson():
    llm = FakeLLM({"plan_fixes": {"decisions": [{
        "group": "g1", "action": "defer", "label": "major-jump", "reason": "10 -> 13 or 14 is a major",
        "contradicted_lesson": f"### {GLOB_LESSON}",
        "contradiction": "the entry says glob has no backfix; CVE-2026-118773 lists 13.0.7"}]}})
    out, _ = run(llm, *_glob_rows())
    [line] = out["lesson_conflicts"]
    assert line.startswith("glob 10.5.0 (CVE-2026-118773, CVE-2026-144291): lesson")
    assert GLOB_LESSON in line and "13.0.7" in line
    assert any("contradicts a lesson" in l for l in out["log"])


def test_an_unknown_contradicted_lesson_or_one_without_a_reason_is_dropped_and_logged():
    for extra, why in (({"contradicted_lesson": "No such entry", "contradiction": "x"}, "no such entry"),
                       ({"contradicted_lesson": GLOB_LESSON, "contradiction": "  "}, "no contradiction stated")):
        llm = FakeLLM({"plan_fixes": {"decisions": [{"group": "g1", "action": "defer", "label": "major-jump",
                                                     "reason": "r", **extra}]}})
        out, _ = run(llm, *_glob_rows())
        assert out["lesson_conflicts"] == [] and any(why in l for l in out["log"])


def test_a_bullet_entry_of_the_real_lessons_file_can_be_named():
    """The real file keeps glob as a bold bullet under "### Standing deferrals"; a model names the bullet."""
    from prisma_graph.nodes.plan import lesson_titles, norm_title
    titles = lesson_titles(LESSONS.read_text())
    assert norm_title("**`glob` / `minimatch` in Mocha and inside npm.**") in titles
    assert norm_title("### Standing deferrals (overrides would break the tool)") in titles
    llm = FakeLLM({"plan_fixes": {"decisions": [{"group": "g1", "action": "defer", "label": "major-jump", "reason": "r",
                                                 "contradicted_lesson": "glob / minimatch in Mocha and inside npm",
                                                 "contradiction": "CVE-2026-118773 lists 13.0.7"}]}})
    out, _ = run(llm, *_glob_rows())
    [line] = out["lesson_conflicts"]
    assert 'lesson "`glob` / `minimatch` in Mocha and inside npm"' in line


def test_a_cve_whose_evidence_differs_carries_its_own():
    a, b = _glob_rows()
    from prisma_graph.state import Evidence, Pending
    b = b.model_copy(update={"classification": b.classification.model_copy(update={"evidence": [
        Evidence(kind=Pending.R_GATE, verdict="needs-fix", detail="only this CVE's resolution")]})})
    llm = FakeLLM({"plan_fixes": {"decisions": []}})
    run(llm, a, b)
    assert "only this CVE's resolution" in llm.calls[0][1][1][1]


# ---------------------------------------------------------------- build #20: one plan entry per edit

def _ready(f):
    return f.model_copy(update={"classification": f.classification.model_copy(update={"pending": []})})


def _apply_all(n, recipe, target):
    return FakeLLM({"plan_fixes": {"decisions": [{"group": f"g{i + 1}", "action": "apply", "recipe": recipe,
                                                 "target_version": target, "reason": "r"} for i in range(n)]}})


def test_one_os_source_at_two_versions_is_one_plan_entry_covering_both():
    dpkg = "/var/lib/dpkg/status"
    a = _ready(row(dpkg, "shadow", "1:4.13+dfsg1-4ubuntu3.2", "fixed in 1:4.13+dfsg1-4ubuntu3.4", "CVE-A"))
    b = _ready(row(dpkg, "shadow", "1:4.13+dfsg1-4ubuntu3.3", "fixed in 1:4.13+dfsg1-4ubuntu3.4", "CVE-B"))
    out, _ = run(_apply_all(2, "os-only-upgrade", "1:4.13+dfsg1-4ubuntu3.4"), a, b)
    [p] = out["fix_plan"]
    assert p.cves == ["CVE-A", "CVE-B"] and len(p.keys) == 2
    assert [(x.version, x.cves) for x in p.parts()] == [("1:4.13+dfsg1-4ubuntu3.2", ["CVE-A"]),
                                                       ("1:4.13+dfsg1-4ubuntu3.3", ["CVE-B"])]
    applies = [l for l in out["log"] if l.startswith("plan_fixes: apply")]
    assert applies == ["plan_fixes: apply os-only-upgrade shadow -> 1:4.13+dfsg1-4ubuntu3.4 (CVE-A, CVE-B; "
                       "one edit for 2 copies)"]


def test_different_targets_or_tool_dirs_stay_separate_entries():
    from prisma_graph.nodes.plan import merge_same_edits
    from prisma_graph.state import FixType, PlannedFix
    newman = "/root/.bzt/newman/node_modules/semver"
    mocha = "/root/.bzt/selenium-taurus/mocha/node_modules/semver"

    def p(path, target, version="7.6.3"):
        return PlannedFix(group=f"npm|semver|{version}|{path}", fix_type=FixType.NPM_OVERRIDE_NEWMAN, package="semver",
                          version=version, path=path, cves=["CVE-1"], recipe=Recipe.NPM_OVERRIDE,
                          target_version=target, reason="r")
    dirs = make_deps().config.evidence.npm_tool_dirs
    assert len(merge_same_edits([p(newman, "7.8.6"), p(mocha, "7.8.6")], dirs)) == 2
    assert len(merge_same_edits([p(newman, "7.8.6"), p(newman, "7.8.7", "7.5.4")], dirs)) == 2
    [one] = merge_same_edits([p(newman, "7.8.6"), p(newman.replace("semver", "postman-collection/node_modules/semver"),
                                                    "7.8.6", "7.5.4")], dirs)
    assert len(one.keys) == 2 and one.cves == ["CVE-1"]


def _pinned(f, pins=None):
    c = f.classification
    pins = {"libheif1": "RUN apt-get install -y libheif1=1.17.6-1ubuntu4.6"} if pins is None else pins
    return f.model_copy(update={"classification": c.model_copy(update={
        "pending": [], "binaries": sorted(pins), "pins": pins})})


def test_an_exactly_pinned_os_row_is_fixed_by_raising_the_pin_only():
    dpkg = "/var/lib/dpkg/status"
    f = _pinned(row(dpkg, "libheif", "1.17.6-1ubuntu4.6", "fixed in 1.17.6-1ubuntu4.7"))
    out, _ = run(_apply_all(1, "os-pin-bump", "1.17.6-1ubuntu4.7"), f)
    [p] = out["fix_plan"]
    assert (p.recipe, p.target_version) == (Recipe.OS_PIN_BUMP, "1.17.6-1ubuntu4.7")
    out, _ = run(_apply_all(1, "os-only-upgrade", "1.17.6-1ubuntu4.7"), f)
    assert out["fix_plan"] == [] and "exact pin: raise the pin" in out["findings"][0].classification.note
    # the pin moves only to the version the OS gate confirmed in a noble pocket
    out, _ = run(_apply_all(1, "os-pin-bump", "1.17.6-1ubuntu4.9"), f)
    assert out["fix_plan"] == [] and "not the highest version the OS gate confirmed" in \
        out["findings"][0].classification.note


def test_a_pin_bump_needs_a_pin_the_os_gate_recorded():
    f = _ready(row("/var/lib/dpkg/status", "libheif", "1.17.6-1ubuntu4.6", "fixed in 1.17.6-1ubuntu4.7"))
    out, _ = run(_apply_all(1, "os-pin-bump", "1.17.6-1ubuntu4.7"), f)
    assert out["fix_plan"] == [] and "recorded no exact pin" in out["findings"][0].classification.note
