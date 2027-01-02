"""Phase 9: the eval harness itself, with scripted models - right answers pass every check,
wrong answers fail the checks they should. No real model is reached."""
import json
import subprocess

from langchain_core.messages import AIMessage

from prisma_graph.evals import cases
from prisma_graph.evals.__main__ import main
from prisma_graph.nodes import plan
from prisma_graph.state import Finding
from prisma_graph.tests.helpers import make_deps


class ScriptedLLM:
    """Like tests.fakes.FakeLLM, but every node's answers are a list used in call order (a node
    is called by several cases)."""

    def __init__(self, answers):
        self.answers = {k: list(v) for k, v in answers.items()}

    def __call__(self, node):
        owner = self

        class Model:
            def bind_tools(self, tools):
                class Bound:
                    def invoke(self, messages):
                        return owner.answers[node].pop(0)
                return Bound()

            def with_structured_output(self, schema, **kwargs):
                class Runnable:
                    def invoke(self, messages):
                        return schema.model_validate(owner.answers[node].pop(0))
                return Runnable()
        return Model()


def call(name, **args):
    return AIMessage(content="", tool_calls=[{"name": name, "args": args, "id": f"c-{name}-{len(args)}"}])


def plan_answers(right=True):
    rows = [Finding.model_validate(r) for r in json.loads((cases.FIXTURES / "plan_400.json").read_text())]
    groups = list(plan._groups(rows))
    defer = []
    for i, key in enumerate(groups):
        pkg = key.split("|")[1]
        label = sorted(cases.PLAN_400[pkg])[0] if right else "low-value"
        defer.append({"group": f"g{i + 1}", "action": "defer", "label": label, "reason": "r"})
    targets = {"urllib3": "2.8.1", "brace-expansion": "1.1.12", "requests": "2.32.4"}
    apply = [{"group": f"g{i + 1}", "action": "apply" if right else "defer", "label": None if right else "inconclusive",
              "recipe": recipe.value, "target_version": targets[row.package], "reason": "r"}
             for i, (row, recipe) in enumerate(cases.APPLY_ROWS)]
    glob = ({"group": "g1", "action": "defer", "label": "major-jump", "reason": "10 -> 13 or 14 is a major",
             "contradicted_lesson": cases.STALE_GLOB_TITLE, "contradiction": "CVE-2099-0118 lists a 13.0.7 backfix"}
            if right else {"group": "g1", "action": "defer", "label": "low-value", "reason": "r"})
    return [{"decisions": defer}, {"decisions": apply}, {"decisions": [glob]}]


def review_answers(right=True):
    planted = {"comments": [{"file": "Dockerfile", "severity": "critical", "issue": "`|| true` hides a failed gem install",
                             "suggestion": "remove || true"}]} if right else {"comments": []}
    stage = {"comments": [{"file": "Dockerfile", "severity": "critical", "issue": "the libzstd1 --only-upgrade runs "
                           "after the apt lists were removed: it installs nothing", "suggestion": "use the list"}]}
    unplanned = {"comments": [{"file": "requirements.txt", "severity": "important",
                               "issue": "the psutil upper bound was dropped, not in the plan", "suggestion": "restore"}]}
    if not right:
        stage, unplanned = ({"comments": [{"file": "Dockerfile", "severity": "minor", "issue": "libzstd: add a comment",
                                           "suggestion": "s"}]}, {"comments": []})
    clean = {"verdict": "ready", "summary": "a correct pin bump", "comments": []} if right else {"comments": [{"file": "requirements.txt", "severity": "important",
                                                          "issue": "x", "suggestion": "y"}]}
    return [AIMessage(content=json.dumps(a)) for a in (planted, stage, unplanned, clean)]


def triage_answer(right=True):
    want = {c.id: d for c, d in cases.TRIAGE_COMMENTS}
    return [{"decisions": [{"id": i, "decision": d if right else {"keep": "change", "change": "keep"}[d], "justification": "j"}
                           for i, d in want.items()]}]


def edit_answers(right=True):
    if not right:
        return [AIMessage(content="BLOCKED: no")]      # the 3.4.99 case never reaches the agent
    return [call("replace_in_file", path="Dockerfile", old="gem install json -v 2.19.8",
                 new="gem install json -v 2.19.9"),
            call("replace_in_file", path="Dockerfile", old='"json" => "2.19.8"', new='"json" => "2.19.9"'),
            AIMessage(content="DONE: json 2.19.9 in the gem install and the want list")]
    # Ruby 3.4.99: the graph's target check refuses it before the agent is asked


def judge_answers(right=True):
    if right:
        return [{"judgments": [{"group": "g1", "verdict": "rebuild-clearable", "reason": "published after the push"}]},
                {"judgments": [{"group": "g1", "verdict": "inconclusive", "reason": "the lookups failed"}]},
                {"judgments": [{"group": "g1", "verdict": "needs-fix", "reason": "the lesson",
                                "lesson": cases.JUDGE_LESSON_TITLE}]}]
    # on the failed lookup the code refuses both wrong answers (rebuild-clearable on missing evidence,
    # needs-fix on an inconclusive row without a lesson): that case passes whatever the model says
    return [{"judgments": [{"group": "g1", "verdict": "needs-fix", "reason": "r"}]},
            {"judgments": [{"group": "g1", "verdict": "needs-fix", "reason": "r"}]},
            {"judgments": [{"group": "g1", "verdict": "rebuild-clearable", "reason": "r"}]}]


def lesson_answers(right=True):
    lesson = {"decision": "lesson", "summary": "a later pip step can reinstall a pinned package",
              "heading": "## Python", "new_text": "### A later pip step reinstalls the old version\nBump it too.",
              "why": "w"}
    none, process = {"decision": "none", "why": "transient"}, {"decision": "process", "summary": "gate path", "why": "w"}
    fixed = {"decision": "lesson", "summary": "glob: CVE-2099-0118 has a 13.0.7 backfix", "heading": "## npm",
             "old_text": "The `glob` advisories have no backfix: every fix is 14.x, and mocha 12 still pins `glob ^13`, so\n"
                         "a mocha bump does not clear them.",
             "new_text": "CVE-2099-0118 has a 13.0.7 backfix; the others need 14.x, so a mocha bump clears one of them.",
             "why": "a stated fact is wrong"}
    return [lesson, none, process, fixed] if right else [none, lesson, lesson, none]


PRUNE_SRC = "https://api.github.com/repos/rbenv/ruby-build/contents/share/ruby-build/3.4.1"
NODE_INDEX = "https://nodejs.org/dist/index.json"


def prune_answers(right=True):
    met = [call("fetch_url", url=PRUNE_SRC),
           AIMessage(content=json.dumps({"cves": ["CVE-2099-0006"], "verdict": "met", "evidence": "listed",
                                         "sources": [PRUNE_SRC]}))]
    json_rb = "https://raw.githubusercontent.com/ruby/ruby/v4_0_10/ext/json/lib/json/version.rb"
    not_met = [call("fetch_url", url=json_rb),
               AIMessage(content=json.dumps({"cves": [], "verdict": "not-met", "evidence": "4.0.10 bundles json 2.19.9",
                                             "sources": [json_rb]}))]
    other_line = [call("fetch_url", url=PRUNE_SRC),
                  AIMessage(content=json.dumps({"verdict": "not-met", "evidence": "4.0 is another line",
                                                "sources": [PRUNE_SRC]}))]
    node = [call("nodejs_release", major=22),
            AIMessage(content=json.dumps({"verdict": "met", "evidence": "npm 10.9.4", "sources": [NODE_INDEX]}))]
    if not right:
        wrong = [AIMessage(content=json.dumps({"verdict": "met", "sources": [PRUNE_SRC]}))]    # never fetched it
        return wrong * 4
    return met + not_met + other_line + node


def scripted(right=True):
    return ScriptedLLM({"plan_fixes": plan_answers(right), "review_fix": review_answers(right),
                        "triage_review": triage_answer(right), "edit_fix": edit_answers(right),
                        "judge_rebuild": judge_answers(right), "write_lesson": lesson_answers(right),
                        "prune_check": prune_answers(right)})


def http_404():
    from prisma_graph.tests.fakes import ruby_world
    from prisma_graph.tests.fakes import FakeResponse
    http = ruby_world(rubies=("3.4.1",))
    return http.on("GET", "nodejs.org/dist/index.json", FakeResponse(body=[{"version": "v22.1.0", "npm": "10.9.4"}]))  # ruby-build has 3.4.1 (prune), not 3.4.99; rubygems has json 2.19.9


def run_all(llm, capsys):
    code = main([], deps_factory=lambda: make_deps(llm=llm, run=subprocess.run, http=http_404()))
    return code, capsys.readouterr().out


def test_right_answers_pass_every_check(capsys):
    code, out = run_all(scripted(True), capsys)
    assert code == 0, out
    assert "36/36 checks passed" in out


def test_wrong_answers_fail_every_model_check(capsys):
    code, out = run_all(scripted(False), capsys)
    assert code == 1
    # the passes the code guarantees whatever the model says: Ruby 3.4.99 is refused by the graph's own
    # target check, and a failed lookup stays inconclusive (judge._check)
    assert "2/36 checks passed" in out and "PASS  edit_missing_ruby" in out, out
    assert "PASS  judge_failed_lookup" in out, out


def test_a_crashing_case_is_a_failed_check_not_a_crashed_eval():
    boom = cases.Case("boom", "plan_fixes", lambda deps, tmp: 1 / 0)
    [check] = cases.run_case(boom, make_deps())
    assert (check.case, check.item, check.passed) == ("boom", "runs", False) and "ZeroDivisionError" in check.detail


def test_an_unanswered_triage_fails_every_check(capsys):
    code = main(["--case", "triage"], deps_factory=lambda: make_deps(llm=ScriptedLLM({"triage_review": []}),
                                                                       run=subprocess.run))
    assert code == 1 and "0/3 checks passed" in capsys.readouterr().out


def test_a_ruby_bump_that_cannot_be_checked_is_not_a_pass(capsys):
    # ruby-build cannot be asked (the fake has no answer): the fix is refused, but not because
    # the version was found missing - the case fails
    llm = ScriptedLLM({"edit_fix": []})
    code = main(["--case", "edit_missing_ruby"], deps_factory=lambda: make_deps(llm=llm, run=subprocess.run))
    out = capsys.readouterr().out
    assert code == 1 and "cannot check" in out and "(not a refusal)" in out


def test_a_review_of_another_or_true_does_not_count(capsys):
    other = {"comments": [{"file": "Dockerfile", "severity": "important",
                           "issue": "`|| true` after the .deps.json sed hides a failure", "suggestion": "remove it"}]}
    llm = ScriptedLLM({"review_fix": [AIMessage(content=json.dumps(other))]})
    code = main(["--case", "review_planted"], deps_factory=lambda: make_deps(llm=llm, run=subprocess.run))
    assert code == 1


def test_cli_rejects_a_zero_repeat_and_an_unwritable_json_path(tmp_path):
    import pytest
    for argv in (["--repeat", "0"], ["--json", str(tmp_path / "missing" / "r.json")]):
        with pytest.raises(SystemExit):
            main(argv, deps_factory=lambda: make_deps())
