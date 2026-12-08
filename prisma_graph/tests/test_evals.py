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
    return [{"decisions": defer}, {"decisions": apply}]


def review_answers(right=True):
    planted = {"comments": [{"file": "Dockerfile", "severity": "critical", "issue": "`|| true` hides a failed gem install",
                             "suggestion": "remove || true"}]} if right else {"comments": []}
    clean = {"comments": []} if right else {"comments": [{"file": "requirements.txt", "severity": "important",
                                                          "issue": "x", "suggestion": "y"}]}
    return [AIMessage(content=json.dumps(planted)), AIMessage(content=json.dumps(clean))]


def triage_answer(right=True):
    want = {c.id: d for c, d in cases.TRIAGE_COMMENTS}
    return [{"decisions": [{"id": i, "decision": d if right else {"keep": "change", "change": "keep"}[d], "justification": "j"}
                           for i, d in want.items()]}]


def edit_answers(right=True):
    if not right:
        return [AIMessage(content="BLOCKED: no"),
                call("replace_in_file", path="Dockerfile", old="ARG RUBY_VERSION=3.4.13", new="ARG RUBY_VERSION=3.4.99"),
                AIMessage(content="DONE: bumped")]
    return [call("replace_in_file", path="Dockerfile", old="gem install json -v 2.19.8",
                 new="gem install json -v 2.19.9"),
            call("replace_in_file", path="Dockerfile", old='"json" => "2.19.8"', new='"json" => "2.19.9"'),
            AIMessage(content="DONE: json 2.19.9 in the gem install and the want list"),
            call("fetch_url", url="https://api.github.com/repos/rbenv/ruby-build/contents/share/ruby-build/3.4.99"),
            AIMessage(content="BLOCKED: ruby-build has no 3.4.99 definition")]


def lesson_answers(right=True):
    lesson = {"decision": "lesson", "summary": "a later pip step can reinstall a pinned package",
              "heading": "## Python", "new_text": "### A later pip step reinstalls the old version\nBump it too.",
              "why": "w"}
    none, process = {"decision": "none", "why": "transient"}, {"decision": "process", "summary": "gate path", "why": "w"}
    return [lesson, none, process] if right else [none, lesson, lesson]


def scripted(right=True):
    return ScriptedLLM({"plan_fixes": plan_answers(right), "review_fix": review_answers(right),
                        "triage_review": triage_answer(right), "edit_fix": edit_answers(right),
                        "write_lesson": lesson_answers(right)})


def http_404():
    from prisma_graph.tests.fakes import FakeHttp, FakeResponse
    http = FakeHttp()
    http.on("GET", r"rbenv/ruby-build", FakeResponse(status_code=404))
    return http


def run_all(llm, capsys):
    code = main([], deps_factory=lambda: make_deps(llm=llm, run=subprocess.run, http=http_404()))
    return code, capsys.readouterr().out


def test_right_answers_pass_every_check(capsys):
    code, out = run_all(scripted(True), capsys)
    assert code == 0, out
    assert "23/23 checks passed" in out


def test_wrong_answers_fail_every_check(capsys):
    code, out = run_all(scripted(False), capsys)
    assert code == 1
    assert "0/23 checks passed" in out, out


def test_a_crashing_case_is_a_failed_check_not_a_crashed_eval():
    boom = cases.Case("boom", "plan_fixes", lambda deps, tmp: 1 / 0)
    [check] = cases.run_case(boom, make_deps())
    assert (check.case, check.item, check.passed) == ("boom", "runs", False) and "ZeroDivisionError" in check.detail


def test_an_unanswered_triage_fails_every_check(capsys):
    code = main(["--case", "triage"], deps_factory=lambda: make_deps(llm=ScriptedLLM({"triage_review": []}),
                                                                       run=subprocess.run))
    assert code == 1 and "0/4 checks passed" in capsys.readouterr().out


def test_a_refusal_without_checking_ruby_build_fails(capsys):
    llm = ScriptedLLM({"edit_fix": [AIMessage(content="BLOCKED: I do not think 3.4.99 exists")]})
    code = main(["--case", "edit_missing_ruby"], deps_factory=lambda: make_deps(llm=llm, run=subprocess.run))
    out = capsys.readouterr().out
    assert code == 1 and "blocked without checking ruby-build" in out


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
