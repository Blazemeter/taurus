"""The rebuild decision: a model decides rebuild-clearable / needs-fix / inconclusive per package,
reading lessons_learned.md; the code keeps its own verdict when the answer is unusable."""
from datetime import datetime, timezone

import pytest

from prisma_graph.nodes import judge, plan, recheck, verify
from prisma_graph.state import (Bucket, Classification, Evidence, Finding, FixType, Label, MasterBuild, Pending,
                                RunState)
from prisma_graph.tests.fakes import FakeLLM
from prisma_graph.tests.helpers import make_deps

BUILD = MasterBuild(number=1, started_at=datetime(2026, 12, 1, tzinfo=timezone.utc),
                    finished_at=datetime(2026, 12, 1, 1, tzinfo=timezone.utc))
LESSONS = ("# Lessons\n\n## Rebuild decisions\n\n### `tar` is not cleared by a rebuild\n"
           "The base image pins it.\n\n---\n")


def row(cve="CVE-1", pkg="tar", label=Label.REBUILD_CLEARABLE, verdict="rebuild-clearable", kind=Pending.R_GATE,
        fix_type=FixType.OS_PACKAGE, path=""):
    return Finding(cve_id=cve, severity="high", package=pkg, version="1.0", path=path,
                   classification=Classification(bucket=Bucket.FIXABLE, category="4", label=label, fix_type=fix_type,
                                                 fixed_versions=["1.1"], note="first note",
                                                 evidence=[Evidence(kind=kind, verdict=verdict, detail="d")]))


def answer(*judgments):
    return {"judgments": [dict(group=g, verdict=v, reason=r, **({"lesson": l} if l else {}))
                          for g, v, r, l in judgments]}


@pytest.fixture(autouse=True)
def lessons(tmp_path, monkeypatch):
    path = tmp_path / "lessons_learned.md"
    path.write_text(LESSONS)
    monkeypatch.setattr(judge, "LESSONS", path)


def run(rows, ans, monkeypatch):
    llm = FakeLLM({"judge_rebuild": ans})
    return judge.judge_rebuild(RunState(findings=rows, master_build=BUILD), make_deps(llm=llm)), llm


def test_a_lesson_turns_a_rebuild_verdict_into_a_fix(monkeypatch):
    out, llm = run([row(), row("CVE-2")], answer(("g1", "needs-fix", "the lesson says the base pins it",
                                                  "`tar` is not cleared by a rebuild")), monkeypatch)
    for f in out["findings"]:
        c = f.classification
        assert c.label is None and c.note.startswith("judged needs-fix (the code said rebuild-clearable)")
        assert c.evidence[-1].kind is Pending.JUDGMENT and c.evidence[-1].verdict == "needs-fix"
        assert c.evidence[-1].sources == ["lessons_learned.md: `tar` is not cleared by a rebuild"]
        assert plan._needs_plan(f)                                    # the plan step picks it up
    system, human = llm.calls[0][1]
    assert "### `tar` is not cleared by a rebuild" in system[1]       # the lessons are in the prompt
    assert '"code_verdict": "rebuild-clearable"' in human[1] and '"started": "2026-12-01T00:00:00+00:00"' in human[1]
    assert out["caveats"] == [] and "changed 1" in out["log"][0]


def test_agreeing_changes_nothing(monkeypatch):
    rows = [row()]
    out, _ = run(rows, answer(("g1", "rebuild-clearable", "published after the push", None)), monkeypatch)
    assert out["findings"][0] is rows[0] and "agreed with the code 1" in out["log"][0]


def test_an_inconclusive_row_can_be_promoted_on_the_evidence(monkeypatch):
    rows = [row(label=Label.INCONCLUSIVE, verdict="inconclusive")]
    out, _ = run(rows, answer(("g1", "Rebuild Clearable", "the fix is in noble-security since after the push", None)),
                 monkeypatch)
    c = out["findings"][0].classification
    assert c.label is Label.REBUILD_CLEARABLE and c.evidence[-1].sources == []


def test_unusable_answers_leave_the_code_verdict(monkeypatch):
    rows = [row("CVE-1", "a"), row("CVE-2", "b"), row("CVE-3", "c"), row("CVE-4", "d"), row("CVE-5", "e")]
    out, _ = run(rows, answer(("g1", "maybe", "r", None),                                   # unknown verdict
                              ("g2", "needs-fix", "r", "### invented lesson"),              # lesson not in the file
                              ("g3", "upstream-not-bundled", "r", None),                    # not an npm-internal row
                              ("g4", "needs-fix", " ", None)),                              # no reason; g5: no answer
                 monkeypatch)
    assert [f.classification for f in out["findings"]] == [r.classification for r in rows]
    log = " | ".join(out["log"])
    assert "unusable answers 5" in log and "unknown verdict 'maybe'" in log and "invented lesson" in log
    assert "only for npm's own bundled deps" in log and "no reason" in log and "no answer" in log


def test_upstream_not_bundled_is_allowed_for_npm_internal(monkeypatch):
    rows = [row(kind=Pending.NPM_LOCKFILE, fix_type=FixType.NPM_INTERNAL, path="/usr/lib/node_modules/npm/x")]
    out, _ = run(rows, answer(("g1", "upstream-not-bundled", "npm 11.6 still bundles 1.0", None)), monkeypatch)
    assert out["findings"][0].classification.label is Label.UPSTREAM_NOT_BUNDLED


def test_a_model_failure_is_a_caveat_and_the_code_verdict_stands(monkeypatch):
    rows = [row()]
    out, _ = run(rows, RuntimeError("overloaded"), monkeypatch)
    assert out["findings"][0] is rows[0]
    assert out["caveats"] and out["caveats"][0].startswith("the rebuild judgment failed")


def test_rows_without_a_rebuild_verdict_never_reach_the_model(monkeypatch):
    plan_row = row(label=None, kind=Pending.OSV, verdict="fix-found")           # no category-4 evidence
    fixed = row(pkg="b").model_copy(deep=True)
    fixed.classification.fixed = True
    deferred = row(pkg="c", label=Label.MAJOR_JUMP)
    out, llm = run([plan_row, fixed, deferred], {}, monkeypatch)
    assert llm.calls == [] and out["log"] == ["judge_rebuild: no row has a rebuild verdict to decide"]


def test_only_limits_the_rows_judged(monkeypatch):
    rows = [row("CVE-1", "a"), row("CVE-2", "b")]
    llm = FakeLLM({"judge_rebuild": answer(("g1", "needs-fix", "r", None))})
    out, _, _ = judge.judge(rows, make_deps(llm=llm), BUILD, only={1})
    assert out[0] is rows[0] and out[1].classification.label is None
    assert '"package": "b"' in llm.calls[0][1][1][1] and '"package": "a"' not in llm.calls[0][1][1][1]


def test_a_judged_inconclusive_row_is_still_settled_by_the_branch_scan():
    f = row()
    c = f.classification.model_copy(update={"label": Label.INCONCLUSIVE, "evidence": f.classification.evidence + [
        Evidence(kind=Pending.JUDGMENT, verdict="inconclusive", detail="the dates conflict")]})
    assert verify._rebuild_candidate(c)


def test_the_pre_pr_recheck_asks_the_model_about_the_rows_it_promotes(monkeypatch):
    from prisma_graph.classify import classify
    f = Finding(cve_id="CVE-9", severity="high", package="libx", version="1.0-1", fix_status="needed",
                path="/var/lib/dpkg/status")
    f = f.model_copy(update={"classification": classify(f).model_copy(update={"pending": []})})

    def promote(state, deps, **_):
        out = []
        for r in state.findings:
            c = r.classification
            if c.pending:
                c = c.model_copy(update={"bucket": Bucket.FIXABLE, "label": Label.REBUILD_CLEARABLE, "pending": [],
                                         "evidence": c.evidence + [Evidence(kind=Pending.R_GATE,
                                                                            verdict="rebuild-clearable", detail="d")]})
            out.append(r.model_copy(update={"classification": c}))
        return {"findings": out}
    monkeypatch.setattr(recheck, "STEPS", (promote,))
    llm = FakeLLM({"judge_rebuild": answer(("g1", "needs-fix", "a rebuild did not clear it before", None))})
    out = recheck.pre_pr_recheck(RunState(findings=[f], master_build=BUILD), make_deps(llm=llm))
    c = out["findings"][0].classification
    assert c.label is Label.PRE_PR_RECHECK and c.evidence[-1].kind is Pending.JUDGMENT     # not R: not in this PR
    assert any("rebuild-clearable -> needs-fix" in line for line in out["log"])


def test_a_failed_lookup_is_never_promoted_to_rebuild_clearable(monkeypatch):
    rows = [row(label=Label.INCONCLUSIVE, verdict="inconclusive")]
    rows[0].classification.evidence[-1].detail = "gate failed: TimeoutError: Launchpad"
    out, _ = run(rows, answer(("g1", "rebuild-clearable", "probably published late", None)), monkeypatch)
    assert out["findings"][0].classification.label is Label.INCONCLUSIVE
    assert "failed lookup, which is never proof" in " ".join(out["log"])


def test_overruling_a_needs_fix_verdict_with_rebuild_clearable_needs_a_lesson(monkeypatch):
    rows = [row(label=None, verdict="needs-fix")]
    out, _ = run(rows, answer(("g1", "rebuild-clearable", "I think so", None)), monkeypatch)
    assert out["findings"][0].classification.label is None and "without a lesson" in " ".join(out["log"])
    out, _ = run(rows, answer(("g1", "rebuild-clearable", "the lesson", "`tar` is not cleared by a rebuild")),
                 monkeypatch)
    assert out["findings"][0].classification.label is Label.REBUILD_CLEARABLE


def test_nodejs_rebuild_verdicts_reach_the_model(monkeypatch):
    rows = [row(pkg="nodejs", kind=Pending.NODEJS_UPSTREAM)]
    out, llm = run(rows, answer(("g1", "inconclusive", "NodeSource lags the upstream release", None)), monkeypatch)
    assert llm.calls and out["findings"][0].classification.label is Label.INCONCLUSIVE


def test_a_group_answered_twice_keeps_the_code_verdict(monkeypatch):
    rows = [row()]
    out, _ = run(rows, answer(("g1", "needs-fix", "a", None), ("g1", "inconclusive", "b", None)), monkeypatch)
    assert out["findings"][0] is rows[0] and "answered twice" in " ".join(out["log"])


def test_a_missing_lessons_file_is_a_caveat(monkeypatch, tmp_path):
    monkeypatch.setattr(judge, "LESSONS", tmp_path / "missing.md")
    rows = [row()]
    out, _ = run(rows, answer(("g1", "needs-fix", "r", None)), monkeypatch)
    assert out["findings"][0] is rows[0] and out["caveats"][0].startswith("the rebuild judgment failed")


def test_every_cve_whose_facts_differ_is_shown(monkeypatch):
    other = row("CVE-2")
    other.classification.fixed_versions = ["1.2"]
    out, llm = run([row(), row("CVE-3"), other], answer(("g1", "rebuild-clearable", "r", None)), monkeypatch)
    sent = llm.calls[0][1][1][1]
    assert '"other_cves"' in sent and '"cve": "CVE-2"' in sent and '"cve": "CVE-3"' not in sent
