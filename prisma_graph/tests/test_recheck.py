"""SKILL.md step 15's pre-PR re-check: the lookups that could prove a not-actionable row wrong run
again before counts are published."""
from prisma_graph.classify import classify
from prisma_graph.nodes import recheck
from prisma_graph.state import Bucket, Finding, Label, Pending, RunState
from prisma_graph.tests.helpers import make_deps


def row(cve, pkg, path="/var/lib/dpkg/status", status="needed", version="1.0-1"):
    f = Finding(cve_id=cve, severity="high", package=pkg, version=version, fix_status=status, path=path)
    c = classify(f).model_copy(update={"pending": []})          # the first evidence pass is done
    return f.model_copy(update={"classification": c})


def fake_steps(promote):
    """One evidence step: every row waiting on a lookup whose package is in `promote` becomes fixable,
    with the label given (None = needs a fix)."""
    def step(state, deps, **_):
        out = []
        for f in state.findings:
            c = f.classification
            if c.pending and f.package in promote:
                c = c.model_copy(update={"bucket": Bucket.FIXABLE, "label": promote[f.package], "pending": []})
            elif c.pending:
                c = c.model_copy(update={"pending": []})
            out.append(f.model_copy(update={"classification": c}))
        return {"findings": out, "caveats": ["feed slow"]}
    return (step,)


def test_rows_a_lookup_decided_are_asked_again_policy_rows_are_not(monkeypatch):
    rows = [row("CVE-1", "libnew"), row("CVE-2", "libr"), row("CVE-3", "libsame"),
            row("CVE-4", "tika", path="/root/.bzt/jmeter-taurus/5.5/lib/tika.jar", status="fixed in 2.0")]
    assert rows[3].classification.label is Label.JMETER_GATLING
    monkeypatch.setattr(recheck, "STEPS", fake_steps({"libnew": None, "libr": Label.REBUILD_CLEARABLE}))
    out = recheck.pre_pr_recheck(RunState(findings=rows), make_deps())
    by = {f.package: f.classification for f in out["findings"]}
    assert by["libnew"].label is Label.PRE_PR_RECHECK and by["libnew"].bucket is Bucket.FIXABLE
    assert by["libnew"].note.startswith("found fixable at the pre-PR re-check")
    assert by["libr"].label is Label.REBUILD_CLEARABLE                            # merging the PR clears it
    assert out["findings"][2] is rows[2] and out["findings"][3] is rows[3]       # first verdict stands
    assert out["caveats"] == ["pre-PR re-check: feed slow"]
    assert out["log"] == ["pre_pr_recheck: 3 CVEs re-checked; 1 rows now rebuild-clearable (libr), "
                          "1 rows now fixable but not in this PR (libnew)"]


def test_nothing_to_recheck():
    out = recheck.pre_pr_recheck(RunState(findings=[]), make_deps())
    assert out == {"log": ["pre_pr_recheck: nothing to re-check"]}


def test_the_feed_is_asked_again_not_read_from_the_first_pass_cache(monkeypatch):
    from prisma_graph.nodes import evidence_ubuntu
    scopes = []

    class Feed:
        def __init__(self, web, path, scope, **kw):
            scopes.append(scope)

        def statuses(self, cves):
            return {}, list(cves), "test"
    monkeypatch.setattr(evidence_ubuntu, "UbuntuFeed", Feed)
    f = row("CVE-1", "libx")
    f = f.model_copy(update={"classification": f.classification.model_copy(update={"pending": [Pending.UBUNTU_FEED]})})
    for flag in (False, True):
        evidence_ubuntu.ubuntu_feed_recheck(RunState(findings=[f]), make_deps(), recheck=flag)
    assert scopes == ["scan-unknown", "scan-unknown-pre-pr"]


def test_a_failing_recheck_is_a_caveat_never_a_stop(monkeypatch):
    def boom(state, deps, **_):
        raise RuntimeError("git fetch failed")
    monkeypatch.setattr(recheck, "STEPS", (boom,))
    out = recheck.pre_pr_recheck(RunState(findings=[row("CVE-1", "libx")], stop_reason="decision gate failed: x"),
                                 make_deps())
    assert "stop_reason" not in out and "findings" not in out
    assert out["caveats"][0].startswith("pre-PR re-check failed (RuntimeError: git fetch failed)")


def test_a_new_r_the_branch_scan_still_shows_at_the_old_version_is_held_back(monkeypatch):
    from prisma_graph.state import BranchBuild, GateResult
    rows = [row("CVE-1", "libr"), row("CVE-2", "libgone")]
    monkeypatch.setattr(recheck, "STEPS", fake_steps({"libr": Label.REBUILD_CLEARABLE,
                                                      "libgone": Label.REBUILD_CLEARABLE}))
    state = RunState(findings=rows, branch_findings=[rows[0]], branch_build=BranchBuild(number=607, result="SUCCESS"),
                     gate=GateResult(outcome="passed", aggregate="baseline 2 -> branch 1"))
    out = recheck.pre_pr_recheck(state, make_deps())
    by = {f.package: f.classification for f in out["findings"]}
    assert by["libr"].label is Label.INCONCLUSIVE and "branch build #607 still installed 1.0-1" in by["libr"].note
    assert by["libgone"].label is Label.REBUILD_CLEARABLE
    assert "1 held back" in out["log"][0]
