"""SKILL.md step 15's pre-PR re-check: the lookups that could prove a not-actionable row wrong run
again before counts are published."""
from prisma_graph.classify import classify
from prisma_graph.nodes import recheck
from prisma_graph.state import Bucket, Finding, FixType, Label, Pending, RunState
from prisma_graph.tests.helpers import make_deps


# Prisma records a fix (an ESM one): the scanner can credit an upgrade, unlike a `needed` row
ESM = "fixed in 1.0-1ubuntu0.1+esm1"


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
    rows = [row("CVE-1", "libnew"), row("CVE-2", "libr", status=ESM), row("CVE-3", "libsame"),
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
    assert out == {"log": ["pre_pr_recheck: nothing to re-check"], "recheck": "done"}


def test_the_recheck_reads_the_first_pass_cache_with_a_short_age_limit(monkeypatch):
    from prisma_graph.nodes import evidence_ubuntu
    seen = []

    class Feed:
        def __init__(self, web, path, scope, **kw):
            seen.append((scope, kw.get("max_age_s")))
            self.reused = 1

        def statuses(self, cves):
            return {}, list(cves), "test"
    monkeypatch.setattr(evidence_ubuntu, "UbuntuFeed", Feed)
    f = row("CVE-1", "libx")
    f = f.model_copy(update={"classification": f.classification.model_copy(update={"pending": [Pending.UBUNTU_FEED]})})
    logs = [evidence_ubuntu.ubuntu_feed_recheck(RunState(findings=[f]), make_deps(), recheck=flag)["log"][0]
            for flag in (False, True)]
    assert seen == [("scan-unknown", None), ("scan-unknown", 1800)]
    assert "reused" not in logs[0] and "(1 reused from the cache, under 30 min old)" in logs[1]


def test_the_recheck_asks_only_old_and_unresolved_cves(tmp_path):
    """Build #18: the first pass hit its 600s budget; the re-check minutes later asked every CVE
    again and hit it again. Now it reuses the recent answers and asks only the rest."""
    import json
    import time
    from prisma_graph.clients import WebClient
    from prisma_graph.evidence.ubuntu import UbuntuFeed
    from prisma_graph.tests.fakes import FakeHttp, FakeResponse
    now = time.time()
    cache = tmp_path / "c.json"
    entry = {"packages": {"libx": {"status": "needed", "version": "", "pocket": ""}}}
    cache.write_text(json.dumps({"scope": "scan-1", "entries": {
        "CVE-RECENT": {**entry, "fetched": now - 60}, "CVE-OLD": {**entry, "fetched": now - 3600}}}))
    http = FakeHttp()
    for cve in ("CVE-OLD", "CVE-MISSING"):
        http.on("GET", f"ubuntu.com/security/cves/{cve}.json", FakeResponse(body={"packages": []}))
    feed = UbuntuFeed(WebClient(http), cache, "scan-1", workers=1, max_age_s=1800)
    resolved, unresolved, _ = feed.statuses(["CVE-RECENT", "CVE-OLD", "CVE-MISSING"])
    asked = [u for _, u, *_ in http.calls]
    assert feed.reused == 1 and unresolved == [] and set(resolved) == {"CVE-RECENT", "CVE-OLD", "CVE-MISSING"}
    assert not any("CVE-RECENT" in u for u in asked) and sum("CVE-OLD" in u for u in asked) == 1


def test_a_recheck_keeps_old_entries_it_did_not_refetch_in_the_file(tmp_path):
    """A re-check whose budget ran out must not drop the first pass's older answers from the file;
    it reports them unresolved (the first-pass verdict stands), and a later 12h reader still has them."""
    import json
    import time
    from prisma_graph.clients import WebClient
    from prisma_graph.evidence.ubuntu import UbuntuFeed
    from prisma_graph.tests.fakes import FakeHttp, FakeResponse
    now = time.time()
    cache = tmp_path / "c.json"
    entry = {"packages": {"libx": {"status": "needed", "version": "", "pocket": ""}}}
    cache.write_text(json.dumps({"scope": "scan-1", "entries": {"CVE-OLD": {**entry, "fetched": now - 3600}}}))
    http = FakeHttp().on("GET", "ubuntu.com/security/cves/CVE-NEW.json", FakeResponse(body={"packages": []}))
    clock = iter([0, 0, 10_000, 10_000])           # the budget is gone before CVE-OLD is asked
    feed = UbuntuFeed(WebClient(http), cache, "scan-1", workers=1, budget_s=600, max_age_s=1800,
                      clock=lambda: next(clock, 10_000))
    resolved, unresolved, note = feed.statuses(["CVE-NEW", "CVE-OLD"])
    assert set(resolved) == {"CVE-NEW"} and unresolved == ["CVE-OLD"] and "stopped after 600s" in note
    later, _, _ = UbuntuFeed(WebClient(FakeHttp()), cache, "scan-1").statuses(["CVE-OLD"])
    assert "CVE-OLD" in later


def test_a_failing_recheck_is_a_caveat_never_a_stop(monkeypatch):
    def boom(state, deps, **_):
        raise RuntimeError("git fetch failed")
    monkeypatch.setattr(recheck, "STEPS", (boom,))
    out = recheck.pre_pr_recheck(RunState(findings=[row("CVE-1", "libx")], stop_reason="decision gate failed: x"),
                                 make_deps())
    assert "stop_reason" not in out and "findings" not in out
    assert out["caveats"][0].startswith("pre-PR re-check failed (RuntimeError: git fetch failed)")
    assert out["recheck"] == "failed"           # the report and Slack label the counts with it


def test_a_new_r_the_branch_scan_still_shows_at_the_old_version_is_held_back(monkeypatch):
    from prisma_graph.state import BranchBuild, GateResult
    rows = [row("CVE-1", "libr", status=ESM), row("CVE-2", "libgone", status=ESM)]
    monkeypatch.setattr(recheck, "STEPS", fake_steps({"libr": Label.REBUILD_CLEARABLE,
                                                      "libgone": Label.REBUILD_CLEARABLE}))
    state = RunState(findings=rows, branch_findings=[rows[0]], branch_build=BranchBuild(number=607, result="SUCCESS"),
                     gate=GateResult(outcome="passed", aggregate="baseline 2 -> branch 1"))
    out = recheck.pre_pr_recheck(state, make_deps())
    by = {f.package: f.classification for f in out["findings"]}
    assert by["libr"].label is Label.INCONCLUSIVE and "branch build #607 still installed 1.0-1" in by["libr"].note
    assert by["libgone"].label is Label.REBUILD_CLEARABLE
    assert "1 held back" in out["log"][0]


def test_a_needed_row_the_recheck_finds_rebuild_clearable_stays_a_suppression_candidate(monkeypatch):
    """Build #19: the pre-PR re-check promoted perl (Prisma: `needed`) to rebuild-clearable and the run
    opened an R-only PR. The scanner check after the rebuild judgment keeps it out of R."""
    from prisma_graph.nodes import judge
    rows = [row("CVE-2026-148636", "perl", version="5.38.2-3.2ubuntu0.7")]
    (promote,) = fake_steps({"perl": Label.REBUILD_CLEARABLE})

    def os_promote(state, deps, **kw):          # the OS gate's verdict carries the fix type
        out = promote(state, deps, **kw)
        out["findings"] = [r.model_copy(update={"classification": r.classification.model_copy(
            update={"fix_type": FixType.OS_PACKAGE})}) for r in out["findings"]]
        return out
    monkeypatch.setattr(recheck, "STEPS", (os_promote,))
    monkeypatch.setattr(judge, "_judge", lambda findings, deps, build, only=None: (findings, [], []))
    out = recheck.pre_pr_recheck(RunState(findings=rows), make_deps())
    c = out["findings"][0].classification
    assert (c.label, c.scanner_no_fix) == (Label.NOT_LANDED, True)
    assert c.note.startswith("found fixable at the pre-PR re-check")
    assert out["log"][-1] == ("pre_pr_recheck: 1 CVEs re-checked; 0 rows now rebuild-clearable, 0 rows now fixable "
                              "but not in this PR, 1 fixed by Ubuntu but with no fix in Prisma's record, suppression "
                              "candidates (perl)")
    assert out["recheck_misclassified"] == []          # still not actionable: nothing for write_lesson


def test_a_row_the_recheck_finds_fixable_is_handed_to_the_lesson_step(monkeypatch):
    """SKILL.md step 15 sub-step 4: a misclassification found here is a durable lesson candidate;
    write_lesson tells a trap from timing. Rows that stay not actionable are not handed over."""
    rows = [row("CVE-1", "libnew"), row("CVE-5", "libnew"), row("CVE-2", "libr", status=ESM),
            row("CVE-3", "libsame")]
    monkeypatch.setattr(recheck, "STEPS", fake_steps({"libnew": None, "libr": Label.REBUILD_CLEARABLE}))
    out = recheck.pre_pr_recheck(RunState(findings=rows), make_deps())
    wrong = out["recheck_misclassified"]
    assert len(wrong) == 2 and not any("libsame" in w for w in wrong)
    assert wrong[0].startswith("libnew 1.0-1 (CVE-1, CVE-5): first pass: not actionable")
    assert "re-check: fixable" in wrong[0] and "re-check: rebuild-clearable" in wrong[1]
