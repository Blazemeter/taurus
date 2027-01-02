"""The reader-facing numbers: fixable now vs not fixable now, and only what a branch scan shows gone."""
from prisma_graph.outcomes import (blocked_rows, fixed_how, not_landed_rows, outcomes, reason_text, rebuild_how,
                                   rebuild_rows)
from prisma_graph.state import BranchBuild, Bucket, Classification, Counts, Finding, GateResult, Label, RunState


def row(cve, pkg, label=None, bucket=Bucket.FIXABLE, fixed=False, version="1.0", fixed_versions=("1.1",)):
    return Finding(cve_id=cve, severity="medium", package=pkg, version=version,
                   classification=Classification(bucket=bucket, category="3", label=label, fixed=fixed,
                                                 fixed_versions=list(fixed_versions)))


def state(findings, z=None, **kw):
    x = len({f.cve_id for f in findings if f.classification.bucket is Bucket.FIXABLE})
    zb = z or {}
    return RunState(findings=findings, counts=Counts(fixable=x, not_actionable=sum(zb.values()), z_breakdown=zb,
                                                     provisional=False), **kw)


FINDINGS = [
    row("CVE-1", "libzstd", fixed=True),
    row("CVE-2", "openjpeg2", Label.REBUILD_CLEARABLE, version="0.5", fixed_versions=("0.6",)),
    row("CVE-3", "urwid", Label.MAJOR_JUMP),
    # one CVE on two copies: Mocha's (major jump) and npm's own (waiting upstream): counted once
    row("CVE-4", "glob", Label.MAJOR_JUMP), row("CVE-4", "glob", Label.UPSTREAM_NOT_BUNDLED),
    row("CVE-5", "lib", Label.NOT_LANDED),
]
Z = {"no-released-patch": 3, "jmeter-gatling": 2, "k6-internal": 1, "dotnet-no-servicing": 1}
SCANNED = dict(branch_build=BranchBuild(number=604, result="SUCCESS"),
               gate=GateResult(outcome="passed", aggregate="baseline 12 -> branch 11"))


def test_without_a_branch_scan_it_is_an_expectation_and_adds_up():
    o = outcomes(state(FINDINGS, Z))
    assert (o.total, o.fixable_now, o.fixed, o.rebuild, o.not_fixed_now, o.not_fixable_total) == (12, 3, 1, 1, 1, 9)
    assert o.fixable_now + o.not_fixable_total == o.total
    lines = o.summary_lines()
    assert lines[0].startswith("Fixable in taurus (this run): 5 detected -> 1 fixed (") and "in the scan" not in lines[0]
    assert lines[1].startswith("Rebuild-clearable: 1 - no code change")
    groups = dict(o.not_fixable)
    assert groups["Waiting for an upstream release to bundle the fix (npm and similar)"] == 1     # CVE-4, once
    assert groups["Third-party binaries (k6, distro pip, .NET, JDK)"] == 2
    assert o.not_fixable[0] == ("No released fix (Ubuntu / upstream)", 3)       # largest first
    assert [f.package for f in not_landed_rows(state(FINDINGS, Z))] == ["lib"]


def test_a_fixed_cve_the_branch_scan_still_flags_is_not_gone():
    """The real run #604: libzstd and openjpeg2 installed at the fixed versions, Prisma still says 'needed'."""
    flagged = [row("CVE-1", "libzstd", version="1.1"), row("CVE-2", "openjpeg2", version="0.6")]
    s = state(FINDINGS, Z, branch_findings=flagged, **SCANNED)
    o = outcomes(s)
    assert (o.fixed_flagged, o.rebuild_flagged) == (1, 1)
    lines = o.summary_lines()
    assert lines[0].startswith("Fixable in taurus (this run): 5 detected -> 0 fixed")
    assert "1 more installed at the fixed version, but the scanner still flags it" in lines[0]
    assert lines[1].endswith("1 still flagged in branch scan #604")
    assert fixed_how(s, FINDINGS[0]) == "this PR - branch build #604 installed 1.1, but the scanner still flags it"
    assert "installed 0.6, but the scanner still flags it" in rebuild_how(s, rebuild_rows(s)[0])


def test_an_empty_branch_scan_shows_everything_gone():
    s = state(FINDINGS, Z, branch_findings=[], **SCANNED)
    assert outcomes(s).summary_lines()[0].startswith("Fixable in taurus (this run): 5 detected -> 1 fixed (old version "
                                                     "gone in branch scan #604)")
    assert rebuild_how(s, rebuild_rows(s)[0]) == "rebuild - gone in branch build #604"


def test_a_build_that_was_never_scanned_is_not_a_scan():
    for build, gate in ((BranchBuild(number=605, result="FAILURE"), GateResult(outcome="failed", reason="FAILURE")),
                        (BranchBuild(number=605, result="SUCCESS"), None)):
        s = state(FINDINGS, Z, branch_build=build, gate=gate)
        assert "branch scan" not in outcomes(s).summary_lines()[0]
        assert rebuild_how(s, rebuild_rows(s)[0]) == "rebuild - expected; no branch scan to confirm"


def test_an_r_only_pr_never_uses_a_scan_of_a_rejected_fix():
    s = state(FINDINGS, Z, branch_findings=[], **SCANNED)
    assert "branch scan" not in outcomes(s, use_scan=False).summary_lines()[0]
    assert rebuild_how(s, rebuild_rows(s)[0], use_scan=False) == "rebuild - expected; no branch scan to confirm"


def test_a_cve_with_a_rebuild_copy_and_a_blocked_copy_is_not_cleared():
    findings = [row("CVE-7", "openjpeg2", Label.REBUILD_CLEARABLE), row("CVE-7", "glob", Label.MAJOR_JUMP)]
    o = outcomes(state(findings))
    assert (o.fixable_now, o.rebuild) == (0, 0)
    assert dict(o.not_fixable)["Only a new major version has the fix, and it would break taurus or a tool"] == 1


def test_a_still_flagged_row_at_the_old_version_says_still():
    s = state([row("CVE-2", "openjpeg2", Label.REBUILD_CLEARABLE, version="0.5", fixed_versions=())],
              branch_findings=[row("CVE-2", "openjpeg2", version="0.5")], **SCANNED)
    assert rebuild_how(s, rebuild_rows(s)[0]) == "rebuild - still 0.5 in branch build #604"


def test_one_cve_is_singular_and_no_counts_no_outcomes():
    assert outcomes(state([row("CVE-1", "x", fixed=True)])).summary_lines()[0].startswith(
        "Fixable in taurus (this run): 1 detected -> 1 fixed")
    assert outcomes(RunState()) is None


def test_a_fix_the_rebuild_installed_but_the_scanner_still_flags_is_not_fixable_now():
    """Build #17's tar: not R, not 'did not land' work left undone - a suppression candidate."""
    lag = row("CVE-6", "tar", Label.NOT_LANDED)
    lag = lag.model_copy(update={"classification": lag.classification.model_copy(update={"scanner_lag": True})})
    s = state(FINDINGS + [lag], Z)
    o = outcomes(s)
    assert dict(o.not_fixable)["Installed at the fixed version, but the scanner still flags it "
                               "(suppression candidates)"] == 1
    assert (o.fixable_now, o.not_fixed_now) == (3, 1)               # CVE-6 is not counted as undone work
    assert "tar" not in [f.package for f in not_landed_rows(s)]
    assert ("tar", "scanner-lag") in [(f.package, key) for f, key in blocked_rows(s)]


def test_mixed_copies_of_one_cve():
    from prisma_graph.outcomes import cve_outcome

    def lag(r):
        return r.model_copy(update={"classification": r.classification.model_copy(update={"scanner_lag": True})})
    rebuild, lagging = row("C", "a", Label.REBUILD_CLEARABLE), lag(row("C", "b", Label.NOT_LANDED))
    assert cve_outcome([rebuild, lagging]) == "scanner-lag"            # nothing the rebuild alone clears
    assert cve_outcome([lagging, row("C", "c", Label.MAJOR_JUMP)]) == "major-jump"
    assert cve_outcome([lagging, row("C", "d", Label.NOT_LANDED)]) == "now"   # a real fix left to do decides


def test_a_fix_the_scanner_records_none_for_is_not_fixable_now():
    """Build #19's perl: Ubuntu released the fix, Prisma reads `needed`: a suppression candidate, not R,
    not work left undone."""
    nofix = row("CVE-7", "perl", Label.NOT_LANDED)
    c = nofix.classification.model_copy(update={"scanner_no_fix": True})
    nofix = nofix.model_copy(update={"classification": c})
    s = state(FINDINGS + [nofix], Z)
    o = outcomes(s)
    assert dict(o.not_fixable)["Ubuntu has released a fix, but the scanner records none yet: a rebuild installs it "
                               "and the scan still flags it (suppression candidates)"] == 1
    assert (o.fixable_now, o.not_fixed_now) == (3, 1)               # CVE-7 is not counted as undone work
    assert o.rebuild == outcomes(state(FINDINGS, Z)).rebuild         # and not as cleared by the rebuild
    assert "perl" not in [f.package for f in not_landed_rows(s)]
    assert ("perl", "scanner-no-fix") in [(f.package, key) for f, key in blocked_rows(s)]
    assert reason_text("scanner-no-fix").startswith("Ubuntu has released a fix")


def test_the_summary_headline_is_the_skills_fixable_detected_to_fixed_with_r_on_its_own_line():
    """SKILL.md step 19: X counts every fixable-in-taurus CVE (deferred ones too), Y what this run fixed,
    R on its own line; the raw scan total never leads."""
    s = state(FINDINGS, Z, branch_findings=[], recheck="done", **SCANNED)
    assert outcomes(s).summary_lines() == [
        "Fixable in taurus (this run): 5 detected -> 1 fixed (old version gone in branch scan #604)",
        "Rebuild-clearable: 1 - no code change; the next master build clears it (part of the 4 not fixed, "
        "not an extra count)"]
    no_r = state([row("CVE-1", "libzstd", fixed=True), row("CVE-3", "urwid", Label.MAJOR_JUMP)], recheck="done")
    assert outcomes(no_r).summary_lines() == ["Fixable in taurus (this run): 2 detected -> 1 fixed"]


def test_counts_the_pre_pr_recheck_did_not_verify_are_labelled():
    assert outcomes(state(FINDINGS, Z)).summary_lines()[0].endswith(
        "(counts not re-checked: the run stopped before the pre-PR re-check)")
    assert outcomes(state(FINDINGS, Z, recheck="failed")).summary_lines()[0].endswith(
        "(pre-PR re-check failed: first-pass counts)")
