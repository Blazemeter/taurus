"""What a run's numbers mean for a reader: fixable now (and how many are gone) versus not fixable
now, grouped by why. Shared by the report and the PR text.

"Fixable in taurus" (SKILL.md step 5's X) only says a fix version exists and the copy is in
taurus's files; it ignores whether the fix can be applied without breaking taurus. So a reader
sees "36 fixable -> 1 fixed" and reads 35 fixes left undone. Here a fixable CVE is "fixable now"
only when no deferral blocks it; a CVE whose open copies are all deferred (a major jump, a fix no
release bundles yet, ...) is "not fixable now", with the not-actionable groups (no fix released,
Ubuntu Pro only, JMeter/Gatling, ...). Every CVE is counted once.

"Gone" is only what a branch scan shows: the decision gate checks that the OLD version left the
image, but the scanner can still flag the CVE on the NEW version (its data lags the distro's).
That is said, never counted as gone. Without a branch scan (an R-only PR) it is "expected".

The run report and Slack lead with SKILL.md step 19's own headline (`summary_lines`): "Fixable in
taurus (this run): X detected -> Y fixed", X counting every fixable-in-taurus CVE (deferred ones
included, so the denominator is honest), Y only what a passed decision gate verified gone, and
rebuild-clearable (R) on its own line. The raw scan total never leads.
"""
from __future__ import annotations

from dataclasses import dataclass, field
from typing import Dict, List, Optional, Tuple

from prisma_graph.state import Bucket, Finding, Label, RunState

# a deferral the plan step (or the evidence) made: the fix exists but cannot be applied this run
BLOCKED = {
    Label.UPSTREAM_NOT_BUNDLED: "Waiting for an upstream release to bundle the fix (npm and similar)",
    Label.MAJOR_JUMP: "Only a new major version has the fix, and it would break taurus or a tool",
    Label.SETUPTOOLS_PIN: "Blocked by the setuptools pin (setup.py still needs pkg_resources)",
    Label.RUNTIME_PATCHED: "Already fixed at runtime; the scanner reads a stale record",
    Label.LOW_VALUE: "Deferred as low value",
    Label.INCONCLUSIVE: "Inconclusive: the evidence could not decide",
}
NOT_ACTIONABLE = {
    "no-released-patch": "No released fix (Ubuntu / upstream)",
    "ubuntu-esm": "Ubuntu Pro (ESM) only",
    "jmeter-gatling": "JMeter / Gatling bundled jars (out of scope)",
}
# the branch rebuild installed the fix, yet the scanner still flags it (Classification.scanner_lag)
SCANNER_LAG = "scanner-lag"
SCANNER_LAG_TEXT = "Installed at the fixed version, but the scanner still flags it (suppression candidates)"
# Ubuntu has a fix, the scanner records none, so it flags every version (Classification.scanner_no_fix)
SCANNER_NO_FIX = "scanner-no-fix"
SCANNER_NO_FIX_TEXT = ("Ubuntu has released a fix, but the scanner records none yet: a rebuild installs it and the "
                       "scan still flags it (suppression candidates)")
# the scanner-side reasons a CVE stays open although the fix exists, in report order
SCANNER = {SCANNER_LAG: SCANNER_LAG_TEXT, SCANNER_NO_FIX: SCANNER_NO_FIX_TEXT}
THIRD_PARTY = ("k6-internal", "distro-pip", "dotnet-no-servicing", "jdk-later-major")
THIRD_PARTY_TEXT = "Third-party binaries (k6, distro pip, .NET, JDK)"


def _n(count: int, word: str) -> str:
    return f"{count} {word}" + ("" if count == 1 else "s")


@dataclass
class Outcomes:
    total: int                      # distinct CVEs in the scan
    fixable_now: int
    fixed: int                      # by this run's change (the old version left the image)
    rebuild: int                    # rebuild-clearable, no code change
    not_fixed_now: int              # fixable now, but the fix did not land this run
    not_fixable: List[Tuple[str, int]] = field(default_factory=list)   # (why, CVEs), largest first
    unclassified: int = 0
    provisional: bool = False
    branch_build: Optional[int] = None     # the branch scan the "gone" numbers come from
    fixed_flagged: int = 0                 # fixed, but the branch scan still flags the CVE
    rebuild_flagged: int = 0               # rebuild-clearable, still flagged in the branch scan
    fixable: int = 0                       # X as SKILL.md step 5 counts it: every fixable-in-taurus CVE
    attempted: int = 0                     # CVEs whose fix landed in a branch the decision gate rejected
    recheck: str = ""                      # recheck_label(): why the counts were not re-checked, else ""

    @property
    def not_fixable_total(self) -> int:
        return sum(n for _, n in self.not_fixable)

    def headline(self) -> str:
        if self.branch_build:
            fixed_gone, rebuild_gone = self.fixed - self.fixed_flagged, self.rebuild - self.rebuild_flagged
            how = ", ".join(x for x in (f"{fixed_gone} by this run's fix" if fixed_gone else "",
                                        f"{rebuild_gone} by the rebuild" if rebuild_gone else "") if x)
            line = (f"{_n(self.total, 'CVE')} in the scan. Fixable now: {self.fixable_now} -> "
                    f"{fixed_gone + rebuild_gone} gone in the branch scan (build #{self.branch_build})"
                    + (f": {how}" if how else "") + ".")
            flagged = self.fixed_flagged + self.rebuild_flagged
            if flagged:
                line += (f" {flagged} more installed at the fixed version, but the scanner still flags "
                         f"{'it' if flagged == 1 else 'them'}: the distro lists the fix, the scanner's data does "
                         "not yet.")
        else:
            gone = self.fixed + self.rebuild
            how = ", ".join(x for x in (f"{self.fixed} by this run's fix" if self.fixed else "",
                                        f"{self.rebuild} by the rebuild" if self.rebuild else "") if x)
            line = (f"{_n(self.total, 'CVE')} in the scan. Fixable now: {self.fixable_now} -> {gone} expected gone "
                    "after merge" + (f" ({how})" if how else "") + ".")
        if self.not_fixed_now:
            line += f" {self.not_fixed_now} fixable now did not land this run."
        return line + (" (provisional - evidence pending)" if self.provisional else "")

    def summary_lines(self) -> List[str]:
        """SKILL.md step 19's headline, distinct CVEs: X detected -> Y fixed, then R on its own line
        (omitted at 0). Y is what this run's change removed, verified gone in the branch scan."""
        y = self.fixed - self.fixed_flagged
        line = f"Fixable in taurus (this run): {self.fixable} detected -> {y} fixed"
        if self.attempted:
            line += (f" (the decision gate failed: fixes for {_n(self.attempted, 'CVE')} were attempted and ship in "
                     "no PR)")
        elif self.branch_build and self.fixed:
            line += f" (old version gone in branch scan #{self.branch_build})"
        if self.fixed_flagged:
            line += (f"; {self.fixed_flagged} more installed at the fixed version, but the scanner still flags "
                     f"{'it' if self.fixed_flagged == 1 else 'them'}")
        lines = [line + self.qualifier()]
        if self.rebuild:
            r = (f"Rebuild-clearable: {self.rebuild} - no code change; the next master build clears "
                 f"{'it' if self.rebuild == 1 else 'them'} (part of the {self.fixable - y} not fixed, not an extra count)")
            if self.rebuild_flagged:
                r += f"; {self.rebuild_flagged} still flagged in branch scan #{self.branch_build}"
            lines.append(r)
        return lines

    def qualifier(self) -> str:
        """What the counts could not establish: evidence still pending, or no pre-PR re-check."""
        return (" (provisional - evidence pending)" if self.provisional else "") + \
            (f" ({self.recheck})" if self.recheck else "")

    def not_fixable_line(self) -> str:
        return f"Not fixable now: {self.not_fixable_total}"


# ---------------------------------------------------------------------------------- per CVE

def _fixable_by_cve(state: RunState) -> Dict[str, List[Finding]]:
    by_cve: Dict[str, List[Finding]] = {}
    for f in state.findings:
        if f.classification and f.classification.bucket is Bucket.FIXABLE:
            by_cve.setdefault(f.cve_id, []).append(f)
    return by_cve


def reason_text(key: str) -> str:
    """The reader's words for a blocking reason key (a BLOCKED label's value or a SCANNER key)."""
    return SCANNER[key] if key in SCANNER else BLOCKED[Label(key)]


def scanner_key(f: Finding) -> Optional[str]:
    """SCANNER_LAG or SCANNER_NO_FIX when the scanner, not taurus, keeps the row open."""
    c = f.classification
    return SCANNER_LAG if c.scanner_lag else SCANNER_NO_FIX if c.scanner_no_fix else None


def _why(f: Finding):
    return scanner_key(f) or f.classification.label


def cve_outcome(rows: List[Finding]) -> str:
    """For one CVE's fixable copies: 'fixed', 'rebuild', 'now', a SCANNER key, or the blocking label's
    value. A CVE counts as fixed or cleared only when every open copy is; a copy left open decides."""
    if all(f.classification.fixed for f in rows):
        return "fixed"
    open_why = [_why(f) for f in rows if not f.classification.fixed]
    if all(why is Label.REBUILD_CLEARABLE for why in open_why):
        return "rebuild"
    rest = [why for why in open_why if why is not Label.REBUILD_CLEARABLE]
    if not all(why in SCANNER or why in BLOCKED for why in rest):
        return "now"
    blocking = [label.value for label in BLOCKED if label in rest]
    return blocking[0] if blocking else next(k for k in SCANNER if k in rest)


def recheck_label(state: RunState) -> str:
    """SKILL.md step 17: a count the pre-PR re-check did not verify is labelled where it appears."""
    if state.recheck == "failed":
        return "pre-PR re-check failed: first-pass counts"
    if state.recheck != "done":
        return "counts not re-checked: the run stopped before the pre-PR re-check"
    return ""


def attempted_cves(state: RunState) -> List[str]:
    """The CVEs whose fix landed in a branch the decision gate then rejected: tried, shipped in no PR."""
    g = state.gate
    if g is None or g.outcome != "failed":
        return []
    return sorted({cve for v in g.of("landed") for cve in v.cves})


def outcome_by_cve(state: RunState) -> Dict[str, str]:
    return {cve: cve_outcome(rows) for cve, rows in _fixable_by_cve(state).items()}


# ---------------------------------------------------------------------------------- the branch scan

def scanned_build(state: RunState, use_scan: bool = True) -> Optional[int]:
    """The branch build whose scan the decision gate read, or None. `gate.aggregate` is set only
    by decision_gate, after branch_scan parsed a successful build's scan: a failed or unscanned
    build has a gate result without it. A scan with no findings is still a scan."""
    b, g = state.branch_build, state.gate
    if not use_scan or not b or not b.number or b.result != "SUCCESS" or g is None or not g.aggregate:
        return None
    return b.number


def branch_copy(state: RunState, f: Finding) -> Optional[Finding]:
    """The branch scan's row for this CVE on this package, if it still flags it."""
    return next((b for b in state.branch_findings if b.cve_id == f.cve_id and b.package == f.package), None)


def scan_note(state: RunState, f: Finding, use_scan: bool = True) -> Tuple[Optional[bool], str]:
    """(gone?, words) for one fixed or rebuild-clearable row. gone is None without a branch scan."""
    build = scanned_build(state, use_scan)
    if not build:
        return None, "expected; no branch scan to confirm"
    still = branch_copy(state, f)
    if still is None:
        return True, f"gone in branch build #{build}"
    if still.version != f.version:
        return False, f"branch build #{build} installed {still.version}, but the scanner still flags it"
    return False, f"still {still.version} in branch build #{build}"


def outcomes(state: RunState, use_scan: bool = True) -> Optional[Outcomes]:
    """`use_scan=False` words everything as an expectation (an R-only PR: a scanned branch, if
    any, carried a rejected fix, not what that PR merges)."""
    c = state.counts
    if c is None:
        return None
    tally: Dict[str, int] = {}
    flagged = {"fixed": 0, "rebuild": 0}
    build = scanned_build(state, use_scan)
    for cve, rows in _fixable_by_cve(state).items():
        key = cve_outcome(rows)
        tally[key] = tally.get(key, 0) + 1
        # a CVE is gone only if the branch scan flags no copy of it
        if build and key in flagged and any(branch_copy(state, f) is not None for f in rows):
            flagged[key] += 1
    groups: Dict[str, int] = {}
    for label, text in BLOCKED.items():
        if tally.get(label.value):
            groups[text] = tally[label.value]
    for key, text in SCANNER.items():
        if tally.get(key):
            groups[text] = tally[key]
    for key, n in c.z_breakdown.items():
        text = NOT_ACTIONABLE.get(key, THIRD_PARTY_TEXT if key in THIRD_PARTY else key)
        groups[text] = groups.get(text, 0) + n
    fixed, rebuild, now = tally.get("fixed", 0), tally.get("rebuild", 0), tally.get("now", 0)
    return Outcomes(total=c.fixable + c.not_actionable + c.unclassified, fixable_now=fixed + rebuild + now,
                    fixed=fixed, rebuild=rebuild, not_fixed_now=now,
                    not_fixable=sorted(groups.items(), key=lambda kv: -kv[1]),
                    unclassified=c.unclassified, provisional=c.provisional, branch_build=build,
                    fixed_flagged=flagged["fixed"], rebuild_flagged=flagged["rebuild"], fixable=sum(tally.values()),
                    attempted=len(attempted_cves(state)), recheck=recheck_label(state))


# ---------------------------------------------------------------------------------- rows

def _distinct(state: RunState, keep) -> List[Finding]:
    seen, out = set(), []
    for f in state.findings:
        if f.classification and keep(f) and (f.cve_id, f.package) not in seen:
            seen.add((f.cve_id, f.package))
            out.append(f)
    return out


def blocked_rows(state: RunState) -> List[Tuple[Finding, str]]:
    """(finding, reason key) per (CVE, package) of the CVEs not fixable now because a deferral blocks
    them, or because the scanner keeps flagging a fix that exists (a SCANNER key)."""
    outcome = outcome_by_cve(state)
    rows = _distinct(state, lambda f: f.classification.bucket is Bucket.FIXABLE and not f.classification.fixed
                     and (scanner_key(f) or f.classification.label in BLOCKED)
                     and outcome.get(f.cve_id) not in ("fixed", "rebuild", "now"))
    return [(f, scanner_key(f) or f.classification.label.value) for f in rows]


def not_landed_rows(state: RunState) -> List[Finding]:
    """Rows of the CVEs that were fixable now but whose fix did not land this run."""
    outcome = outcome_by_cve(state)
    return _distinct(state, lambda f: outcome.get(f.cve_id) == "now" and f.classification.bucket is Bucket.FIXABLE
                     and not f.classification.fixed and f.classification.label is not Label.REBUILD_CLEARABLE
                     and f.classification.label not in BLOCKED and not scanner_key(f))


def rebuild_rows(state: RunState) -> List[Finding]:
    return _distinct(state, lambda f: f.classification.label is Label.REBUILD_CLEARABLE)


def rebuild_how(state: RunState, f: Finding, use_scan: bool = True) -> str:
    return "rebuild - " + scan_note(state, f, use_scan)[1]


def fixed_how(state: RunState, f: Finding) -> str:
    return "this PR - " + scan_note(state, f)[1]
