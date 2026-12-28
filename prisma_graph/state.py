"""Typed run state shared by every node.

What the Jenkins phases of the skill hand to each other in prose ("report X, Y, R
and Z", "set pr_kind, fix_branch, ...") lives here as fields. Nodes return a dict
of the fields they change; LangGraph merges it into the state and checkpoints it.
"""
from __future__ import annotations

import operator
from datetime import datetime
from enum import Enum
from typing import Annotated, Dict, List, Literal, Optional

from pydantic import BaseModel, Field


class Freshness(str, Enum):
    UNKNOWN = "unknown"
    FRESH = "fresh"                # CSV Image ID == registry config digest
    STALE = "stale"                # differs: re-baseline by manifest digest
    INCONCLUSIVE = "inconclusive"  # registry digest could not be resolved


class PrKind(str, Enum):
    FIX = "fix"
    R_ONLY = "r-only"
    NOTES_ONLY = "notes-only"


class ScanStatus(str, Enum):
    QUEUED = "queued"        # triggered; only the queue item URL is known yet
    BUILDING = "building"
    SUCCESS = "success"
    FAILURE = "failure"
    HUNG = "hung"            # still building past polling.scan_hung_after_s

    @property
    def in_progress(self) -> bool:
        return self in (ScanStatus.QUEUED, ScanStatus.BUILDING)


class ScanRef(BaseModel):
    """A prisma-cloud-ondemand-scan build, from queue item to finished build."""

    image_url: str
    status: ScanStatus
    queue_url: Optional[str] = None      # the trigger's Location: header
    build_number: Optional[int] = None   # known once the queue item starts executing
    started_at: Optional[datetime] = None
    console_url: Optional[str] = None    # given to the user on FAILURE / HUNG

    @property
    def artifact_stem(self) -> str:
        # the job names the artifact after the image: taurus.csv, or taurus@sha256.csv for a digest scan
        name = self.image_url.rsplit("/", 1)[-1].split("@")[0].split(":")[0]
        return f"{name}@sha256" if "@sha256:" in self.image_url else name


class ImageRef(BaseModel):
    """What the registry says the image is right now."""

    manifest_digest: Optional[str] = None   # linux/amd64 manifest: what a scan by digest pins
    config_digest: Optional[str] = None     # compared against the scan CSV's Image ID
    index_digest: Optional[str] = None      # multi-arch index digest, when the tag is an index
    created: Optional[datetime] = None


class MasterBuild(BaseModel):
    """The taurus-community-master build that produced the scanned image."""

    number: int
    started_at: datetime
    finished_at: datetime


class Bucket(str, Enum):
    FIXABLE = "X"              # fixable in taurus (in scope, a fix exists)
    NOT_ACTIONABLE = "Z"       # not actionable in this repo
    UNCLASSIFIED = "?"         # no rule matched; needs a human or the Phase-3 LLM step


class Label(str, Enum):
    """SKILL.md step 5 reason vocabulary - exactly these labels."""
    # X - Y
    REBUILD_CLEARABLE = "rebuild-clearable"
    NOT_LANDED = "not-landed"
    RUNTIME_PATCHED = "runtime-patched"
    MAJOR_JUMP = "major-jump"
    SETUPTOOLS_PIN = "setuptools-pin"
    UPSTREAM_NOT_BUNDLED = "upstream-not-bundled"
    LOW_VALUE = "low-value"
    INCONCLUSIVE = "inconclusive"
    PRE_PR_RECHECK = "pre-pr-recheck"
    # Z
    JMETER_GATLING = "jmeter-gatling"
    K6_INTERNAL = "k6-internal"
    JDK_LATER_MAJOR = "jdk-later-major"
    DISTRO_PIP = "distro-pip"
    NO_RELEASED_PATCH = "no-released-patch"
    UBUNTU_ESM = "ubuntu-esm"
    DOTNET_NO_SERVICING = "dotnet-no-servicing"


class FixType(str, Enum):
    NPM_OVERRIDE_NEWMAN = "npm-override-newman"
    NPM_OVERRIDE_MOCHA = "npm-override-mocha"
    NPM_DIRECT = "npm-direct"
    JARTOOL = "jartool"
    NPM_INTERNAL = "npm-internal"
    RUBY_GEM = "ruby-gem"
    DOTNET_SDK = "dotnet-sdk"
    OS_PACKAGE = "os-package"
    PYTHON_BZT_TOOLS = "python-bzt-tools"       # /root/.bzt/python-packages (case 6)
    PYTHON_REQUIREMENTS = "python-requirements"  # /usr/local/lib/python3.x (cases 1-3)
    PYTHON_SETUPTOOLS_VENDORED = "python-setuptools-vendored"  # case 4
    PYTHON_DISTRO = "python-distro"             # /usr/lib/python3/dist-packages (case 5)


class Pending(str, Enum):
    """Evidence a later phase must gather before the verdict is final."""
    R_GATE = "r-gate"                    # category-4 provenance + build-start date test
    NPM_LOCKFILE = "npm-lockfile"        # does the latest npm 11.x bundle the fix? (R vs upstream-not-bundled)
    DOTNET_SERVICING = "dotnet-servicing"  # does a newer SDK fix it in the flagged file?
    UBUNTU_FEED = "ubuntu-feed"          # needed/deferred/ESM OS rows: released in noble security/updates?
    OSV = "osv"                          # needed/open npm/PyPI/Maven rows: does a fixed version exist?
    NODEJS_UPSTREAM = "nodejs-upstream"  # NodeSource nodejs rows: is the installed version past the Node.js fix?
    # never pending: the evidence kind of the model's rebuild decision (nodes/judge.py) when it
    # changed the evidence steps' verdict
    JUDGMENT = "judgment"


class Evidence(BaseModel):
    """One resolved lookup: what was checked, what it showed, and where (so a reader can re-check)."""

    kind: Pending
    verdict: str          # e.g. rebuild-clearable, upstream-not-bundled, needs-fix, fix-found, no-fix, inconclusive
    detail: str
    sources: List[str] = Field(default_factory=list)
    # an inconclusive rebuild verdict because a lookup failed or a fact could not be determined:
    # nothing was learned, so it never proves a rebuild clears the row (judge_rebuild refuses R on it)
    missing: bool = False
    # an inconclusive rebuild verdict because the fix was published inside the master build window
    # (between build start and the image push): never rebuild-clearable (judge_rebuild refuses R on it)
    window: bool = False


class Pinner(BaseModel):
    """A package in a `bzt -install-tools` tree that requires the flagged npm package: its own
    version and the range it declares (from today's resolved lockfile)."""
    package: str
    version: str
    spec: str


class Classification(BaseModel):
    bucket: Bucket
    category: str                      # "0", "1", "2", "3", "none" (no released patch) or "?"
    label: Optional[Label] = None      # final for Z; for X it comes from later phases
    fix_type: Optional[FixType] = None
    fixed_versions: List[str] = Field(default_factory=list)
    pending: List[Pending] = Field(default_factory=list)
    note: str = ""
    evidence: List[Evidence] = Field(default_factory=list)
    binaries: List[str] = Field(default_factory=list)   # OS rows: the binaries a fix must upgrade
    # OS rows the gate found installed with an exact apt pin: {binary: the Dockerfile step that pins it}.
    # The fix is raising that pin (Recipe.OS_PIN_BUMP), never an --only-upgrade entry.
    pins: Dict[str, str] = Field(default_factory=dict)
    # OS rows: the master build log's Dockerfile steps that installed the row's binaries (empty when a
    # binary comes from ubuntu:24.04 or the step is unknown). settle_rebuild uses them to tell whether
    # the branch build could have reused a cached layer for the row.
    install_steps: List[str] = Field(default_factory=list)
    # npm tool rows: every package in the tool's resolved tree that requires this package (the
    # scan's Path does not name them all); an override's removal marker names each of them
    pinners: List[Pinner] = Field(default_factory=list)
    fixed: bool = False      # Y: a change made this run, verified gone in the branch scan (phase 6)
    # the branch rebuild installed the fix, yet the scanner still flags the row (its data lags the
    # distro's): not cleared by a rebuild, a Prisma suppression candidate. Label is NOT_LANDED.
    scanner_lag: bool = False
    # Ubuntu released a fix above the installed version, but the scanner's own record has none (its
    # Fix Status is not "fixed in"): it flags the row at every version, so neither a rebuild nor a
    # code change clears it. A Prisma suppression candidate, never rebuild-clearable. Label NOT_LANDED.
    scanner_no_fix: bool = False


class Finding(BaseModel):
    """One scan row. `package` is Prisma's Source Package (a SOURCE name for OS packages).
    Other CSV columns stay in `raw` until a phase needs them."""

    cve_id: str
    severity: str
    cvss: Optional[float] = None
    package: str
    version: str
    fix_status: str = ""
    path: str = ""
    raw: dict = Field(default_factory=dict)
    classification: Optional[Classification] = None


class Recipe(str, Enum):
    """How a planned fix is applied (phase 4b). Each fits only some fix types (see classify.RECIPES_FOR)."""
    REQUIREMENTS_PIN = "requirements-pin"          # bump or add an == pin in requirements.txt
    SETUPTOOLS_PIN = "setuptools-pin-bump"         # move the setuptools== pin (vendored deps)
    PIP_CONSTRAINT = "pip-constraint"              # PipInstaller.pip_constraints (bzt -install-tools copy)
    NPM_OVERRIDE = "npm-override"                  # Newman / Mocha overrides block in the Dockerfile
    NPM_DIRECT_BUMP = "npm-direct-bump"            # PACKAGE_NAME constant in bzt/modules/javascript.py
    OS_ONLY_UPGRADE = "os-only-upgrade"            # the unpinned --only-upgrade list
    OS_PIN_BUMP = "os-pin-bump"                    # raise an exact apt pin `pkg=old` in the Dockerfile
    DOTNET_SDK_BUMP = "dotnet-sdk-bump"            # ARG DOTNET_SDK_VERSION / ASPNET_MIN / SHA512
    RUBY_VERSION_BUMP = "ruby-version-bump"        # ARG RUBY_VERSION
    RUBY_GEM_INSTALL = "ruby-gem-install"          # gem install -v + the runtime assertion
    JARTOOL_BUMP = "jartool-bump"                  # JarTool VERSION / REMOTE_PATH


class Covered(BaseModel):
    """One plan group (package copy) a merged PlannedFix covers."""
    group: str
    version: str
    path: str
    cves: List[str]


class PlannedFix(BaseModel):
    """One edit the plan step decided to apply. Groups whose fixes are the same edit (same recipe,
    package, target and location, e.g. one npm override for two copies) are merged into one entry:
    `covers` then lists every group it covers, this entry's own first; empty for a single group."""
    group: str
    fix_type: FixType
    package: str
    version: str
    path: str
    cves: List[str]
    recipe: Recipe
    target_version: str
    reason: str
    lesson: Optional[str] = None
    covers: List[Covered] = Field(default_factory=list)

    @property
    def keys(self) -> List[str]:
        return [c.group for c in self.covers] or [self.group]

    def parts(self) -> List["PlannedFix"]:
        """One single-group view per covered group (itself when nothing was merged)."""
        if not self.covers:
            return [self]
        return [self.model_copy(update={"group": c.group, "version": c.version, "path": c.path, "cves": c.cves,
                                        "covers": []}) for c in self.covers]


class AppliedFix(BaseModel):
    """What happened to one planned fix in the worktree."""
    group: str
    recipe: Recipe
    package: str
    target_version: str
    cves: List[str]
    outcome: Literal["applied", "failed"]
    files: List[str] = Field(default_factory=list)
    detail: str = ""
    groups: List[str] = Field(default_factory=list)     # every plan group the edit covers (PlannedFix.keys)

    @property
    def keys(self) -> List[str]:
        return self.groups or [self.group]


class ReviewComment(BaseModel):
    """One reviewer comment on the fix commit, and the triage decision on it (SKILL.md step 12)."""
    id: str
    file: str
    severity: Literal["critical", "important", "minor"]
    issue: str
    suggestion: str = ""
    line: Optional[int] = None       # where in the file, when the reviewer gave it
    why: str = ""                    # why it matters
    decision: Optional[Literal["change", "keep"]] = None
    justification: str = ""
    outcome: str = ""            # what happened when a "change" was applied


class BranchBuild(BaseModel):
    """The taurus-branch-builder build of the fix branch (SKILL.md step 14)."""
    queue_url: Optional[str] = None
    number: Optional[int] = None
    result: Optional[str] = None
    console_url: Optional[str] = None
    image: Optional[str] = None


class PruneCheck(BaseModel):
    """A temporary fix (a Dockerfile step under a `# remove when ...` marker) and whether its removal
    condition is met now. Report only (SKILL.md step 7's pruning): nothing is removed."""
    line: int                        # the marker's line in the base Dockerfile
    marker: str                      # the marker line, without the leading "#"
    cves: List[str] = Field(default_factory=list)       # what the workaround is for
    in_scan: List[str] = Field(default_factory=list)    # those the baseline scan still flags
    verdict: Literal["met", "not-met", "unknown"] = "unknown"
    evidence: str = ""
    sources: List[str] = Field(default_factory=list)    # the fetched URLs that showed it


class FixVerdict(BaseModel):
    """Check 1 for one applied fix."""
    group: str
    recipe: Recipe
    package: str
    old_version: str
    target_version: str
    cves: List[str]
    verdict: Literal["landed", "not-landed", "runtime-patched"]
    reason: str


class NewCve(BaseModel):
    """A CVE on the branch that was not flagged on that package at baseline."""
    cve: str
    package: str
    version: str
    paths: List[str]
    cause: str                    # which edit or tree brings it in, or why it is not attributed to one
    verdict: Literal["gate-failing", "drift", "moved"]


class GateResult(BaseModel):
    """SKILL.md step 15's per-package decision gate."""
    outcome: Literal["passed", "failed", "runtime-patch-only", "inconclusive"]
    fixes: List[FixVerdict] = Field(default_factory=list)
    new_cves: List[NewCve] = Field(default_factory=list)
    aggregate: str = ""
    reason: str = ""

    def of(self, verdict: str) -> List[FixVerdict]:
        return [f for f in self.fixes if f.verdict == verdict]

    def new(self, verdict: str) -> List[NewCve]:
        return [n for n in self.new_cves if n.verdict == verdict]


class Lesson(BaseModel):
    """A durable lesson for lessons_learned.md (fix reasoning only), or a process problem that
    needs a code change instead (never written into the notes)."""
    kind: Literal["lesson", "process"]
    summary: str                     # one line: the PR title / summary uses it
    heading: str = ""                # the lessons_learned.md section ("## ...") it belongs under
    old_text: str = ""               # replace exactly this (must occur once); empty -> append a new entry
    new_text: str = ""
    applied: bool = False


class Counts(BaseModel):
    """Distinct-CVE counts for reporting (SKILL.md step 5). A CVE with any X occurrence counts
    in X; Z holds CVEs with no X occurrence, so X and Z partition the distinct CVEs (the raw
    total counts per occurrence and is context only). `provisional` until the evidence
    phases have resolved every pending item."""

    fixable: int = 0              # X
    fixed: int = 0                # Y
    rebuild_clearable: int = 0    # R, a labelled subset of X - Y
    not_actionable: int = 0       # Z
    unclassified: int = 0
    z_breakdown: Dict[str, int] = Field(default_factory=dict)
    pending: Dict[str, int] = Field(default_factory=dict)
    raw_total: int = 0
    raw_by_severity: Dict[str, int] = Field(default_factory=dict)
    provisional: bool = True


class RunState(BaseModel):
    dry_run: bool = True
    requested_scan: Optional[int] = None   # --scan: use this baseline scan build
    compare: bool = False                  # --compare: own branch prefix, draft PR with the DO NOT MERGE label

    # acquisition (phase 1)
    unstable_pushed_at: Optional[datetime] = None
    scan: Optional[ScanRef] = None
    scan_valid: bool = False
    image: Optional[ImageRef] = None
    scan_image_id: Optional[str] = None
    freshness: Freshness = Freshness.UNKNOWN
    rebaselined: bool = False
    master_build: Optional[MasterBuild] = None
    findings: List[Finding] = Field(default_factory=list)

    # fixing (phase 4)
    fix_plan: List[PlannedFix] = Field(default_factory=list)
    worktree: Optional[str] = None
    applied: List[AppliedFix] = Field(default_factory=list)
    tests_passed: Optional[bool] = None
    coverage: Optional[str] = None            # "base X% -> branch Y%" or why the gate was skipped
    fix_commit: Optional[str] = None

    # review and push (phase 5)
    review: List[ReviewComment] = Field(default_factory=list)
    review_note: str = ""                     # for the PR body: which reviewer ran, or why none did
    review_verdict: str = ""                  # ready / with-fixes / not-ready, as the reviewer judged the commit
    review_summary: str = ""                  # the reviewer's overall assessment
    review_lesson: str = ""                   # a possible lesson the reviewer saw; write_lesson weighs it
    pushed: bool = False

    # delivery (phase 7)
    lesson: Optional[Lesson] = None
    delivery: Optional[PrKind] = None
    delivery_reason: str = ""
    delivery_worktree: Optional[str] = None
    delivery_branch: Optional[str] = None
    pr_url: Optional[str] = None
    republish_note: str = ""
    delivery_error: Optional[str] = None      # a delivery step failed (or was blocked by dry-run)

    # verification (phase 6)
    branch_build: Optional[BranchBuild] = None
    branch_findings: List[Finding] = Field(default_factory=list)
    branch_inventory: Dict[str, List[str]] = Field(default_factory=dict)   # "name\x00version" -> paths
    # the branch build console's Dockerfile steps: {instruction: "ran" | "cached" | "unknown"}
    # (verify.build_steps); settle_rebuild takes the same version as proof only on a step that ran
    branch_steps: Dict[str, str] = Field(default_factory=dict)
    ruby_check: str = ""        # the printed `Ruby CVE check OK: ...` line of the branch build, if any
    gate: Optional[GateResult] = None
    # earlier conclusions the branch scan disproved (a rebuild-clearable row the rebuild did not
    # clear), one line per package: write_lesson weighs them even when the gate passed
    disproved: List[str] = Field(default_factory=list)
    # lessons_learned.md entries whose stated facts the plan step's evidence contradicts (an
    # advisory gained a backfix the entry says does not exist): write_lesson corrects them
    lesson_conflicts: List[str] = Field(default_factory=list)
    prune_checks: List[PruneCheck] = Field(default_factory=list)   # report only

    # reporting and delivery (later phases)
    counts: Optional[Counts] = None
    # SKILL.md step 15's pre-PR re-check: a count it did not verify is labelled where it is published
    recheck: Literal["not-run", "done", "failed"] = "not-run"
    # rows the first pass called not actionable that the pre-PR re-check found fixable or
    # rebuild-clearable, one line per package with what each pass saw: write_lesson weighs them
    recheck_misclassified: List[str] = Field(default_factory=list)
    pr_kind: Optional[PrKind] = None
    pr_number: Optional[int] = None
    fix_branch: Optional[str] = None
    unit_test_reject: bool = False
    jira_key: Optional[str] = None

    # a run that ends early says why; no_pr_note is what Slack posts in that case
    stop_reason: Optional[str] = None
    no_pr_note: Optional[str] = None
    slack_note: Optional[str] = None           # posted / printed / skipped / failed (step 17)

    # things the run could not establish; they qualify every result that depends on them
    caveats: Annotated[List[str], operator.add] = Field(default_factory=list)

    # model token use, one entry per node run that called a model (prisma_graph.usage)
    usage: Annotated[List[dict], operator.add] = Field(default_factory=list)

    # append-only narration, one line per node event
    log: Annotated[List[str], operator.add] = Field(default_factory=list)
