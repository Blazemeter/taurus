"""Typed run state shared by every node.

What the Jenkins phases of the skill hand to each other in prose ("report X, Y, R
and Z", "set pr_kind, fix_branch, ...") lives here as fields. Nodes return a dict
of the fields they change; LangGraph merges it into the state and checkpoints it.
"""
from __future__ import annotations

import operator
from datetime import datetime
from enum import Enum
from typing import Annotated, List, Optional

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


class Counts(BaseModel):
    """Distinct-CVE counts for reporting (SKILL.md step 5)."""

    fixable: int = 0              # X
    fixed: int = 0                # Y
    rebuild_clearable: int = 0    # R, a labelled subset of X - Y
    not_actionable: int = 0       # Z


class RunState(BaseModel):
    dry_run: bool = True
    requested_scan: Optional[int] = None   # --scan: use this baseline scan build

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

    # reporting and delivery (later phases)
    counts: Optional[Counts] = None
    pr_kind: Optional[PrKind] = None
    pr_number: Optional[int] = None
    fix_branch: Optional[str] = None
    unit_test_reject: bool = False
    jira_key: Optional[str] = None

    # a run that ends early says why; no_pr_note is what Slack posts in that case
    stop_reason: Optional[str] = None
    no_pr_note: Optional[str] = None

    # things the run could not establish; they qualify every result that depends on them
    caveats: Annotated[List[str], operator.add] = Field(default_factory=list)

    # append-only narration, one line per node event
    log: Annotated[List[str], operator.add] = Field(default_factory=list)
