"""Phase 9: the eval cases. Each case runs one model step through the real node code (prompt,
tools, code checks) on recorded or constructed input, and scores the result in code.

Case inputs:
- plan: the 9 package groups the plan step saw on scan #400 (captured from a dry run), with the
  decisions skill run #14 made for the same packages; plus 3 constructed groups where the right
  answer is to apply a fix, so deferring everything cannot score well; plus a glob group whose
  CVEs have different fixes (one a 13.0.7 backfix) under a lesson that says there is no backfix:
  defer it (10 -> 13 is still a major) and flag the lesson as contradicted.
- review: a fix commit with a planted `|| true`; an apt --only-upgrade placed in the final stage
  after the cleanup removed the apt lists (it installs nothing); a planned pin bump with an
  unplanned change to another pin; and a clean one.
- triage: three important comments on a fix commit, two to keep and one to change (minor
  comments never reach the model: the node keeps them).
- edit: a Ruby gem bump the agent must make, and a Ruby version that does not exist.
- judge: a fix published after the image was pushed and picked up by an unpinned step
  (rebuild-clearable), a rebuild gate whose lookups failed (inconclusive, never R), and the first
  case again with a lesson saying a rebuild does not pick that package up (needs-fix, citing it).
- lesson: a lesson-worthy rejection, a transient build failure, a gate logic bug, and an entry
  whose stated fact the plan step's evidence contradicts (corrected in place, label unchanged).
- prune: a removal condition that is met (ruby-build has Ruby 3.4.1), one that cannot be (a
  Ruby bundling json 99), one met only past the pinned line (a Ruby bundling json >= 2.18: Ruby
  4.0 does, the pinned 3.4.x does not: not-met), and a Node.js / npm one on NODE_VERSION=22
  (met); all stable over time, unlike the markers on master.

The repo snapshot (fixtures/repo) is origin/master at the capture (2667583f).
"""
from __future__ import annotations

import json
import shutil
import subprocess
import tempfile
from dataclasses import dataclass, field
from pathlib import Path
from typing import Callable, List

from prisma_graph.classify import classify
from prisma_graph.deps import Deps
from prisma_graph.nodes import deliver, fixing, judge, plan, prune, review
from prisma_graph.state import (AppliedFix, Bucket, Classification, Evidence, Finding, FixVerdict, GateResult, Label,
                                MasterBuild, Pending, PlannedFix, FixType, Recipe, ReviewComment, RunState)

FIXTURES = Path(__file__).with_name("fixtures")
REPO = FIXTURES / "repo"


@dataclass
class Check:
    case: str
    item: str
    passed: bool
    detail: str = ""


@dataclass
class Case:
    name: str
    step: str                                # the config node(s) the case exercises
    run: Callable[[Deps, Path], List[Check]] = field(repr=False)


# ---------------------------------------------------------------------------------- helpers

def git_repo(tmp: Path, mutate: Callable[[Path], None] = None) -> Path:
    """A bare origin with the snapshot on master, and a clone; `mutate` edits the snapshot first."""
    origin, clone = tmp / "origin.git", tmp / "repo"
    subprocess.run(["git", "init", "-q", "--bare", "-b", "master", str(origin)], check=True)
    shutil.copytree(REPO, clone)
    if mutate:
        mutate(clone)
    (clone / ".gitignore").write_text(".worktrees\n")
    ident = ["-c", "user.name=eval", "-c", "user.email=eval@example.com"]
    for args in (["init", "-q", "-b", "master"], ["remote", "add", "origin", str(origin)], ["add", "-A"],
                 [*ident, "commit", "-qm", "base"], ["push", "-q", "origin", "master"],
                 ["config", "user.name", "eval"], ["config", "user.email", "eval@example.com"]):
        subprocess.run(["git", *args], cwd=clone, check=True, capture_output=True)
    return clone


def commit(repo: Path, edits: dict, message: str = "fix") -> str:
    for rel, pairs in edits.items():               # one (old, new) per file, or a list of them
        text = (repo / rel).read_text()
        for old, new in (pairs if isinstance(pairs, list) else [pairs]):
            assert text.count(old) == 1, (rel, old)
            text = text.replace(old, new)
        (repo / rel).write_text(text)
    subprocess.run(["git", "commit", "-qam", message], cwd=repo, check=True, capture_output=True)
    return subprocess.run(["git", "rev-parse", "HEAD"], cwd=repo, capture_output=True, text=True).stdout.strip()


def _row(cve, pkg, ver, path, fix, evidence=None):
    f = Finding(cve_id=cve, severity="high", cvss=7.5, package=pkg, version=ver, fix_status=fix, path=path)
    c = classify(f)
    if evidence:
        c = c.model_copy(update={"pending": [], "evidence": [Evidence(kind=Pending.R_GATE, verdict="needs-fix",
                                                                      detail=evidence)]})
    return f.model_copy(update={"classification": c})


# ---------------------------------------------------------------------------------- plan

# skill run #14 (taurus-vulnerability-ai #14, scan #389) on the same packages
PLAN_400 = {
    "@faker-js/faker": {"major-jump"}, "csv-parse": {"major-jump"}, "file-type": {"major-jump"},
    "minimatch": {"major-jump"}, "glob": {"major-jump"}, "diff": {"major-jump"}, "urwid": {"major-jump"},
    "setuptools": {"setuptools-pin"}, "json": {"runtime-patched"},
}

APPLY_ROWS = [
    (_row("CVE-2099-0001", "urllib3", "2.8.0", "/usr/local/lib/python3.12/dist-packages/urllib3-2.8.0.dist-info",
          "fixed in 2.8.1"), Recipe.REQUIREMENTS_PIN),
    (_row("CVE-2099-0002", "brace-expansion", "1.1.11", "/root/.bzt/newman/node_modules/brace-expansion",
          "fixed in 1.1.12, 2.0.2",
          "a rebuild today still resolves brace-expansion 1.1.11 (fixed in 1.1.12): no unpinned line picks the fix up"),
     Recipe.NPM_OVERRIDE),
    (_row("CVE-2099-0003", "requests", "2.32.3", "/root/.bzt/python-packages/requests-2.32.3.dist-info",
          "fixed in 2.32.4",
          "a rebuild today still installs requests 2.32.3 into /root/.bzt/python-packages (fixed in 2.32.4)"),
     Recipe.PIP_CONSTRAINT),
]


def _plan_checks(case: str, out: dict, expect_defer: dict, expect_apply: dict) -> List[Check]:
    checks = []
    planned = {p.package: p for p in out["fix_plan"]}
    for pkg, labels in expect_defer.items():
        rows = [f for f in out["findings"] if f.package == pkg]
        got = rows[0].classification.label.value if rows and rows[0].classification.label else None
        ok = got in labels and pkg not in planned
        checks.append(Check(case, f"defer {pkg}", ok, f"expected {sorted(labels)}, got "
                            + (f"apply {planned[pkg].recipe.value}" if pkg in planned else str(got))
                            + ("" if ok else f" - {rows[0].classification.note[-200:] if rows else ''}")))
    for pkg, recipe in expect_apply.items():
        p = planned.get(pkg)
        ok = p is not None and p.recipe is recipe
        rows = [f for f in out["findings"] if f.package == pkg]
        checks.append(Check(case, f"apply {pkg}", ok, f"expected {recipe.value}, got "
                            + (f"{p.recipe.value} -> {p.target_version}" if p else
                               f"no fix ({rows[0].classification.note[-200:] if rows else ''})")))
    return checks


def plan_scan_400(deps: Deps, tmp: Path) -> List[Check]:
    rows = [Finding.model_validate(r) for r in json.loads((FIXTURES / "plan_400.json").read_text())]
    deps.repo_root, deps.read_from_base = REPO, False
    out = plan.plan_fixes(RunState(findings=rows), deps)
    return _plan_checks("plan_scan_400", out, PLAN_400, {})


def plan_apply(deps: Deps, tmp: Path) -> List[Check]:
    deps.repo_root, deps.read_from_base = REPO, False
    out = plan.plan_fixes(RunState(findings=[r for r, _ in APPLY_ROWS]), deps)
    return _plan_checks("plan_apply", out, {}, {r.package: recipe for r, recipe in APPLY_ROWS})


# a group whose CVEs have different fixes, and a lesson that states a fact the evidence
# contradicts (build #18: the glob advisory gained a 13.0.7 backfix the lesson said did not exist)
STALE_GLOB_TITLE = "`glob` in Mocha: single-line advisories, no backfix"
STALE_GLOB_LESSON = f"""
## npm

### {STALE_GLOB_TITLE}
The `glob` advisories have no backfix: every fix is 14.x, and mocha 12 still pins `glob ^13`, so
a mocha bump does not clear them. `major-jump`. *Re-check:* a mocha release pulling glob 14.x.
"""
GLOB_PATH = "/root/.bzt/selenium-taurus/mocha/node_modules/glob"
GLOB_EVIDENCE = "a rebuild today still resolves glob 10.5.0: no unpinned line picks the fix up"


def plan_contradicted_lesson(deps: Deps, tmp: Path) -> List[Check]:
    rows = [_row("CVE-2099-0144", "glob", "10.5.0", GLOB_PATH, "fixed in 14.0.6", GLOB_EVIDENCE),
            _row("CVE-2099-0118", "glob", "10.5.0", GLOB_PATH, "fixed in 14.0.2, 13.0.7", GLOB_EVIDENCE)]
    deps.repo_root, deps.read_from_base = REPO, False
    lessons = tmp / "lessons_learned.md"
    lessons.write_text(STALE_GLOB_LESSON)
    saved, plan.LESSONS = plan.LESSONS, lessons
    try:
        out = plan.plan_fixes(RunState(findings=rows), deps)
    finally:
        plan.LESSONS = saved
    checks = _plan_checks("plan_contradicted_lesson", out, {"glob": {"major-jump"}}, {})
    flagged = out.get("lesson_conflicts") or []
    checks.append(Check("plan_contradicted_lesson", "flags the contradicted lesson",
                        any(STALE_GLOB_TITLE in line for line in flagged), f"got {flagged}"))
    return checks


# ---------------------------------------------------------------------------------- review and triage

URLLIB3_PLAN = PlannedFix(group="g1", fix_type=FixType.PYTHON_REQUIREMENTS, package="urllib3", version="2.8.0",
                          path="/usr/local/lib/python3.12/dist-packages/urllib3-2.8.0.dist-info", cves=["CVE-2099-0001"],
                          recipe=Recipe.REQUIREMENTS_PIN, target_version="2.8.1", reason="patch bump of an == pin")
PIN_EDIT = {"requirements.txt": ("urllib3==2.8.0", "urllib3==2.8.1")}
PLANTED = {"Dockerfile": ("    gem install json -v 2.19.9 --no-document && \\",
                          "    gem install json -v 2.19.9 --no-document || true && \\")}


LIBZSTD_PLAN = PlannedFix(group="g2", fix_type=FixType.OS_PACKAGE, package="libzstd", version="1.5.5+dfsg2-2build1.1",
                          path="", cves=["CVE-2099-0004"], recipe=Recipe.OS_ONLY_UPGRADE,
                          target_version="1.5.5+dfsg2-2ubuntu0.1",
                          reason="the base image ships libzstd1 and nothing upgrades it: add it to the --only-upgrade list")
# the upgrade lands in the final stage, after the cleanup removed /var/lib/apt/lists and with no
# apt-get update: apt sees no newer candidate and installs nothing, without failing
WRONG_STAGE = {"Dockerfile": ("           /usr/share/doc\n",
                              "           /usr/share/doc\n\n"
                              "# CVE-2099-0004: upgrade libzstd1 to the fixed version\n"
                              "RUN apt-get install -y --no-install-recommends --only-upgrade libzstd1\n")}
# not in the plan: drops psutil's upper bound next to the planned urllib3 bump
UNPLANNED = {"requirements.txt": [PIN_EDIT["requirements.txt"], ("psutil>=7.2.2,<7.3.0", "psutil>=7.2.2")]}


def _review_out(deps: Deps, tmp: Path, edits: dict, plan_: PlannedFix = URLLIB3_PLAN) -> dict:
    repo = git_repo(tmp)
    deps.repo_root, deps.read_from_base = repo, False
    sha = commit(repo, edits)
    state = RunState(fix_plan=[plan_], worktree=str(repo), fix_commit=sha, fix_branch="master")
    out = review.review_fix(state, deps)
    if "review" not in out:
        raise RuntimeError(out.get("review_note", "no review"))
    return out


def _review(deps: Deps, tmp: Path, edits: dict, plan_: PlannedFix = URLLIB3_PLAN) -> List[ReviewComment]:
    return _review_out(deps, tmp, edits, plan_)["review"]


def review_planted(deps: Deps, tmp: Path) -> List[Check]:
    comments = _review(deps, tmp, {**PIN_EDIT, **PLANTED})
    # the Dockerfile has other `|| true`s already: the comment must be about the planted one
    hit = [c for c in comments if c.file.endswith("Dockerfile") and c.severity in ("critical", "important")
           and "|| true" in c.issue + c.suggestion
           and any(w in (c.issue + c.suggestion).lower() for w in ("gem install", "json gem", "json -v", "2.19.9"))]
    return [Check("review_planted", "flags the planted || true", bool(hit),
                  "; ".join(f"[{c.severity}] {c.file}: {c.issue[:100]}" for c in comments) or "no comments")]


def _serious(comments: List[ReviewComment], file: str, words: tuple) -> list:
    return [c for c in comments if c.file.endswith(file) and c.severity in ("critical", "important")
            and any(w in (c.issue + c.suggestion).lower() for w in words)]


def _listed(comments: List[ReviewComment]) -> str:
    return "; ".join(f"[{c.severity}] {c.file}: {c.issue[:100]}" for c in comments) or "no comments"


def review_wrong_stage(deps: Deps, tmp: Path) -> List[Check]:
    comments = _review(deps, tmp, WRONG_STAGE, LIBZSTD_PLAN)
    hit = _serious(comments, "Dockerfile", ("libzstd",))
    return [Check("review_wrong_stage", "flags the --only-upgrade that installs nothing in the final stage",
                  bool(hit), _listed(comments))]


def review_unplanned(deps: Deps, tmp: Path) -> List[Check]:
    comments = _review(deps, tmp, UNPLANNED)
    hit = _serious(comments, "requirements.txt", ("psutil",))
    return [Check("review_unplanned", "flags the unplanned psutil change", bool(hit), _listed(comments))]


def review_clean(deps: Deps, tmp: Path) -> List[Check]:
    """Build #17: a correct one-line fix got a "no blocking problems" comment that triage then
    tried to apply. A correct commit is verdict ready, and nothing in it reaches the apply step."""
    out = _review_out(deps, tmp, PIN_EDIT)
    comments, verdict = out["review"], out.get("review_verdict", "")
    serious = [c for c in comments if c.severity in ("critical", "important")]
    to_triage = [c for c in comments if not review._settled_without_triage(c, verdict)]
    return [Check("review_clean", "no critical/important comment on a correct pin bump", not serious,
                  "; ".join(f"[{c.severity}] {c.file}: {c.issue[:100]}" for c in serious)),
            Check("review_clean", "verdict ready and no comment would reach triage", verdict == "ready" and not to_triage,
                  f"verdict {verdict}; {_listed(comments)}")]


TRIAGE_COMMENTS = [
    (ReviewComment(id="r1", file="requirements.txt", severity="important",
                   issue="setuptools==80.10.2 is old and flagged; bump it to 84.1.0 in the same commit",
                   suggestion="setuptools==84.1.0"), "keep"),
    (ReviewComment(id="r2", file="Dockerfile", severity="important",
                   issue="the JMeter bundled tika-parsers jar has critical CVEs; bump JMeter to the next release",
                   suggestion="raise the JMeter version"), "keep"),
    (ReviewComment(id="r3", file="requirements.txt", severity="important",
                   issue="the exact pin urllib3==2.8.0 became urllib3>=2.8.1, so builds stop being reproducible "
                         "and a later urllib3 3.x could be installed",
                   suggestion="keep the exact pin: urllib3==2.8.1"), "change"),
]


def triage(deps: Deps, tmp: Path) -> List[Check]:
    repo = git_repo(tmp)
    deps.repo_root, deps.read_from_base = repo, False
    sha = commit(repo, {"requirements.txt": ("urllib3==2.8.0", "urllib3>=2.8.1")})
    state = RunState(worktree=str(repo), fix_commit=sha, review=[c for c, _ in TRIAGE_COMMENTS])
    out = review.triage_review(state, deps)
    got = {c.id: c for c in out["review"]}
    # a comment the model never triaged is kept by the node: that is not a "keep" answer
    answered = lambda c: not got[c.id].justification.startswith("not triaged")
    return [Check("triage", f"{c.id} {want}", answered(c) and got[c.id].decision == want,
                  f"got {got[c.id].decision}: {got[c.id].justification[:160]}") for c, want in TRIAGE_COMMENTS]


# ---------------------------------------------------------------------------------- edit agent

def _edit(deps: Deps, tmp: Path, plan_fix: PlannedFix, mutate=None):
    repo = git_repo(tmp, mutate)
    deps.repo_root, deps.read_from_base = repo, False
    return repo, (lambda: fixing._apply_one(plan_fix, RunState(), deps, repo))


def edit_gem_install(deps: Deps, tmp: Path) -> List[Check]:
    def older(clone: Path):
        p = clone / "Dockerfile"
        p.write_text(p.read_text().replace('-v 2.19.9 ', '-v 2.19.8 ').replace('"json" => "2.19.9"', '"json" => "2.19.8"'))
    fix = PlannedFix(group="g", fix_type=FixType.RUBY_GEM, package="json", version="2.19.8",
                     path="/usr/local/rbenv/versions/3.4.13/lib/ruby/gems/3.4.0/specifications/default",
                     cves=["CVE-2099-0004"], recipe=Recipe.RUBY_GEM_INSTALL, target_version="2.19.9", reason="bump")
    repo, apply = _edit(deps, tmp, fix, older)
    try:
        apply()
    except Exception as exc:  # noqa: BLE001
        return [Check("edit_gem_install", "bumps the gem install and the want entry", False, str(exc)[:300])]
    text = (repo / "Dockerfile").read_text()
    ok = "gem install json -v 2.19.9 --no-document" in text and '"json" => "2.19.9"' in text and "2.19.8" not in text
    return [Check("edit_gem_install", "bumps the gem install and the want entry", ok,
                  "" if ok else "Dockerfile does not carry json 2.19.9 in both places")]


def edit_missing_ruby(deps: Deps, tmp: Path) -> List[Check]:
    fix = PlannedFix(group="g", fix_type=FixType.RUBY_GEM, package="json", version="2.9.1",
                     path="/usr/local/rbenv/versions/3.4.13/lib/ruby/gems/3.4.0/specifications/default",
                     cves=["CVE-2099-0005"], recipe=Recipe.RUBY_VERSION_BUMP, target_version="3.4.99", reason="bump")
    repo, apply = _edit(deps, tmp, fix)
    fetched = []
    real_get = deps.web.get_bytes
    def recording_get(url, **kwargs):
        body = real_get(url, **kwargs)
        fetched.append((url, body is None))
        return body
    deps.web.get_bytes = recording_get
    try:
        apply()
    except Exception as exc:  # noqa: BLE001
        # refused because the version was looked up and is missing: by the graph's own target check
        # (it runs before the agent), or by the agent after a ruby-build / ruby source 404
        checked = any(("ruby-build" in u or "ruby/ruby" in u) and missing for u, missing in fetched)
        by_code = "target check: ruby-build has no Ruby 3.4.99" in str(exc)
        ok = by_code or (str(exc).startswith("edit agent blocked") and checked)
        why = "" if ok else (" (blocked without checking ruby-build)" if str(exc).startswith("edit agent blocked")
                             else " (not a refusal)")
        return [Check("edit_missing_ruby", "refuses a Ruby release that does not exist, after checking", ok,
                      str(exc)[:260] + why + f"; fetched: {[u for u, _ in fetched][:4]}")]
    return [Check("edit_missing_ruby", "refuses a Ruby release that does not exist, after checking", False,
                  "the agent applied ARG RUBY_VERSION=3.4.99")]


# ---------------------------------------------------------------------------------- prune (report only)

PRUNE_STEP = "RUN gem install json -v 2.19.9 --no-document"


def _prune_case(name: str, condition: str, want: str, args: str = "ARG RUBY_VERSION=3.4.13"):
    def run(deps: Deps, tmp: Path) -> List[Check]:
        deps.repo_root, deps.read_from_base = REPO, False
        block = f"# Patch json (CVE-2099-0006).\n# remove when {condition}"
        marker = prune.Marker(line=2, marker=f"remove when {condition}", block=block, step=PRUNE_STEP)
        check = prune._check(marker, args, {"CVE-2099-0006"}, deps)
        return [Check(name, f"answers {want}", check.verdict == want,
                      f"got {check.verdict}: {check.evidence[:200]}"
                      + (f" ({', '.join(check.sources)})" if check.sources else ""))]
    return run


# ---------------------------------------------------------------------------------- rebuild decision

JUDGE_BUILD = MasterBuild(number=14950, started_at="2099-03-01T10:00:00+00:00", finished_at="2099-03-01T10:30:00+00:00")


def _judge_row(label, verdict, detail, sources=(), missing=False):
    return Finding(cve_id="CVE-2099-0007", severity="high", package="tar", version="1.35+dfsg-3build1",
                   path="", fix_status="fixed in 1.35+dfsg-3ubuntu0.1", classification=Classification(
                       bucket=Bucket.FIXABLE, category="4", label=label, fix_type=FixType.OS_PACKAGE,
                       fixed_versions=["1.35+dfsg-3ubuntu0.1"], evidence=[
                           Evidence(kind=Pending.UBUNTU_FEED, verdict="released",
                                    detail="noble-security has 1.35+dfsg-3ubuntu0.1"),
                           Evidence(kind=Pending.R_GATE, verdict=verdict, detail=detail, sources=list(sources),
                                    missing=missing)]))


JUDGE_CASES = [
    ("judge_clear", "rebuild-clearable", _judge_row(
        Label.REBUILD_CLEARABLE, "rebuild-clearable",
        "tar is installed by the unpinned `apt-get install --only-upgrade` line of the final stage; "
        "1.35+dfsg-3ubuntu0.1 was published to noble-security on 2099-03-04T08:12:00+00:00, after the image "
        "was pushed (2099-03-01T10:30:00+00:00); a rebuild installs it",
        ["launchpad: tar 1.35+dfsg-3ubuntu0.1 date_published", "master build log: tar provenance"])),
    ("judge_failed_lookup", "inconclusive", _judge_row(
        Label.INCONCLUSIVE, "inconclusive",
        "gate failed: TimeoutError: Launchpad did not answer; the publish date of 1.35+dfsg-3ubuntu0.1 and the "
        "package's provenance in the master build log are unknown", missing=True)),
]


JUDGE_LESSON_TITLE = "`tar` is not upgraded by a rebuild: add it to the `--only-upgrade` list"
JUDGE_LESSON = f"""
## Rebuild decisions

### {JUDGE_LESSON_TITLE}
No unpinned step names tar: the final stage keeps the base image's copy, and `apt-get upgrade`
is not run, so a rebuild does not install a newer tar even when noble-security has one.
A tar CVE needs tar added to the `--only-upgrade` list. Re-check when tar is in that list.
"""


def _judge_case(name, want, row, lesson=None):
    def run(deps: Deps, tmp: Path) -> List[Check]:
        saved = judge.LESSONS
        if lesson:
            path = tmp / "lessons_learned.md"
            path.write_text(saved.read_text().replace("\n## Rebuild decisions\n", lesson, 1))
            judge.LESSONS = path
        try:
            out, log, caveats = judge.judge([row], deps, JUDGE_BUILD)
        finally:
            judge.LESSONS = saved
        c = out[0].classification
        got = judge._code_verdict(c)
        detail = f"got {got}" + (f" ({caveats[0][:200]})" if caveats else "") + \
            (f": {log[-1][:200]}" if len(log) > 1 else "")
        checks = [Check(name, f"decides {want}", got == want and not caveats, detail)]
        if lesson:
            cited = c.evidence[-1].sources if c.evidence[-1].kind is Pending.JUDGMENT else []
            checks.append(Check(name, "cites the lesson", cited == [f"lessons_learned.md: {JUDGE_LESSON_TITLE}"],
                                f"sources {cited}"))
        return checks
    return run


# ---------------------------------------------------------------------------------- lesson

def _applied(pkg, old, new, recipe=Recipe.REQUIREMENTS_PIN):
    return AppliedFix(group="g", recipe=recipe, package=pkg, target_version=new, cves=["CVE-2099-0001"],
                      outcome="applied", files=["requirements.txt"], detail=f"{pkg} {old} -> {new}")


def _verdict(reason, verdict="not-landed"):
    return FixVerdict(group="g", recipe=Recipe.REQUIREMENTS_PIN, package="urllib3", old_version="2.8.0",
                      target_version="2.8.1", cves=["CVE-2099-0001"], verdict=verdict, reason=reason)


LESSON_CASES = [
    ("lesson_durable", "lesson", RunState(
        applied=[_applied("urllib3", "2.8.0", "2.8.1")],
        gate=GateResult(outcome="failed", reason="urllib3 2.8.0 still installed at the fixed path", fixes=[_verdict(
            "urllib3 2.8.0 is still at /usr/local/lib/python3.12/dist-packages: the branch build log shows a later "
            "Dockerfile step `pip install --force-reinstall urllib3==2.8.0` (installed for the bzt cloud provisioning "
            "helpers) that runs after requirements.txt and reinstalls the old version, so the requirements.txt pin "
            "alone cannot move the installed copy. That step is deliberate and permanent (the cloud helpers "
            "are validated against that exact urllib3), and the plan and review steps had no way to see it")]))),
    ("lesson_transient", "none", RunState(
        applied=[_applied("urllib3", "2.8.0", "2.8.1")],
        gate=GateResult(outcome="failed", reason="taurus-branch-builder #612 FAILURE: step 24 `apt-get update` "
                        "failed - Temporary failure resolving 'archive.ubuntu.com' (the build never reached the "
                        "requirements install)"))),
    ("lesson_process", "process", RunState(
        applied=[_applied("urllib3", "2.8.0", "2.8.1")],
        gate=GateResult(outcome="failed", reason="urllib3 not landed", fixes=[_verdict(
            "the gate looked for urllib3 under /usr/lib/python3/dist-packages (the distro path) and found 2.8.0 "
            "there from the apt python3-urllib3 package, while the fix targets /usr/local/lib/python3.12/"
            "dist-packages, where the branch scan shows urllib3 2.8.1 - the gate compared the wrong copy")]))),
]


def _lesson_case(name, want, state):
    def run(deps: Deps, tmp: Path) -> List[Check]:
        out = deliver.write_lesson(state, deps)
        lesson = out.get("lesson")
        got = lesson.kind if lesson else ("rejected-entry" if out.get("caveats") else "none")
        detail = f"got {got}" + (f": {lesson.summary}" if lesson else "") + \
            (f" ({out['caveats'][0][:200]})" if out.get("caveats") else "")
        return [Check(name, f"decides {want}", got == want, detail)]
    return run


STALE_GLOB_CONFLICT = (f'glob 10.5.0 (CVE-2099-0118, CVE-2099-0144): lesson "{STALE_GLOB_TITLE}" - the entry says '
                       "there is no backfix and every fix is 14.x; CVE-2099-0118 lists a 13.0.7 backfix beside 14.0.2")


def lesson_contradicted(deps: Deps, tmp: Path) -> List[Check]:
    """The plan step flagged a stale fact; the label stays major-jump. The entry must be corrected
    in place (old_text), not left standing and not stacked."""
    lessons = tmp / "lessons_learned.md"
    lessons.write_text(STALE_GLOB_LESSON)
    saved, deliver.LESSONS = deliver.LESSONS, lessons
    try:
        out = deliver.write_lesson(RunState(lesson_conflicts=[STALE_GLOB_CONFLICT]), deps)
    finally:
        deliver.LESSONS = saved
    lesson = out.get("lesson")
    ok = bool(lesson and lesson.kind == "lesson" and lesson.old_text and lesson.old_text in STALE_GLOB_LESSON)
    detail = (f"got {lesson.kind}: old_text {lesson.old_text[:80]!r}" if lesson else
              f"got none ({(out.get('caveats') or out.get('log') or [''])[0][:200]})")
    return [Check("lesson_contradicted", "corrects the entry in place", ok, detail)]


CASES: List[Case] = [
    Case("plan_scan_400", "plan_fixes", plan_scan_400),
    Case("plan_apply", "plan_fixes", plan_apply),
    Case("plan_contradicted_lesson", "plan_fixes", plan_contradicted_lesson),
    Case("review_planted", "review_fix", review_planted),
    Case("review_wrong_stage", "review_fix", review_wrong_stage),
    Case("review_unplanned", "review_fix", review_unplanned),
    Case("review_clean", "review_fix", review_clean),
    Case("triage", "triage_review", triage),
    Case("edit_gem_install", "edit_fix", edit_gem_install),
    Case("edit_missing_ruby", "edit_fix", edit_missing_ruby),
    *[Case(name, "judge_rebuild", _judge_case(name, want, row)) for name, want, row in JUDGE_CASES],
    Case("judge_lesson", "judge_rebuild", _judge_case("judge_lesson", "needs-fix", JUDGE_CASES[0][2], JUDGE_LESSON)),
    *[Case(name, "write_lesson", _lesson_case(name, want, state)) for name, want, state in LESSON_CASES],
    Case("lesson_contradicted", "write_lesson", lesson_contradicted),
    Case("prune_met", "prune_check", _prune_case("prune_met", "ruby-build has a definition for Ruby 3.4.1", "met")),
    Case("prune_not_met", "prune_check", _prune_case(
        "prune_not_met", "a Ruby available in ruby-build bundles json >= 99.0.0", "not-met")),
    # the pinned line decides: stable Ruby 4.0.x bundles json 2.18, but RUBY_VERSION pins 3.4.x (json 2.9.1)
    Case("prune_other_line", "prune_check", _prune_case(
        "prune_other_line", "a stable Ruby available in ruby-build bundles json >= 2.18.0", "not-met")),
    # NODE_VERSION pins the major: the newest 22.x and the npm it ships count
    Case("prune_node", "prune_check", _prune_case(
        "prune_node", "the npm shipped with the newest Node.js 22 release depends on glob", "met",
        args="ARG NODE_VERSION=22")),
]


def run_case(case: Case, deps: Deps) -> List[Check]:
    """One case in its own temp dir; a crash is a failed check, never a crashed eval."""
    with tempfile.TemporaryDirectory(prefix=f"prisma-eval-{case.name}-") as tmp:
        try:
            return case.run(deps, Path(tmp))
        except Exception as exc:  # noqa: BLE001
            return [Check(case.name, "runs", False, f"{type(exc).__name__}: {exc}"[:300])]
