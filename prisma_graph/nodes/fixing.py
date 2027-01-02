"""Phase 4b/4c: the fix branch, applying the planned fixes, unit tests, coverage, local commit
(SKILL.md steps 7-11). Everything here is local; pushing is phase 5, behind the write guard.

The worktree is left in place when the unit tests fail, so it can be inspected; a CI pod is
wiped anyway.
"""
from __future__ import annotations

import os
import re
import tempfile
from dataclasses import dataclass, field
from datetime import date
from pathlib import Path
from typing import List, Optional, Tuple

from prisma_graph import compare
from prisma_graph.deps import Deps
from prisma_graph.evidence.npm import NpmRegistry, npm_name_from_path, tool_dir_of, tool_dir_overrides
from prisma_graph.evidence.runtimes import DOTNET_RELEASES, dotnet_sdk_version, sdk_tarball
from prisma_graph.fixes import appliers, gitops, targets
from prisma_graph.fixes.edit_agent import AgentTools, run_edit_agent
from prisma_graph.nodes.evidence import _err
from prisma_graph.nodes.plan import LESSONS, edit_target, pin_versions
from prisma_graph.state import AppliedFix, Label, Pending, PlannedFix, Recipe, RunState

AGENT_RECIPES = {Recipe.DOTNET_SDK_BUMP, Recipe.RUBY_VERSION_BUMP, Recipe.RUBY_GEM_INSTALL, Recipe.JARTOOL_BUMP}


# ---------------------------------------------------------------------------------- step 8

def prepare_branch(state: RunState, deps: Deps) -> dict:
    cfg = deps.config.fixes
    name = gitops.next_branch_name(deps.run, deps.repo_root, compare.prefix(cfg.branch_prefix, state.compare),
                                   deps.now().date())
    worktree = gitops.create_worktree(deps.run, deps.repo_root, name, cfg.base)
    return {"fix_branch": name, "worktree": str(worktree),
            "log": [f"prepare_branch: {name} at {worktree} (from {cfg.base}, local only)"]}


# ---------------------------------------------------------------------------------- steps 7 / 9

SEVERITY_RANK = {"critical": 0, "high": 1, "medium": 2, "low": 3, "negligible": 4}


def _severity(plan: PlannedFix, state: RunState) -> int:
    ranks = [SEVERITY_RANK.get(f.severity, 5) for f in state.findings if f.cve_id in plan.cves
             and f.package == plan.package]
    return min(ranks, default=5)


def apply_fixes(state: RunState, deps: Deps) -> dict:
    """Apply each planned fix (critical first, SKILL.md step 7). Before each fix every file it
    may touch is snapshotted; if the fix fails - an applier refuses, the edit agent blocks, a
    result check or the diff guard rejects it - those files are restored byte for byte, so a
    failed fix never leaves edits behind for a later commit (even in a file an earlier fix
    already changed)."""
    wt = Path(state.worktree)
    applied: List[AppliedFix] = []
    log, caveats = [], []
    tool_dirs = deps.config.evidence.npm_tool_dirs
    done = {}           # edit_target -> the AppliedFix of this run that made that edit
    for plan in sorted(state.fix_plan, key=lambda p: _severity(p, state)):
        before = set(gitops.changed_files(deps.run, wt))
        allowed = appliers.FILE_FOR[plan.recipe]
        snapshot = {f: (wt / f).read_bytes() for f in sorted(before | {allowed}) if (wt / f).exists()}
        package = "setuptools" if plan.recipe is Recipe.SETUPTOOLS_PIN else plan.package
        target = edit_target(plan.recipe, plan.package, plan.path, tool_dirs)
        fix = dict(group=plan.group, recipe=plan.recipe, package=package, target_version=plan.target_version,
                   cves=plan.cves, groups=plan.keys)
        try:
            files, detail, extra = _apply_one(plan, state, deps, wt)
            violations = gitops.guard_diff(deps.run, wt, [allowed] + sorted(before), deps.config.fixes.diff_budget_lines)
            if violations:
                raise appliers.ApplyError("diff guard: " + "; ".join(violations))
            applied.append(AppliedFix(**fix, outcome="applied", files=files, detail=detail))
            done.setdefault(target, applied[-1])
            log.append(f"apply_fixes: {package} -> {plan.target_version}: {detail}")
            caveats += extra
        except appliers.AlreadySet as exc:
            _restore(deps, wt, snapshot, before)
            earlier = done.get(target)
            # on master before this run, or an earlier fix with the same edit_target that did not add this
            # plan's binaries / key / value: not applied (its old version stays)
            refusal = exc if earlier is None else _set_on_master(plan, state, deps, wt)
            if refusal:
                applied.append(AppliedFix(**fix, outcome="failed", detail=_err(refusal)))
                log.append(f"apply_fixes: {package} NOT applied - {_err(refusal)}")
                continue
            # an earlier fix of this run already made this edit: the same edit, so applied
            detail = f"the same edit as an earlier fix of this run ({earlier.detail})"
            applied.append(AppliedFix(**fix, outcome="applied", files=earlier.files, detail=detail))
            log.append(f"apply_fixes: {package} -> {plan.target_version}: {detail}")
        except Exception as exc:  # noqa: BLE001 - one fix failing must not sink the others
            _restore(deps, wt, snapshot, before)
            applied.append(AppliedFix(**fix, outcome="failed", detail=_err(exc)))
            log.append(f"apply_fixes: {package} NOT applied - {_err(exc)}")
    findings = _mark(state, _by_key(a for a in applied if a.outcome == "failed"), Label.INCONCLUSIVE,
                     "fix could not be applied: ")
    update = {"applied": applied, "findings": findings, "log": log, "caveats": caveats}
    if not any(a.outcome == "applied" for a in applied):
        # nothing to commit: drop the empty branch so local reruns do not pile up -N suffixes
        gitops.remove_worktree(deps.run, deps.repo_root, wt, delete_branch=state.fix_branch)
        update.update({"worktree": None, "fix_branch": None})
        log.append(f"apply_fixes: nothing applied; removed the empty branch {state.fix_branch}")
    return update


def _by_key(fixes) -> dict:
    """{plan group: AppliedFix} for every group each fix covers."""
    return {k: a for a in fixes for k in a.keys}


def _restore(deps: Deps, wt: Path, snapshot: dict, before: set) -> None:
    """Back to exactly the pre-fix content: snapshotted files rewritten, anything else the fix
    changed reverted to HEAD, files it created removed."""
    for rel, data in snapshot.items():
        (wt / rel).write_bytes(data)
    tracked = set(gitops.git(deps.run, wt, "ls-files").split())
    for rel in set(gitops.changed_files(deps.run, wt)) - before - set(snapshot):
        if rel in tracked:
            gitops.git(deps.run, wt, "checkout", "--", rel, check=False)
        elif (wt / rel).exists():
            (wt / rel).unlink()


def _set_on_master(plan: PlannedFix, state: RunState, deps: Deps, wt: Path):
    """The applier's refusal (AlreadySet) when this plan is applied to master's files (the worktree's
    HEAD), or False when it would edit them: then an earlier fix of this run made this plan's edit.
    Unknown (the probe failed some other way) counts as on master: never a false applied."""
    with tempfile.TemporaryDirectory() as tmp:
        base = Path(tmp)
        for rel in {appliers.FILE_FOR[plan.recipe], "Dockerfile"}:
            (base / rel).parent.mkdir(parents=True, exist_ok=True)
            (base / rel).write_text(gitops.git(deps.run, wt, "show", f"HEAD:{rel}", check=False))
        try:
            _apply_one(plan, state, deps, base, probe=True)
        except appliers.AlreadySet as exc:
            return exc
        except Exception as exc:  # noqa: BLE001
            return appliers.AlreadySet(f"could not tell whether master already has this edit ({_err(exc)})")
    return False


def _apply_one(plan: PlannedFix, state: RunState, deps: Deps, wt: Path,
               probe: bool = False) -> Tuple[List[str], str, List[str]]:
    """`probe`: only the edit, no follow-up checks (a dry application to master's files)."""
    r = plan.recipe
    if r in (Recipe.REQUIREMENTS_PIN, Recipe.SETUPTOOLS_PIN):
        package = "setuptools" if r is Recipe.SETUPTOOLS_PIN else plan.package
        files, detail = appliers.requirements_pin(wt, package, plan.target_version, plan.cves)
        return files, detail, _unverified_pin(detail, package)
    if r is Recipe.PIP_CONSTRAINT:
        files, detail = appliers.pip_constraint(wt, plan.package, plan.target_version, plan.cves)
        return files, detail, _unverified_pin(detail, plan.package)
    if r is Recipe.NPM_DIRECT_BUMP:
        return (*appliers.npm_direct_bump(wt, plan.package, plan.target_version), [])
    if r is Recipe.NPM_OVERRIDE:
        tool_dir = tool_dir_of(plan.path, deps.config.evidence.npm_tool_dirs)
        _, guard = tool_dir_overrides((wt / "Dockerfile").read_text(), tool_dir or "")
        current = NpmRegistry(deps.web).dist_tag(guard[0]) if guard else None
        name = npm_name_from_path(plan.path) or plan.package
        pinners = list({(p.package, p.version, p.spec): p for f in _os_rows(plan, state)
                        for p in f.classification.pinners}.values())
        files, detail = appliers.npm_override(wt, tool_dir, name, plan.target_version, current,
                                              sorted(pinners, key=lambda p: (p.package, p.version)), plan.cves)
        return files, detail, ([] if pinners else [
            f"the {name} override's removal marker could not name the packages that require {name} "
            f"({appliers.PINNERS_NOT_VERIFIED}): list them from the resolved tree before removing it"])
    if r is Recipe.OS_PIN_BUMP:
        rows = _os_rows(plan, state)
        pinned = sorted({b for f in rows for b in f.classification.pins})
        if not pinned:
            raise appliers.ApplyError(_no_binaries(plan, rows, "pinned binary names"))
        confirmed = pin_versions(rows)
        if plan.target_version not in confirmed:
            raise appliers.ApplyError(f"pin target {plan.target_version} is not a version the OS gate confirmed in a "
                                      f"noble pocket ({', '.join(confirmed) or 'none'})")
        return (*appliers.os_pin_bump(wt, pinned, plan.target_version), [])
    if r is Recipe.OS_ONLY_UPGRADE:
        all_rows = _os_rows(plan, state)
        rows = [f for f in all_rows if f.classification.binaries]
        binaries = sorted({b for f in rows for b in f.classification.binaries})
        if not binaries:
            raise appliers.ApplyError(_no_binaries(plan, all_rows, "binary package names"))
        # the comment records the evidence's fixed version, not the model's answer
        fixed = next((v for f in rows for v in f.classification.fixed_versions if "esm" not in v), plan.target_version)
        files, detail, names = appliers.os_only_upgrade(wt, binaries, plan.package, plan.cves, fixed)
        if probe:
            return files, detail, []
        try:
            dead = appliers.dead_names(deps.run, names)
        except appliers.ApplyError as exc:
            return files, detail, [f"--only-upgrade dead-name sweep did not run: {exc}"]
        return files, detail, ([f"--only-upgrade block has dead names (apt cannot resolve them): {', '.join(dead)}"]
                               if dead else [])
    if r in AGENT_RECIPES:
        versions = {p.version for p in plan.parts()}
        fixed = sorted({v for f in state.findings if f.classification and f.package == plan.package
                        and f.version in versions for v in f.classification.fixed_versions})
        return _agent(plan, deps, wt, fixed)
    raise appliers.ApplyError(f"no applier for {r.value}")


def _unverified_pin(detail: str, package: str) -> List[str]:
    """A new transitive pin's marker cannot name what requires the package: say so in the report."""
    if not detail.endswith(appliers.NEW_PIN):
        return []
    return [f"new transitive pin on {package}: its removal marker cannot name the packages that require it "
            f"({appliers.PINNERS_NOT_VERIFIED}); check them before removing the pin"]


def _os_rows(plan: PlannedFix, state: RunState):
    """The rows the plan covers (its groups' CVEs at their versions), not every row of the source:
    another CVE's rebuild-clearable row records binaries too."""
    parts = {(p.version, p.path, c) for p in plan.parts() for c in p.cves}
    return [f for f in state.findings if f.classification and f.package == plan.package
            and (f.version, f.path, f.cve_id) in parts]


def _no_binaries(plan: PlannedFix, rows, what: str) -> str:
    """Why an OS fix has nothing to edit: which verdict left the source's binaries unresolved."""
    last = [f.classification.evidence[-1] for f in rows if f.classification.evidence]
    gate = next((e for f in rows for e in reversed(f.classification.evidence) if e.kind is Pending.R_GATE), None)
    why = f"the OS gate said '{gate.verdict}: {gate.detail[:160]}'" if gate else "the OS gate never checked it"
    judged = [e for e in last if e.kind is Pending.JUDGMENT and e.verdict == "needs-fix"]
    by = "; judge_rebuild then moved it to needs-fix without them" if judged else ""
    return (f"no {what} recorded for {plan.package} {', '.join(sorted({p.version for p in plan.parts()}))} "
            f"(OS gate evidence): {why}{by}")


# lines a recipe may change (added or removed); anything else in the diff fails the fix
# (whole-line shapes, not keywords: a keyword such as `rbenv` or `deps.json` would also admit an
# `rm` of a default gemspec or a new .deps.json sed; gitops.appeasement refuses those on any path)
# `# remove when ...`, or the code appliers' / review_fix's `# remove "<pkg>" when ...`; its `#   ` continuation
# lines are admitted only under such a head (_marker_continuations), never any `#   ` comment
MARKER = r'^\s*# remove (?:"[^"]+" )?when\b'
MARKER_CONT = re.compile(r"^\s*#   \S")
AND = r"(\s*&&\s*\\)?\s*$"
# the SDK RUN's runtime assertion message lists the CVE ids the ASP.NET floor closes
ASPNET_ERROR = (r'^\s*\{ echo "ERROR: ASP\.NET Core runtime \$\{ASPNET\} < \$\{DOTNET_ASPNET_MIN\} '
                r'\((?:CVE-\d{4}-\d+|GHSA-[\w-]+)(?: / (?:CVE-\d{4}-\d+|GHSA-[\w-]+))* not fixed\)" >&2; exit 1; \}' + AND)
CHANGE_PATTERNS = {
    Recipe.DOTNET_SDK_BUMP: r"^\s*ARG DOTNET_(SDK_VERSION|ASPNET_MIN)=\S+\s*$|^\s*DOTNET_SHA512=\"[0-9a-fA-F]+\"" + AND
                            + "|" + ASPNET_ERROR + "|" + MARKER,
    Recipe.RUBY_VERSION_BUMP: r"^\s*ARG RUBY_VERSION=\S+\s*$|^\s*gem install [\w.-]+ -v \S+ --no-document" + AND
                              + r"|^\s*rbenv rehash" + AND + r"|^\s*want = \{.*\};\s*\\\s*$|Gem\.loaded_specs|^\s*&&\s*\\?\s*$|"
                              + r'^\s*ruby_min = "[\d.]+";\s*\\\s*$|' + MARKER,
    Recipe.RUBY_GEM_INSTALL: r"^\s*gem install [\w.-]+ -v \S+ --no-document" + AND + r"|^\s*rbenv rehash" + AND
                             + r"|^\s*want = \{.*\};\s*\\\s*$|Gem\.loaded_specs|^\s*&&\s*\\?\s*$|" + MARKER,
    Recipe.JARTOOL_BUMP: r"VERSION|REMOTE_PATH",
}


CVE_ID = re.compile(r"\b(?:CVE-\d{4}-\d+|GHSA-[\w-]+)")
CVE_COMMENT = re.compile(r"^\s*#.*\b(CVE-\d{4}-\d+|GHSA-[\w-]+)")


def _agent(plan: PlannedFix, deps: Deps, wt: Path, fixed: List[str] = ()) -> Tuple[List[str], str, List[str]]:
    allowed = appliers.FILE_FOR[plan.recipe]
    goal = {Recipe.DOTNET_SDK_BUMP: f"bump the .NET SDK (ARG DOTNET_SDK_VERSION, ARG DOTNET_ASPNET_MIN, DOTNET_SHA512) "
                                    f"to {plan.target_version}, so {plan.package} {plan.version} is fixed "
                                    f"({', '.join(plan.cves)})",
            Recipe.RUBY_VERSION_BUMP: f"bump ARG RUBY_VERSION to {plan.target_version}, which bundles a fixed "
                                      f"{plan.package} ({', '.join(plan.cves)}); remove a gem install it makes "
                                      f"redundant but keep the gem's `want` entry at the bundled version",
            Recipe.RUBY_GEM_INSTALL: f"install {plan.package} {plan.target_version} in the runtimes-stage gem RUN "
                                     f"and add it to the runtime assertion's want list ({', '.join(plan.cves)})",
            Recipe.JARTOOL_BUMP: f"bump the JarTool for {plan.package} to {plan.target_version} "
                                 f"({', '.join(plan.cves)}); change only its VERSION / REMOTE_PATH, nothing else "
                                 f"(lessons_learned.md: org.json's TOOL_FILE/VERSION is not changed in a CVE bump)"}[plan.recipe]
    facts, expect = _facts(plan, deps, list(fixed))
    fetch = lambda url: (deps.web.get_bytes(url, ok_404=True, authenticated=False) or b"404 Not Found").decode(
        "utf-8", "replace")
    tools = AgentTools(wt, allowed, fetch)
    outcome, text, turns = run_edit_agent(deps.llm("edit_fix"), goal, allowed, facts, LESSONS.read_text(), tools,
                                          deps.config.fixes.edit_agent_max_turns)
    if outcome != "done" or not tools.edits:
        raise appliers.ApplyError(f"edit agent {outcome} after {turns} turns: {text}")
    _check_agent_result(plan, deps, wt, allowed, expect)
    return [allowed], f"edit agent ({turns} turns): {text}", []


def _marker_continuations(text: str) -> set:
    """The `#   ` continuation lines of every removal marker head in `text`."""
    out, head = set(), False
    for line in text.splitlines():
        if re.match(MARKER, line):
            head = True
        elif head and MARKER_CONT.match(line):
            out.add(line)
        else:
            head = False
    return out


def _check_agent_result(plan: PlannedFix, deps: Deps, wt: Path, allowed: str, expect: List[str]) -> None:
    """The agent never declares success: code checks the values the recipe must produce, and
    that every changed line belongs to the recipe (no unrelated deletions)."""
    text = (wt / allowed).read_text()
    missing = [e for e in expect if e not in text]
    if missing:
        raise appliers.ApplyError(f"edit agent result check: {allowed} does not contain {missing}")
    pattern = re.compile(CHANGE_PATTERNS[plan.recipe])
    changed = gitops.changed_lines(deps.run, wt, allowed)
    diff = [sign + text for sign, text, _ in changed]
    # an SDK bump may delete a dead .deps.json sed or move its target (SKILL.md .NET step 3); the
    # appeasement check refuses any added line there that is more than a version change
    sed = {sign + text for sign, text, inst in changed
           if plan.recipe is Recipe.DOTNET_SDK_BUMP and gitops.DEPS_JSON.search(inst) and gitops.WRITES.search(inst)}
    appeased = gitops.appeasement(changed) if Path(allowed).name.startswith("Dockerfile") else []
    if appeased:
        raise appliers.ApplyError("edit agent result check: " + "; ".join(appeased[:3]))
    # a comment line that records CVE ids is the Dockerfile's own convention (the per-gem / per-SDK
    # CVE notes) and changes nothing that runs: it may be added or extended, but every id on a
    # removed note must still be on an added one
    added_ids = {i for l in diff if l[0] == "+" and CVE_COMMENT.match(l[1:]) for i in CVE_ID.findall(l)}
    def note_ok(l: str) -> bool:
        if not CVE_COMMENT.match(l[1:]):
            return False
        return l[0] == "+" or set(CVE_ID.findall(l)) <= added_ids
    cont = ({"+" + l for l in _marker_continuations(text)}
            | {"-" + l for l in _marker_continuations(gitops.git(deps.run, wt, "show", f"HEAD:{allowed}", check=False))})
    stray = [l[1:].strip()[:80] for l in diff
             if not pattern.search(l[1:]) and not note_ok(l) and l not in sed and l not in cont]
    if stray:
        raise appliers.ApplyError(f"edit agent changed lines outside the recipe: {stray[:3]}")


def _facts(plan: PlannedFix, deps: Deps, fixed: List[str] = ()) -> Tuple[str, List[str]]:
    """Data the agent should not have to guess, and the values its result must contain. The
    target is checked to exist first (fixes/targets.py): the agent never writes a version the
    run could not confirm."""
    t = plan.target_version
    try:
        if plan.recipe is Recipe.RUBY_VERSION_BUMP:
            bundled = targets.check_ruby_version(deps.web, t, plan.package, fixed)
            return (f"ruby-build has Ruby {t}; it bundles {plan.package} {bundled}",
                    [f"ARG RUBY_VERSION={t}"])
        if plan.recipe is Recipe.RUBY_GEM_INSTALL:
            targets.check_gem_version(deps.web, plan.package, t)
            return f"rubygems.org publishes {plan.package} {t}", [t]
        if plan.recipe is Recipe.JARTOOL_BUMP:
            targets.check_jar_version(deps.web, deps.read_repo_file("bzt/modules/java/tools.py"), plan.path, t)
            return f"Maven Central has version {t} of the jar at {plan.path}", [t]
    except targets.TargetMissing as exc:
        raise appliers.ApplyError(f"target check: {exc}") from exc
    current = dotnet_sdk_version(deps.read_repo_file("Dockerfile"))
    doc = deps.web.get_json(DOTNET_RELEASES.format(channel=".".join(current.split(".")[:2])))
    latest = doc["releases"][0]
    if latest["sdk"]["version"] != plan.target_version:
        raise appliers.ApplyError(f".NET bumps go to the channel's latest release (SKILL.md): SDK "
                                  f"{latest['sdk']['version']}, not {plan.target_version}")
    url, sdk = sdk_tarball(latest)
    sha = next(f["hash"] for f in latest["sdk"]["files"] if f["url"] == url)
    runtime = latest["aspnetcore-runtime"]["version"]
    facts = (f"current SDK {current}; target release {latest['release-version']}: SDK {sdk}, ASP.NET Core runtime "
             f"{runtime}, linux-x64 tarball {url}, sha512 {sha}")
    return facts, [f"ARG DOTNET_SDK_VERSION={sdk}", sha, runtime]


def _mark(state: RunState, failed: dict, label: Label, prefix: str):
    out = []
    for f in state.findings:
        c = f.classification
        key = f"{c.fix_type.value}|{f.package}|{f.version}|{f.path}" if c and c.fix_type else None
        if key in failed:
            f = f.model_copy(update={"classification": c.model_copy(update={
                "label": label, "note": f"{c.note}; {prefix}{failed[key].detail}".lstrip("; ")})})
        out.append(f)
    return out


# ---------------------------------------------------------------------------------- step 10

def _run(deps: Deps, cmd: List[str], cwd: Path) -> Tuple[int, str]:
    proc = deps.run(cmd, cwd=str(cwd), capture_output=True, text=True, timeout=deps.config.fixes.test_timeout_s,
                    check=False)
    return proc.returncode, (proc.stdout or "") + (proc.stderr or "")


def _run_tidy(deps: Deps, cmd: List[str], cwd: Path) -> Tuple[int, str]:
    """_run, then undo what the run itself wrote into the worktree (the unit tests modify files
    under tests/resources and leave new ones): only the fix's own edits stay."""
    before = gitops.changed_files(deps.run, cwd)
    try:
        return _run(deps, cmd, cwd)
    finally:
        try:
            gitops.undo_new_changes(deps.run, cwd, before)
        except gitops.GitError:
            pass            # the run's result (or its timeout) wins; the diff guard still checks the tree


# a failure header is the line right after unittest's "=====" separator (a test's own log line
# starting with "ERROR: " is not one)
_FAILED_TEST = re.compile(r"^={20,}\r?\n(?:ERROR|FAIL): (.+?)\s*$", re.MULTILINE)
_RAN = re.compile(r"^Ran \d+ tests? in ", re.MULTILINE)


@dataclass
class TestRun:
    __test__ = False          # not a pytest test class
    ok: bool
    tail: str
    new: List[str] = field(default_factory=list)          # fail on the branch, pass on the base
    preexisting: List[str] = field(default_factory=list)  # fail on the base too: not the fix's doing
    why: str = ""


def failing_tests(out: str) -> Optional[set]:
    """The failing test ids of a unittest / nose2 run, or None when the run did not finish
    (no "Ran N tests" line), so there is no list to trust."""
    return set(_FAILED_TEST.findall(out)) if _RAN.search(out) else None


def run_unit_tests(deps: Deps, wt: Path) -> TestRun:
    """SKILL.md step 10: a failure rejects the fix only if the fix caused it, "not a pre-existing
    flake". A red run is compared with the same suite on the base, in the same environment: only
    tests that fail on the branch and pass on the base count. Anything unreadable rejects."""
    cfg = deps.config.fixes
    code, out = _run_tidy(deps, cfg.test_command, wt)
    tail = " | ".join(l for l in out.strip().splitlines()[-3:])
    if code == 0:
        return TestRun(True, tail)
    branch = failing_tests(out)
    if branch is None:
        return TestRun(False, tail, why="the test run did not complete")
    if not branch:
        return TestRun(False, tail, why="the tests failed but no failing test could be read")
    # the fork point, not today's base: a later base commit must neither hide nor add failures
    fork = gitops.git(deps.run, wt, "merge-base", "HEAD", cfg.base).strip()
    base_wt = deps.repo_root / ".worktrees" / f"tests-base-{wt.name}"
    gitops.clear_stale_worktree(deps.run, deps.repo_root, base_wt)
    gitops.git(deps.run, deps.repo_root, "worktree", "add", "--detach", str(base_wt), fork)
    try:
        _, base_out = _run(deps, cfg.test_command, base_wt)
    finally:
        gitops.git(deps.run, deps.repo_root, "worktree", "remove", "--force", str(base_wt), check=False)
    base = failing_tests(base_out)
    if base is None:
        return TestRun(False, tail, why=f"the tests failed and the base run to compare with did not complete")
    new, old = sorted(branch - base), sorted(branch & base)
    return TestRun(not new, tail, new=new, preexisting=old,
                   why=f"{len(new)} test(s) fail only with the fix: {', '.join(new[:5])}" if new else "")


def unit_tests(state: RunState, deps: Deps) -> dict:
    result = run_unit_tests(deps, Path(state.worktree))
    tail = result.tail
    if result.ok:
        if not result.preexisting:
            return {"tests_passed": True, "log": [f"unit_tests: passed ({tail})"]}
        msg = (f"{len(result.preexisting)} unit test(s) also fail on {deps.config.fixes.base} in this environment, "
               f"so they are not the fix's doing (e.g. {', '.join(result.preexisting[:3])})")
        return {"tests_passed": True, "caveats": [msg],
                "log": [f"unit_tests: passed - no test fails only with the fix; {msg}"]}
    tail = f"{result.why}; {tail}"
    applied = _by_key(a for a in state.applied if a.outcome == "applied")
    findings = _mark(state, applied, Label.NOT_LANDED, "rejected by the unit tests: ")
    if os.environ.get("BUILD_URL"):     # SKILL.md step 10: a CI workspace is wiped, do not claim it was kept
        where = "the worktree could not be preserved for investigation (CI run)"
    else:
        where = f"the worktree is left at {state.worktree} on branch {state.fix_branch} for inspection"
    note = f"unit tests failed - not committed; {where} ({tail[-300:]})"
    return {"tests_passed": False, "unit_test_reject": True, "findings": findings, "stop_reason": note,
            "log": [f"unit_tests: FAILED - {tail[-300:]}"]}


_TOTAL = re.compile(r"^TOTAL\s+.*?(\d+(?:\.\d+)?)%\s*$", re.MULTILINE)


def coverage_gate(state: RunState, deps: Deps) -> dict:
    """SKILL.md step 10: any net coverage drop over bzt/ fails `codecov/project`; detect it
    locally. Only when a bzt/**/*.py file changed (CI measures --source=bzt)."""
    changed = sorted({f for a in state.applied if a.outcome == "applied" for f in a.files})
    if not touches_bzt_python(changed):
        return {"coverage": "skipped (no bzt/**/*.py changed)", "log": ["coverage_gate: skipped, no bzt/*.py changed"]}
    results, invalid = compare_coverage(deps, Path(state.worktree))
    if invalid:
        return {"coverage": f"INVALID ({invalid})", "caveats": [f"coverage gate invalid: {invalid}"],
                "log": [f"coverage_gate: invalid - {invalid}"]}
    text = f"base {results['base']}% -> branch {results['branch']}%"
    if results["branch"] < results["base"]:
        applied = _by_key(a for a in state.applied if a.outcome == "applied")
        return {"coverage": text, "findings": _mark(state, applied, Label.NOT_LANDED, f"coverage gate ({text}): "),
                "stop_reason": f"coverage drops ({text}): codecov/project would block the PR; "
                "add or extend a unit test before pushing", "log": [f"coverage_gate: DROP {text}"]}
    return {"coverage": text, "log": [f"coverage_gate: ok {text}"]}


def touches_bzt_python(files) -> bool:
    return any(f.startswith("bzt/") and f.endswith(".py") for f in files)


def compare_coverage(deps: Deps, wt: Path):
    """({'branch': pct, 'base': pct}, None) or ({}, why the comparison is invalid)."""
    cfg = deps.config.fixes
    base = deps.repo_root / ".worktrees" / "coverage-base"
    gitops.clear_stale_worktree(deps.run, deps.repo_root, base)
    gitops.git(deps.run, deps.repo_root, "worktree", "add", "--detach", str(base), cfg.base)
    try:
        results = {}
        for name, where in (("branch", wt), ("base", base)):
            _run_tidy(deps, cfg.coverage_command, where)
            code, report = _run(deps, cfg.coverage_report, where)
            m = _TOTAL.search(report)
            files = [l.split()[0] for l in report.splitlines()[2:6] if l.strip() and not l.startswith(("-", "TOTAL"))]
            if not m or any(not f.startswith("bzt/") for f in files):
                return {}, f"the {name} report does not measure the worktree's bzt/"
            results[name] = float(m.group(1))
        return results, None
    finally:
        gitops.git(deps.run, deps.repo_root, "worktree", "remove", "--force", str(base), check=False)


# ---------------------------------------------------------------------------------- step 11

def commit_fix(state: RunState, deps: Deps) -> dict:
    landed = [a for a in state.applied if a.outcome == "applied"]
    files = sorted({f for a in landed for f in a.files})
    packages = ", ".join(sorted({a.package for a in landed}))
    cves = ", ".join(sorted({c for a in landed for c in a.cves}))
    message = f"Fix CVE vulnerabilities - {packages}\n\nAuto-fixed by prisma_graph.\nCVEs fixed: {cves}\n"
    sha = gitops.commit_with_message(deps.run, Path(state.worktree), files, message)
    return {"fix_commit": sha, "log": [f"commit_fix: {sha[:12]} on {state.fix_branch} (local, not pushed): {packages}"]}


# ---------------------------------------------------------------------------------- routing helpers

def has_plan(state: RunState) -> bool:
    return bool(state.fix_plan)


def any_applied(state: RunState) -> bool:
    return any(a.outcome == "applied" for a in state.applied)
