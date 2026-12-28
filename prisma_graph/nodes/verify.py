"""Phase 6: build the pushed fix branch into an image, scan it, and run the decision gate
(SKILL.md steps 14-15).

- trigger_branch_build / wait_branch_build: taurus-branch-builder with the skill's parameters
  (guarded: `jenkins_trigger`). Two steps, so the queue URL and the build number are in the
  checkpoint before the long wait: a resumed run waits for the same build, never triggers a
  second one. Only FAILURE is a failed fix; ABORTED / NOT_BUILT / UNSTABLE are inconclusive.
- branch_scan: the build console carries twistcli's full JSON result on its `=====DATA` line
  (same shape as the scan job's taurus.json): findings plus the package inventory WITH paths,
  checked against the scanned image tag and reconciled with the console's `total -` line.
  The console is parsed once; a compact inventory is kept for the gate.
- decision_gate: the skill's per-package test (check 1: each fix's old version gone; check 2:
  no new CVE brought in by the edit), the aggregate reported only, and Y.

Path precision: the inventory gives every path of every (package, version). A fix that keeps
its install location (a requirements pin, an npm override) is verified at that path, so the
`bzt -install-tools` second copy does not mask it. A fix that MOVES the install root (a .NET
SDK or Ruby version bump, a JarTool version) is verified anywhere under that root: the old
version re-appearing under the new SDK / Ruby directory means the fix did not land.
"""
from __future__ import annotations

import json
import re
from collections import Counter
from pathlib import Path
from typing import Dict, List, Optional, Set, Tuple

from prisma_graph import classify
from prisma_graph.clients import is_transient
from prisma_graph.deps import Deps
from prisma_graph.evidence import dpkg, versions
from prisma_graph.evidence.npm import tool_dir_of
from prisma_graph.evidence.pypi_osv import matching, osv_vulns
from prisma_graph.evidence.ubuntu import FEED
from prisma_graph.fixes import gitops
from prisma_graph.scanparse import parse_json
from prisma_graph.state import (AppliedFix, BranchBuild, Bucket, Evidence, Finding, FixType, FixVerdict, GateResult,
                                Label, NewCve, Pending, PlannedFix, Recipe, RunState)

DATA = "=====DATA"
TOTAL = re.compile(r"Vulnerabilities found for image (\S+): total - (\d+)")
# the line the runtime assertion PRINTS (BuildKit prefixes it with "#<step> <seconds> "); the
# echoed RUN source and the DATA history also contain the words and must not count
RUBY_OK = re.compile(r"^(?:#\d+ [\d.]+ )?Ruby CVE check OK: (.*)$", re.MULTILINE)
SEVERITIES = ("critical", "high", "medium", "low", "negligible", "unassigned")

# recipes that move the install root: verify the old version anywhere under it
ROOT_OF = {Recipe.DOTNET_SDK_BUMP: "/usr/share/dotnet/", Recipe.RUBY_VERSION_BUMP: "/usr/local/rbenv/",
           Recipe.JARTOOL_BUMP: "/root/.bzt/selenium-taurus/"}
FAILED_FIX_RESULTS = {"FAILURE"}            # SKILL.md step 14: the build or integration broke


def _key(name: str, version: str) -> str:
    return f"{name}\x00{version}"


# ---------------------------------------------------------------------------------- step 14

def trigger_branch_build(state: RunState, deps: Deps) -> dict:
    job = deps.config.jenkins.branch_builder_job
    params = {"branch_name": state.fix_branch, **deps.config.verify.build_params}
    queue_url = deps.jenkins.trigger(job, params)                            # guarded inside the client
    return {"branch_build": BranchBuild(queue_url=queue_url),
            "log": [f"trigger_branch_build: queued {job} for {state.fix_branch} ({queue_url})"]}


def wait_branch_build(state: RunState, deps: Deps) -> dict:
    cfg, job = deps.config, deps.config.jenkins.branch_builder_job
    build = state.branch_build.model_copy()
    budget, waited = cfg.verify.build_timeout_s, 0          # one budget for the queue and the build

    def poll(fetch):
        nonlocal waited
        errors = 0
        while True:
            try:
                return fetch()
            except Exception as exc:  # noqa: BLE001
                errors += 1
                if not is_transient(exc) or errors >= 10:
                    raise
                deps.sleep(cfg.verify.build_poll_s)
                waited += cfg.verify.build_poll_s

    while build.number is None:
        item = poll(lambda: deps.jenkins.queue_item(build.queue_url))
        if item.get("cancelled"):
            return {"branch_build": build, "stop_reason": f"{job} build of {state.fix_branch} was cancelled in the queue"}
        build.number = (item.get("executable") or {}).get("number")
        if build.number is None:
            if waited >= budget:
                return {"branch_build": build, "stop_reason": f"{job} build of {state.fix_branch} never left the queue"}
            deps.sleep(cfg.polling.queue_interval_s)
            waited += cfg.polling.queue_interval_s
    build.console_url = deps.jenkins.console_url(job, build.number)
    build.image = f"{cfg.verify.image_repo}:{state.fix_branch.lower()}-{build.number}"
    while True:
        info = poll(lambda: deps.jenkins.build(job, build.number, "number,result,building"))
        if not info.get("building"):
            build.result = info.get("result")
            break
        if waited >= budget:
            return {"branch_build": build, "stop_reason": f"{job} #{build.number} still building after {waited}s; "
                    f"it was not aborted - {build.console_url}"}
        deps.sleep(cfg.verify.build_poll_s)
        waited += cfg.verify.build_poll_s

    log = [f"wait_branch_build: {job} #{build.number} {build.result} ({build.image})"]
    if build.result == "SUCCESS":
        return {"branch_build": build, "log": log}
    if build.result in FAILED_FIX_RESULTS:
        # SKILL.md step 14: a fix that does not build is a failed fix; phase 7 records why
        gate = GateResult(outcome="failed", reason=f"the branch build #{build.number} ended {build.result} "
                          f"(the build or integration broke) - {build.console_url}")
        return {"branch_build": build, "gate": gate, "log": log, "stop_reason": gate.reason,
                "findings": _relabel(state, Label.NOT_LANDED, f"branch build #{build.number} {build.result}")}
    # aborted / not built / unstable: nothing was proven either way - no labels, no lesson
    gate = GateResult(outcome="inconclusive", reason=f"the branch build #{build.number} ended {build.result}: "
                      f"nothing was verified; re-run the branch build - {build.console_url}")
    return {"branch_build": build, "gate": gate, "log": log, "stop_reason": gate.reason}


# ---------------------------------------------------------------------------------- step 15: the scan

def parse_console(console: str, image: Optional[str] = None
                  ) -> Tuple[List[Finding], Optional[str], Dict[str, List[str]], Optional[int]]:
    """(findings, image id, inventory, console total) from a branch build console.

    Takes the `=====DATA` line whose JSON decodes and, when `image` is given, names that image
    (an echoed command line or a different image's result never counts); anything after the
    JSON on that line (timestamps, colour codes) is ignored."""
    decoder = json.JSONDecoder()
    chosen = None
    for line in console.splitlines():
        if DATA not in line:
            continue
        try:
            data, _ = decoder.raw_decode(line[line.index(DATA) + len(DATA):])
            info = data["results"][0]["entityInfo"]
        except (ValueError, KeyError, IndexError, TypeError):
            continue
        tag = info.get("repoTag") or {}
        scanned = f"{tag.get('registry')}/{tag.get('repo')}:{tag.get('tag')}" if tag else None
        if image is None or scanned is None or scanned == image:
            chosen = data
    if chosen is None:
        raise ValueError("the build console has no twistcli result for this image (=====DATA line); "
                         "was the scan enabled?")
    findings, image_id = parse_json(json.dumps(chosen))
    inventory: Dict[str, Set[str]] = {}
    for group in chosen["results"][0]["entityInfo"].get("packages", []):
        for pkg in group.get("pkgs", []):
            inventory.setdefault(_key(pkg.get("name"), pkg.get("version")), set()).add(pkg.get("path") or "")
    totals = [(m.group(1), int(m.group(2))) for m in TOTAL.finditer(console)]
    total = next((t for img, t in totals if image is None or img == image), None)
    return findings, image_id, {k: sorted(v) for k, v in inventory.items()}, total


def branch_scan(state: RunState, deps: Deps) -> dict:
    job, build = deps.config.jenkins.branch_builder_job, state.branch_build
    console = deps.jenkins.console_text(job, build.number)
    findings, image_id, inventory, total = parse_console(console, build.image)
    distinct = {(f.cve_id, f.package, f.version) for f in findings}
    caveats = []
    if total is not None and len(distinct) != total:
        caveats.append(f"branch scan: parsed {len(distinct)} vulnerabilities but the console says total - {total}")
    ruby = [m.group(1) for m in RUBY_OK.finditer(console)]
    # keep the evidence the gate needs, not the 3 MB console
    note = f"Ruby CVE check OK: {ruby[-1]}" if ruby else ""
    return {"branch_findings": [f.model_copy(update={"raw": {"packageType": f.raw.get("packageType")}}) for f in findings],
            "branch_inventory": inventory, "caveats": caveats, "ruby_check": note,
            "log": [f"branch_scan: #{build.number} {len(distinct)} vulnerabilities (console total {total}), "
                    f"image {image_id}" + (f"; {note}" if note else "")]}


# ---------------------------------------------------------------------------------- step 15: the gate

def _inventory_of(text: str) -> Dict[str, Set[str]]:
    out: Dict[str, Set[str]] = {}
    for group in json.loads(text)["results"][0]["entityInfo"].get("packages", []):
        for pkg in group.get("pkgs", []):
            out.setdefault(_key(pkg.get("name"), pkg.get("version")), set()).add(pkg.get("path") or "")
    return out


def _baseline_inventory(state: RunState, deps: Deps) -> Dict[str, Set[str]]:
    scan = state.scan
    text = deps.jenkins.artifact_text(deps.config.jenkins.scan_job, scan.build_number, f"{scan.artifact_stem}.json")
    if text is None:
        raise ValueError(f"baseline scan #{scan.build_number} has no {scan.artifact_stem}.json inventory")
    return _inventory_of(text)


def _trees(fix: AppliedFix, plan: PlannedFix, deps: Deps) -> Tuple[str, ...]:
    """Path prefixes whose packages this edit re-resolves (SKILL.md step 15)."""
    if fix.recipe in (Recipe.NPM_OVERRIDE, Recipe.NPM_DIRECT_BUMP):
        tool_dir = tool_dir_of(plan.path, deps.config.evidence.npm_tool_dirs)
        return (tool_dir + "/",) if tool_dir else ()
    if fix.recipe in (Recipe.REQUIREMENTS_PIN, Recipe.SETUPTOOLS_PIN):
        return ("/usr/local/lib/python3",)
    if fix.recipe is Recipe.PIP_CONSTRAINT:
        return ("/root/.bzt/python-packages/",)
    if fix.recipe in ROOT_OF:
        return (ROOT_OF[fix.recipe],)
    return ()


def _check_fix(fix: AppliedFix, plan: PlannedFix, inventory: Dict[str, List[str]], ruby_line: str) -> FixVerdict:
    base = dict(group=plan.group, recipe=fix.recipe, package=plan.package, old_version=plan.version,
                target_version=fix.target_version, cves=plan.cves)
    if fix.recipe is Recipe.RUBY_GEM_INSTALL:
        wanted = f"{plan.package}={fix.target_version}"
        if ruby_line and re.search(rf"(?:^|\s){re.escape(wanted)}(?:\s|$)", ruby_line):
            return FixVerdict(**base, verdict="runtime-patched",
                              reason=f"the build printed `{ruby_line}`; Prisma keeps reading the stale default gemspec")
        return FixVerdict(**base, verdict="not-landed",
                          reason=f"the build did not print `Ruby CVE check OK` with {wanted}")
    still = inventory.get(_key(plan.package, plan.version), [])
    root = ROOT_OF.get(fix.recipe)
    if root:
        hit = [p for p in still if p.startswith(root)]
        where = f"under {root}"
    else:
        hit = [p for p in still if p == plan.path] if plan.path else still
        where = f"at {plan.path or 'its path'}"
    if hit:
        return FixVerdict(**base, verdict="not-landed",
                          reason=f"{plan.package} {plan.version} is still installed {where}: {', '.join(hit[:3])}")
    return FixVerdict(**base, verdict="landed", reason=f"{plan.package} {plan.version} is gone {where}")


def decision_gate(state: RunState, deps: Deps) -> dict:
    inventory = state.branch_inventory
    base_inv = _baseline_inventory(state, deps)
    plans = {p.group: p for p in state.fix_plan}
    landed = [a for a in state.applied if a.outcome == "applied" and a.group in plans]
    gate = GateResult(outcome="inconclusive")
    ruby_line = state.ruby_check

    # check 1, for every copy an edit covers (a merged plan: one verdict per covered group)
    gate.fixes = [_check_fix(fix, part, inventory, ruby_line.removeprefix("Ruby CVE check OK: "))
                  for fix in landed for part in plans[fix.group].parts()]

    # check 2: CVEs not flagged on that package at baseline, brought in by this run's edits
    base_cves = {(f.cve_id, f.package) for f in state.findings}
    base_names = {k.split("\x00")[0] for k in base_inv}
    edited = {plans[f.group].package: f for f in landed}
    trees = [(t, f) for f in landed for t in _trees(f, plans[f.group], deps)]
    for f in {(x.cve_id, x.package, x.version): x for x in state.branch_findings}.values():
        if (f.cve_id, f.package) in base_cves:
            continue                    # flagged at baseline (an upgraded package re-reporting a no-fix CVE too)
        paths = inventory.get(_key(f.package, f.version), [])
        # unchanged: every copy of this exact (package, version) on the branch was already there
        unchanged = bool(paths) and set(paths) <= base_inv.get(_key(f.package, f.version), set())
        tree = next(((t, fx) for t, fx in trees for p in paths if p.startswith(t)), None)
        newly = f.package not in base_names
        if unchanged:
            cause, verdict = "unchanged package and paths: a feed update, not this run's edit", "moved"
        elif f.package in edited:
            cause, verdict = f"edited by this run ({edited[f.package].recipe.value})", "gate-failing"
        elif tree:
            cause, verdict = f"in the tree {tree[0]} that {tree[1].recipe.value} re-resolves", "gate-failing"
        elif newly:
            # SKILL.md step 15: a new package fails unless a cause other than this run's edit is named
            cause, verdict = "newly installed (not in the baseline inventory); no other cause named", "gate-failing"
        else:
            cause, verdict = "moved without an edit, outside every edited tree (rebuild re-resolution)", "moved"
        if verdict == "gate-failing":
            base_versions = [k.split("\x00")[1] for k in base_inv if k.split("\x00")[0] == f.package]
            # drift needs a baseline version the advisory also covers; a new package has none
            if base_versions and _baseline_also_affected(f, base_versions, deps):
                verdict, cause = "drift", cause + "; the advisory shows the baseline version was affected too"
        gate.new_cves.append(NewCve(cve=f.cve_id, package=f.package, version=f.version, paths=paths[:5],
                                    cause=cause, verdict=verdict))

    # aggregate, reported only
    base_sev = Counter(f.severity or "unassigned" for f in state.findings)
    branch_sev = Counter(f.severity or "unassigned" for f in state.branch_findings)
    gate.aggregate = (f"baseline {len(state.findings)} -> branch {len(state.branch_findings)} ["
                      + ", ".join(f"{s} {base_sev[s]}->{branch_sev[s]}" for s in SEVERITIES
                                  if base_sev[s] or branch_sev[s]) + "]")

    not_landed, failing = gate.of("not-landed"), gate.new("gate-failing")
    if not_landed or failing:
        gate.outcome = "failed"
        parts = [f"{v.package} {v.old_version}: {v.reason}" for v in not_landed]
        parts += [f"new {n.cve} on {n.package} {n.version} ({n.cause})" for n in failing]
        gate.reason = "; ".join(parts)
        update = {"stop_reason": f"decision gate failed: {gate.reason}"}
    elif gate.of("landed"):
        # one edit can cover several copies (one verdict each): count edits and distinct CVEs, not verdicts
        done = {v.group for v in gate.of("landed")}
        edits = sum(1 for fix in landed if done & set(plans[fix.group].keys))
        cves = len({cve for v in gate.of("landed") for cve in v.cves})
        gate.outcome = "passed"
        gate.reason = f"{edits} edit(s) verified, old version gone for {cves} CVE(s); no new CVE from the edits"
        update = {}
    elif gate.of("runtime-patched"):
        gate.outcome = "runtime-patch-only"
        gems = ", ".join(sorted({v.package for v in gate.of("runtime-patched")}))
        gate.reason = (f"runtime patch verified for {gems} on branch `{state.fix_branch}` (Ruby CVE check OK); no PR - "
                       "Prisma keeps reporting the stale default gemspec, a human decides whether to merge")
        update = {"no_pr_note": gate.reason}
    else:
        gate.outcome, gate.reason = "failed", "no applied fix to verify"
        update = {"stop_reason": "decision gate failed: no applied fix to verify"}
    first_edit, base_steps = _dockerfile_edit(state, deps)
    findings, settled, disproved = settle_rebuild(state, _mark(state, gate), gate, first_edit, base_steps)
    update.update({"gate": gate, "findings": findings, "disproved": disproved,
                   "log": [f"decision_gate: {gate.outcome} - {gate.reason}; {gate.aggregate}"] + settled})
    return update


def _rebuild_candidate(c) -> bool:
    """A row whose fix was left to the rebuild: rebuild-clearable, or the rebuild gate could not decide."""
    if c is None or c.bucket is not Bucket.FIXABLE or c.fixed:
        return False
    if c.label is Label.REBUILD_CLEARABLE:
        return True
    # the latest rebuild verdict decides: a model judgment overrides the gate's own
    rebuild = [e for e in c.evidence if e.kind in (Pending.R_GATE, Pending.JUDGMENT)]
    return c.label is Label.INCONCLUSIVE and bool(rebuild) and rebuild[-1].verdict == "inconclusive"


def _branch_row(state: RunState, f: Finding) -> Optional[Finding]:
    """The branch scan's row for this exact copy. Another copy of the same CVE and package (another
    tool's tree) says nothing about this one, so only a scan without paths falls back to any copy."""
    rows = [b for b in state.branch_findings if b.cve_id == f.cve_id and b.package == f.package]
    same = next((b for b in rows if b.path == f.path), None)
    if same is not None or any(b.path for b in rows):
        return same
    return rows[0] if rows else None


def _at_or_past_fix(f: Finding, installed: str, fixed: List[str]) -> Optional[bool]:
    """Is the installed version at or past the lowest fixed version? None when that cannot be told."""
    cmp = dpkg.compare if f.classification.fix_type is FixType.OS_PACKAGE else versions.compare
    try:
        results = [cmp(installed, v) for v in fixed]
    except Exception:  # noqa: BLE001
        return None
    if not results or any(r is None for r in results):
        return None
    return any(r >= 0 for r in results)      # several fixed versions are fixes on different release lines


def dockerfile_steps(dockerfile: str) -> List[Tuple[int, str]]:
    """(1-based start line, text) of every Dockerfile instruction, as Docker reads it: continuation
    lines joined, comment and blank lines dropped, whitespace collapsed."""
    out, start, parts = [], None, []
    for n, line in enumerate(dockerfile.splitlines(), 1):
        s = line.strip()
        if not s or s.startswith("#"):
            continue
        if start is None:
            start, parts = n, []
        more = s.endswith("\\")
        parts.append(s[:-1] if more else s)
        if not more:
            out.append((start, " ".join(" ".join(parts).split())))
            start = None
    if start is not None:
        out.append((start, " ".join(" ".join(parts).split())))
    return out


def first_rebuilt_line(old: str, new: str) -> Optional[int]:
    """The base Dockerfile line of the first instruction whose build cache this commit breaks (every
    instruction after it is rebuilt by the branch build); None when no instruction changed. Comment
    lines never break the cache. A global ARG (before the first FROM) breaks it only where a stage
    redeclares or a FROM uses that ARG."""
    def split(text):
        ins = dockerfile_steps(text)
        at = next((i for i, (_, t) in enumerate(ins) if t.upper().startswith("FROM ")), len(ins))
        return ins[:at], ins[at:]

    (g_old, r_old), (g_new, r_new) = split(old), split(new)
    # instructions only added after the last one: nothing of the base is rebuilt
    lines = [line for i, (line, text) in enumerate(r_old) if i >= len(r_new) or r_new[i][1] != text][:1]
    changed = {t for _, t in g_old} ^ {t for _, t in g_new}
    names = {m.group(1) for t in changed for m in [re.match(r"ARG\s+([A-Za-z_]\w*)", t)] if m}
    if any(not re.match(r"ARG\s", t) for t in changed):
        lines.append(r_old[0][0] if r_old else 1)      # a global line that is not an ARG: assume all rebuilt
    for name in names:
        use = re.compile(rf"^ARG {name}(=|$)|^FROM .*\$\{{?{name}\b")
        lines += [line for line, text in r_old if use.search(text)][:1]
    return min(lines) if lines else None


def _dockerfile_edit(state: RunState, deps: Deps) -> Tuple[Optional[int], List[Tuple[int, str]]]:
    """(first base Dockerfile line the fix commit rebuilds, the base Dockerfile's instructions), from
    the fix worktree. (None, []) when there is no Dockerfile edit or it cannot be read."""
    if not state.worktree:
        return None, []
    try:
        wt = Path(state.worktree)
        old = gitops.git(deps.run, wt, "show", "HEAD~1:Dockerfile")
        new = gitops.git(deps.run, wt, "show", "HEAD:Dockerfile")
    except Exception:  # noqa: BLE001 - unknown: settle_rebuild treats every row as maybe cached
        return None, []
    return first_rebuilt_line(old, new), dockerfile_steps(old)


def maybe_cached(c, first_edit: Optional[int], base_steps: List[Tuple[int, str]]) -> bool:
    """Could the branch build have reused a cached layer for the row's install step? Yes when the
    commit rebuilt nothing of the Dockerfile, or a step that installs the row is unknown or at or
    before the first rebuilt line."""
    if first_edit is None or not c.install_steps:
        return True
    for step in c.install_steps:
        text = " ".join(step.split())
        line = next((n for n, t in base_steps if t == text or (len(text) >= 40 and t.startswith(text))), None)
        if line is None or line <= first_edit:
            return True
    return False


def settle_rebuild(state: RunState, findings: List[Finding], gate: GateResult,
                   first_edit: Optional[int] = None, base_steps: Optional[List[Tuple[int, str]]] = None
                   ) -> Tuple[List[Finding], List[str], List[str]]:
    """The branch build IS a rebuild, so its scan settles every row left to the rebuild (SKILL.md
    step 15: R is only what a rebuild actually clears):
    - gone from the branch scan: rebuild-clearable. An inconclusive row is promoted only when the
      gate passed and this run did not edit that package (else its edit, not the rebuild, cleared it);
    - flagged at a version at or past the fix: the rebuild installed the fix but the scanner still
      flags it: not-landed, a suppression candidate (scanner_lag), never R;
    - flagged at the same version: inconclusive when the row's install step may come from a cached
      layer (taurus-branch-builder reuses cached layers while master builds --no-cache, so the old
      version is not proof either way, and never a disproved conclusion): no Dockerfile edit this run,
      or the step is unknown or at or before `first_edit` (the first base line the commit rebuilds).
      A step after it was rebuilt, and an exact apt pin forces that version on master too: there
      the same version is proof, not-landed;
    - flagged below the fix, or with an unknown fix version: not-landed, it needs a code change
      (or a human to check).
    Returns (findings, log lines, disproved): one line per package whose rebuild conclusion the scan
    disproved (it was rebuild-clearable or inconclusive and did not clear at a new version) -
    write_lesson's input."""
    build = state.branch_build.number if state.branch_build else None
    edited = {(a.package, part.path) for a in state.applied if a.outcome == "applied"
              for p in state.fix_plan if p.group == a.group for part in p.parts()}
    out, moved, disproved = [], {}, {}

    def relabel(f, c, why, label, **extra):
        moved.setdefault(why, set()).add(f.package)
        if label is Label.NOT_LANDED:
            judged = [e for e in c.evidence if e.kind is Pending.JUDGMENT]
            # the model's reason and the lesson it followed, so the lesson step can correct that entry
            how = f" (the model's call, not the evidence steps': {judged[-1].detail})" if judged else ""
            key = (f.package, f.version, c.label.value, how, extra["text"])
            disproved.setdefault(key, []).append(f.cve_id)
        return c.model_copy(update={"label": label, "note": f"{extra.pop('text')}; {c.note}".rstrip("; "), **extra})

    for f in findings:
        c = f.classification
        if build and _rebuild_candidate(c):
            b = _branch_row(state, f)
            where = f"branch build #{build}"
            if b is None:
                if c.label is Label.INCONCLUSIVE and gate.outcome == "passed" and (f.package, f.path) not in edited:
                    text = f"{where} rebuilt the image and the scan no longer flags it"
                    c = relabel(f, c, "now rebuild-clearable", Label.REBUILD_CLEARABLE, text=text, evidence=[
                        *c.evidence, Evidence(kind=Pending.R_GATE, verdict="rebuild-clearable", detail=text)])
            elif b.version == f.version and not c.pins and maybe_cached(c, first_edit, base_steps or []):
                # taurus-branch-builder reuses cached layers, master builds --no-cache: the same old version
                # on the branch proves neither way (vulnerability_history.md), so no lesson is drawn from it
                text = (f"{where} still installed {b.version}, but the branch build may have reused cached "
                        "layers (master builds --no-cache): not proof either way")
                c = relabel(f, c, "same version on the branch, maybe cached layers", Label.INCONCLUSIVE, text=text,
                            evidence=[*c.evidence, Evidence(kind=Pending.R_GATE, verdict="inconclusive", detail=text)])
            elif b.version == f.version:
                why = ("an exact apt pin installs that version on master too" if c.pins else
                       f"its install step comes after Dockerfile line {first_edit}, the first one the fix "
                       "edited, so the branch build ran it without cache")
                c = relabel(f, c, "same version on a rebuilt step", Label.NOT_LANDED,
                            text=f"{where} still installed {b.version}: {why}; a rebuild does not clear it")
            else:
                fixed = c.fixed_versions or classify.fixed_versions(b.fix_status)
                past = _at_or_past_fix(f, b.version, fixed)
                if past:
                    c = relabel(f, c, "installed but still flagged", Label.NOT_LANDED, scanner_lag=True,
                                text=f"{where} installed {b.version} (fixed in {', '.join(fixed)}), but the scanner "
                                     "still flags it: a rebuild does not clear it (suppression candidate)")
                elif past is None:
                    c = relabel(f, c, "flagged at a new version, fix version unknown", Label.NOT_LANDED,
                                text=f"{where} installed {b.version} and the scanner still flags it; the fix version "
                                     "is unknown, so whether it is fixed needs a human")
                else:
                    c = relabel(f, c, "still below the fix", Label.NOT_LANDED,
                                text=f"{where} installed {b.version}, still below the fix "
                                     f"({', '.join(fixed)}): it needs a code change")
            f = f.model_copy(update={"classification": c})
        out.append(f)
    log = [f"settle_rebuild: {why}: {', '.join(sorted(pkgs))}" for why, pkgs in moved.items()]
    was_text = {"rebuild-clearable": "judged rebuild-clearable", "inconclusive": "the rebuild gate could not decide"}
    facts = [f"{pkg} {ver} ({', '.join(sorted(set(cves)))}): {was_text.get(was, was)}{how}; {text}"
             for (pkg, ver, was, how, text), cves in disproved.items()]
    return out, log, facts


def _baseline_also_affected(f: Finding, base_versions: List[str], deps: Deps) -> bool:
    """Scanner drift (SKILL.md step 15 exception): the advisory shows a baseline version was
    affected too. OSV for npm / PyPI / RubyGems / NuGet / Maven; the Ubuntu feed's noble entry
    for OS packages. Fails closed: when drift cannot be shown, the CVE stays gate-failing."""
    typ = f.raw.get("packageType", "")
    eco = {"nodejs": "npm", "python": "PyPI", "gem": "RubyGems", "nuget": "NuGet", "jar": "Maven"}.get(typ)
    name = f.package.replace("_", ":", 1) if typ == "jar" else f.package     # twistcli: group_artifact
    try:
        if eco:
            return any(matching(osv_vulns(deps.web, name, eco, v), f.cve_id) for v in base_versions)
        if typ == "package":
            doc = deps.web.get_json(FEED.format(cve=f.cve_id), ok_404=True) or {}
            for pkg in doc.get("packages") or []:
                if pkg.get("name") != f.package:
                    continue
                for s in pkg.get("statuses") or []:
                    if s.get("release_codename") != "noble":
                        continue
                    if s.get("status") in ("needed", "deferred", "pending", "ignored"):
                        return True
                    if s.get("status") == "released" and s.get("description"):
                        return any(dpkg.compare(v, s["description"]) < 0 for v in base_versions)
    except Exception:  # noqa: BLE001
        return False
    return False


def _mark(state: RunState, gate: GateResult) -> List[Finding]:
    """Label the rows this run planned (only their own CVEs, never a rebuild-clearable or a
    deferred row that happens to share a package). Y only when the gate passed."""
    verdicts = {v.group: v for v in gate.fixes}
    planned_cves = {v.group: set(v.cves) for v in gate.fixes}
    out = []
    for f in state.findings:
        c = f.classification
        key = f"{c.fix_type.value}|{f.package}|{f.version}|{f.path}" if c and c.fix_type else None
        v = verdicts.get(key)
        if v and f.cve_id in planned_cves[key] and c.label is None:
            if v.verdict == "landed" and gate.outcome == "passed":
                c = c.model_copy(update={"fixed": True, "note": f"{c.note}; verified gone in branch scan".lstrip("; ")})
            elif v.verdict == "runtime-patched":
                c = c.model_copy(update={"label": Label.RUNTIME_PATCHED, "note": f"{c.note}; {v.reason}".lstrip("; ")})
            elif v.verdict == "not-landed":
                c = c.model_copy(update={"label": Label.NOT_LANDED, "note": f"{c.note}; {v.reason}".lstrip("; ")})
            f = f.model_copy(update={"classification": c})
        out.append(f)
    return out


def _relabel(state: RunState, label: Label, why: str) -> List[Finding]:
    plans = {part.group: set(part.cves) for p in state.fix_plan for part in p.parts()}
    landed = {k for a in state.applied if a.outcome == "applied" for k in a.keys}
    out = []
    for f in state.findings:
        c = f.classification
        key = f"{c.fix_type.value}|{f.package}|{f.version}|{f.path}" if c and c.fix_type else None
        if key in landed and f.cve_id in plans.get(key, set()) and c.label is None:
            f = f.model_copy(update={"classification": c.model_copy(update={
                "label": label, "note": f"{c.note}; {why}".lstrip("; ")})})
        out.append(f)
    return out
