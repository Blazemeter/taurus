"""Evidence steps (phase 3a): resolve `pending` items with outside lookups.

Each resolver turns one pending kind into an Evidence record and a final verdict.
Ambiguity is never resolved by guessing: a failed or contradictory lookup is
`inconclusive` (monitor, change nothing), as SKILL.md category 4 requires.
"""
from __future__ import annotations

from datetime import datetime
from typing import Dict, List, Optional

from prisma_graph.classify import R_CANDIDATES, _fix_type, count
from prisma_graph.deps import Deps
from prisma_graph.evidence.npm import (NpmCli, NpmRegistry, latest_npm, npm_internal_key, npm_name_from_path,
                                       npm_spec, pinners, simulate_tool_dir, tool_dir_of, tool_dir_overrides)
from prisma_graph.evidence.pypi_osv import (PyPI, candidates, fix_events, matching, normalize_pypi, osv_vulns,
                                            pip_constraints)
from prisma_graph.evidence.versions import compare, fixing_version, parse, sort_versions
from prisma_graph.state import Bucket, Evidence, Finding, FixType, Label, Pending, Pinner, RunState

NPM_TYPES = {FixType.NPM_OVERRIDE_NEWMAN, FixType.NPM_OVERRIDE_MOCHA, FixType.NPM_DIRECT}
PYTHON_TYPES = {FixType.PYTHON_BZT_TOOLS, FixType.PYTHON_REQUIREMENTS, FixType.PYTHON_SETUPTOOLS_VENDORED,
                FixType.PYTHON_DISTRO}


def resolve(f: Finding, kind: Pending, verdict: str, detail: str, sources=(), missing: bool = False,
            window: bool = False, **changes) -> Finding:
    """The finding with `kind` no longer pending, the evidence recorded, and classification changes applied.
    `missing`: the verdict is inconclusive because a lookup failed or a fact is unknown (Evidence.missing).
    `window`: the verdict is inconclusive because the fix was published inside the build window (Evidence.window)."""
    c = f.classification
    pending = [p for p in c.pending if p is not kind]
    if "pending" in changes:
        pending = [p for p in changes.pop("pending") if p is not kind]
    new_c = c.model_copy(update={"pending": pending,
                                 "evidence": c.evidence + [Evidence(kind=kind, verdict=verdict, detail=detail,
                                                                    sources=list(sources), missing=missing,
                                                                    window=window)],
                                 **changes})
    return f.model_copy(update={"classification": new_c})


def _waiting(f: Finding, kind: Pending, types=None) -> bool:
    c = f.classification
    return c is not None and kind in c.pending and (types is None or c.fix_type in types)


def _err(exc: BaseException) -> str:
    return f"{type(exc).__name__}: {exc}"[:300]


def when(published: datetime, build) -> str:
    """SKILL.md category 4: compare against the image's BUILD START; a date inside the
    build -> push window is INCONCLUSIVE (the step that installs it may have run after it).
    The master build's end bounds the push. Returns 'before' | 'window' | 'after'."""
    if published <= build.started_at:
        return "before"
    return "window" if published <= build.finished_at else "after"


def window_detail(what: str, published: datetime, build) -> str:
    return (f"{what} was published {published.isoformat()}, inside the build window "
            f"({build.started_at.isoformat()} .. {build.finished_at.isoformat()}): it may already be in the image")


# ---------------------------------------------------------------------------------- OSV

def osv_recheck(state: RunState, deps: Deps) -> dict:
    """SKILL.md: a `needed`/`open` npm/PyPI row is fixable only if OSV, re-queried at the
    candidate version, no longer lists the CVE. A proven fix promotes the row to X (then the
    category-4 gate applies, in the next step)."""
    npm, pypi = NpmRegistry(deps.web), PyPI(deps.web)
    out, promoted, checked = [], 0, 0
    for f in state.findings:
        if not _waiting(f, Pending.OSV):
            out.append(f)
            continue
        checked += 1
        fix_type = _fix_type(f.path, f.raw.get("packageType"))
        if fix_type is FixType.JARTOOL:
            out.append(resolve(f, Pending.OSV, "inconclusive",
                               "Maven lookup needs the JarTool REMOTE_PATH coordinate; not automated yet"))
            continue
        eco = "PyPI" if fix_type in PYTHON_TYPES else "npm"
        name = (npm_name_from_path(f.path) or f.package) if eco == "npm" else f.package
        try:
            vuln = matching(osv_vulns(deps.web, name, eco, f.version), f.cve_id)
            if vuln is None:
                out.append(resolve(f, Pending.OSV, "no-fix",
                                   f"OSV does not list {f.cve_id} for {name} {f.version}; stays no-released-patch",
                                   [f"osv:{eco}/{name}@{f.version}"]))
                continue
            published = npm.versions(name) if eco == "npm" else pypi.versions(name)
            fixed, last = fix_events(vuln, name, eco)
            proven = None
            for candidate in candidates(f.version, fixed, last, published)[:3]:
                if matching(osv_vulns(deps.web, name, eco, candidate), f.cve_id) is None:
                    proven = candidate
                    break
            if proven is None:
                out.append(resolve(f, Pending.OSV, "no-fix",
                                   f"{vuln['id']}: no published version past {f.version} is clear of {f.cve_id} "
                                   f"(fixed {fixed or '-'}, last_affected {last or '-'})", [f"osv:{vuln['id']}"]))
                continue
            promoted += 1
            out.append(resolve(f, Pending.OSV, "fix-found",
                               f"{vuln['id']}: {name} {proven} is published and OSV no longer lists {f.cve_id} at it",
                               [f"osv:{vuln['id']}"],
                               bucket=Bucket.FIXABLE, category="3", label=None, fix_type=fix_type,
                               fixed_versions=[proven], pending=list(R_CANDIDATES.get(fix_type, [])),
                               note=f"Prisma says '{f.fix_status}'; OSV proves a fix"))
        except Exception as exc:  # noqa: BLE001 - one lookup failing must not sink the rest
            out.append(resolve(f, Pending.OSV, "inconclusive", f"OSV lookup failed: {_err(exc)}"))
    return {"findings": out,
            "log": [f"osv_recheck: {checked} no-released-patch npm/PyPI rows checked, {promoted} proven fixable"]}


# ---------------------------------------------------------------------------------- npm / Python R evidence

def npm_python_evidence(state: RunState, deps: Deps) -> dict:
    build = state.master_build
    try:
        dockerfile = deps.read_repo_file("Dockerfile")
    except OSError as exc:
        dockerfile, dockerfile_error = "", f"cannot read the Dockerfile: {_err(exc)}"
    else:
        dockerfile_error = None
    registry = NpmRegistry(deps.web)
    cli = NpmCli(deps.web, registry)
    sims: Dict[str, object] = {}
    out, log = [], []
    tally: Dict[str, int] = {}

    for f in state.findings:
        kind = Pending.NPM_LOCKFILE if _waiting(f, Pending.NPM_LOCKFILE) else Pending.R_GATE
        try:
            if not (_waiting(f, Pending.NPM_LOCKFILE) or _waiting(f, Pending.R_GATE, NPM_TYPES | {FixType.PYTHON_BZT_TOOLS})):
                out.append(f)
                continue
            if dockerfile_error and f.classification.fix_type is not FixType.PYTHON_BZT_TOOLS:
                f = resolve(f, kind, "inconclusive", dockerfile_error, **MISSING)
            elif _waiting(f, Pending.NPM_LOCKFILE):
                f = _npm_internal(f, dockerfile, registry, cli, build)
            elif _waiting(f, Pending.R_GATE, NPM_TYPES):
                f = _npm_tool(f, deps, dockerfile, registry, sims, build)
            else:
                f = _python_bzt_tools(f, deps, build)
        except Exception as exc:  # noqa: BLE001
            f = resolve(f, kind, "inconclusive", f"lookup failed: {_err(exc)}", **MISSING)
        verdict = f.classification.evidence[-1].verdict
        tally[verdict] = tally.get(verdict, 0) + 1
        out.append(f)
    for tool_dir, sim in sims.items():
        if isinstance(sim, str):
            log.append(f"npm_python_evidence: rebuild check for {tool_dir} could not run - {sim}")
    summary = ", ".join(f"{k} {v}" for k, v in sorted(tally.items())) or "nothing to check"
    return {"findings": out, "log": log + [f"npm_python_evidence: {summary}"]}


INCONCLUSIVE = dict(label=Label.INCONCLUSIVE)
# inconclusive because a lookup failed or a fact is unknown: never proof that a rebuild clears it
MISSING = dict(label=Label.INCONCLUSIVE, missing=True)
# inconclusive because the fix was published inside the master build window: never rebuild-clearable
WINDOW = dict(label=Label.INCONCLUSIVE, window=True)


def _npm_internal(f: Finding, dockerfile: str, registry: NpmRegistry, cli: NpmCli, build) -> Finding:
    kind = Pending.NPM_LOCKFILE
    key = npm_internal_key(f.path)
    npm_major, pinned = npm_spec(dockerfile)
    if key is None or npm_major is None:
        return resolve(f, kind, "inconclusive", "cannot read the npm major from the Dockerfile `npm i -g npm@...`",
                       **MISSING)
    fixed = f.classification.fixed_versions
    latest = pinned or latest_npm(registry, npm_major)
    bundled = cli.bundled(latest, key)
    src = [f"npm/cli v{latest} package-lock.json {key}"]
    if bundled is None:
        return resolve(f, kind, "inconclusive", f"npm {latest} has no {key} (dropped or moved): a rebuild may clear "
                       "it - check where the dependency went", src, **INCONCLUSIVE)
    if not fixing_version(bundled, fixed):
        return resolve(f, kind, "upstream-not-bundled",
                       f"npm {latest} (latest {npm_major}.x) still bundles {key.split('/')[-1]} {bundled}; "
                       f"fixed in {', '.join(fixed)}", src, label=Label.UPSTREAM_NOT_BUNDLED)
    if pinned:
        return resolve(f, kind, "inconclusive", f"the Dockerfile pins npm@{pinned}, which bundles the fix "
                       f"{bundled}, yet the image is flagged: investigate", src, **INCONCLUSIVE)
    if build is None:
        return resolve(f, kind, "inconclusive", f"npm {latest} bundles the fix ({bundled}) but the image's build "
                       "is unknown, so the date test cannot run", src, **MISSING)
    # the npm the build installed: current at build start; and what was current at the push,
    # because a release inside the window may be the one the npm step picked up
    at_start = cli.installed_at(npm_major, build.started_at)
    at_push = cli.installed_at(npm_major, build.finished_at)
    if at_start is None or at_push is None:
        return resolve(f, kind, "inconclusive", f"npm {latest} bundles the fix ({bundled}); could not tell which "
                       f"npm {npm_major}.x the build installed", src, **MISSING)
    for when_, version in (("at build start", at_start), ("by the push", at_push)):
        then = cli.bundled(version, key)
        if then is None:
            return resolve(f, kind, "inconclusive", f"npm {version} (current {when_}) has no {key}: investigate",
                           src, **INCONCLUSIVE)
        if fixing_version(then, fixed):
            what = "already bundled" if version == at_start else "inside the build window bundled"
            return resolve(f, kind, "inconclusive", f"npm {version} (current {when_}) {what} {then} (fixed), yet "
                           "the image is flagged: investigate", src,
                           **(INCONCLUSIVE if version == at_start else WINDOW))
    return resolve(f, kind, "rebuild-clearable",
                   f"the build installed npm {at_start} bundling {cli.bundled(at_start, key)}; npm {latest} "
                   f"(released {cli.released(latest)}) bundles {bundled}: `npm i -g npm@{npm_major}` picks it up on "
                   "a rebuild", src + [f"npm/cli v{at_start} package-lock.json {key}"], label=Label.REBUILD_CLEARABLE)


def _npm_tool(f: Finding, deps: Deps, dockerfile: str, registry: NpmRegistry, sims: dict, build) -> Finding:
    kind = Pending.R_GATE
    tool_dirs = deps.config.evidence.npm_tool_dirs
    tool_dir = tool_dir_of(f.path, tool_dirs)
    if tool_dir is None:
        return resolve(f, kind, "inconclusive", f"no configured `bzt -install-tools` dir contains {f.path}",
                       **MISSING)
    if tool_dir not in sims:
        overrides, guard = tool_dir_overrides(dockerfile, tool_dir)
        note = ""
        if overrides and guard:
            current = registry.dist_tag(guard[0], "latest")    # what `npm install <pkg>` picks
            if current != guard[1]:
                note = f"; the Dockerfile skips these overrides because {guard[0]} is {current}, not {guard[1]}"
                overrides = None
        npm_major, _ = npm_spec(dockerfile)
        try:
            sims[tool_dir] = (simulate_tool_dir(deps.run, tool_dirs[tool_dir], overrides,
                                                deps.config.evidence.npm_simulation_timeout_s,
                                                npm_major, deps.scratch_dir), note)
        except Exception as exc:  # noqa: BLE001
            sims[tool_dir] = _err(exc)
    sim = sims[tool_dir]
    if isinstance(sim, str):
        return resolve(f, kind, "inconclusive", f"rebuild check could not run: {sim}", **MISSING)
    lock, note = sim
    key = f.path[len(tool_dir) + 1:].rstrip("/")
    resolved = (lock.get(key) or {}).get("version")
    name = npm_name_from_path(f.path) or f.package
    fixed = f.classification.fixed_versions
    src = [f"npm install --package-lock-only {' '.join(tool_dirs[tool_dir])} (today) -> {key}"]
    # recorded for an override's removal marker (appliers.npm_override)
    f = f.model_copy(update={"classification": f.classification.model_copy(update={
        "pinners": [Pinner(package=p, version=v, spec=s) for p, v, s in pinners(lock, name)]})})
    if resolved is None:
        return resolve(f, kind, "inconclusive", f"today's resolution no longer installs {key}{note}", src,
                       **INCONCLUSIVE)
    fix = fixing_version(resolved, fixed)
    if fix is None:
        return resolve(f, kind, "needs-fix", f"a rebuild today still resolves {name} {resolved} (fixed in "
                       f"{', '.join(fixed)}): no unpinned line picks the fix up{note}", src)
    if build is None:
        return resolve(f, kind, "inconclusive", f"a rebuild resolves {name} {resolved} (fixed) but the image's "
                       "build is unknown, so the date test cannot run", src, **MISSING)
    published = registry.publish_time(name, fix)
    if published is None:
        return resolve(f, kind, "inconclusive", f"no publish time for {name} {fix}", src, **MISSING)
    src.append(f"registry.npmjs.org/{name} time[{fix}]")
    w = when(published, build)
    if w == "after":
        return resolve(f, kind, "rebuild-clearable", f"{name} {fix} was published {published.isoformat()}, after the "
                       f"image was pushed; a rebuild resolves {resolved}{note}", src, label=Label.REBUILD_CLEARABLE)
    if w == "window":
        return resolve(f, kind, "inconclusive", window_detail(f"{name} {fix}", published, build) + note, src,
                       **WINDOW)
    return resolve(f, kind, "inconclusive", f"{name} {fix} was published {published.isoformat()}, before the build "
                   f"started, and a rebuild resolves {resolved}, yet the image is flagged: investigate{note}", src,
                   **INCONCLUSIVE)


def _python_bzt_tools(f: Finding, deps: Deps, build) -> Finding:
    """SKILL.md Python case 6: the `bzt -install-tools` copy is unpinned (only pip_constraints
    pins it) and normally clears on rebuild; PyPI upload time vs the build decides."""
    kind = Pending.R_GATE
    constraints = pip_constraints(deps.read_repo_file("bzt/modules/services.py"))
    if normalize_pypi(f.package) in constraints:
        return resolve(f, kind, "needs-fix", f"{f.package} is pinned by PipInstaller.pip_constraints "
                       f"({constraints[normalize_pypi(f.package)]}); that constraint is the lever")
    fixed = [v for v in sort_versions(f.classification.fixed_versions) if compare(v, f.version) == 1]
    if not fixed or build is None:
        return resolve(f, kind, "inconclusive", "no fixed version above the installed one, or unknown build",
                       **MISSING)
    fix = fixed[0]
    uploaded = PyPI(deps.web).upload_time(f.package, fix)
    src = [f"pypi.org/pypi/{f.package}/{fix}/json"]
    if uploaded is None:
        return resolve(f, kind, "inconclusive", f"no PyPI upload time for {f.package} {fix}", src, **MISSING)
    w = when(uploaded, build)
    if w == "after":
        return resolve(f, kind, "rebuild-clearable", f"{f.package} {fix} was uploaded {uploaded.isoformat()}, after "
                       "the image was pushed", src, label=Label.REBUILD_CLEARABLE)
    if w == "window":
        return resolve(f, kind, "inconclusive", window_detail(f"{f.package} {fix}", uploaded, build), src,
                       **WINDOW)
    return resolve(f, kind, "needs-fix", f"{f.package} {fix} was uploaded {uploaded.isoformat()}, before the build "
                   f"started, and is still flagged: pip_constraints is the lever (not requirements.txt)", src)


# ---------------------------------------------------------------------------------- recount

def recount(state: RunState, deps: Deps) -> dict:
    counts = count((f, f.classification) for f in state.findings)
    return {"counts": counts,
            "log": [f"recount: X {counts.fixable}, R {counts.rebuild_clearable}, Z {counts.not_actionable}, "
                    f"still pending {sum(counts.pending.values())}"]}
