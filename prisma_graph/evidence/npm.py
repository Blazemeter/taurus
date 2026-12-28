"""npm evidence: the npm-internal lockfile check and the `bzt -install-tools` rebuild check.

npm-internal (SKILL.md "npm-internal bundled deps", category 4): does the latest npm on the
major the Dockerfile installs (`npm i -g npm@11`) bundle the fixed dep? If yes and the npm
the build installed did not, a rebuild clears it (R); if the latest still bundles the
vulnerable version, it is upstream-not-bundled (monitor).

`bzt -install-tools` packages (Newman, Mocha dirs): reproduce today's resolution exactly
as the build would - same packages, same overrides `package.json` (with the Dockerfile's
version guard) - using `npm install --package-lock-only --ignore-scripts` in a temp dir
(nothing installed, no scripts run), then read the version resolved at the flagged path.
"""
from __future__ import annotations

import io
import json
import os
import re
import shlex
import tarfile
import tempfile
from datetime import datetime
from pathlib import Path
from typing import Dict, List, Optional, Tuple
from urllib.parse import quote

from prisma_graph.clients import parse_time
from prisma_graph.evidence.versions import is_prerelease, latest_on_major, parse

REGISTRY = "https://registry.npmjs.org"
ABBREVIATED = {"Accept": "application/vnd.npm.install-v1+json"}
NPM_INTERNAL_ROOT = "/usr/lib/node_modules/npm/"


# ------------------------------------------------------------------ Dockerfile parsing

def dockerfile_instructions(dockerfile: str) -> List[str]:
    """Instructions with continuation lines joined (comments dropped)."""
    out, cur = [], ""
    for line in dockerfile.splitlines():
        if line.lstrip().startswith("#") and not cur:
            continue
        if line.rstrip().endswith("\\"):
            cur += line.rstrip()[:-1] + " "
            continue
        cur += line
        if cur.strip():
            out.append(cur.strip())
        cur = ""
    if cur.strip():
        out.append(cur.strip())
    return out


def npm_spec(dockerfile: str) -> Tuple[Optional[int], Optional[str]]:
    """(major, exact pinned version) from `npm i -g npm@<spec>`; exact is set only for a full pin."""
    m = re.search(r"npm\s+(?:i|install)\s+-g\s+npm@([0-9][0-9.]*)", dockerfile)
    if not m:
        return None, None
    spec = m.group(1).rstrip(".")
    exact = spec if spec.count(".") >= 2 else None
    return int(spec.split(".")[0]), exact


def tool_dir_overrides(dockerfile: str, tool_dir: str) -> Tuple[Optional[dict], Optional[Tuple[str, str]]]:
    """The overrides the Dockerfile pre-seeds into `<tool_dir>/package.json`, and the
    version guard around them (e.g. ("newman", "6.2.3")) if the write is conditional."""
    target = f"> {tool_dir}/package.json"
    for ins in dockerfile_instructions(dockerfile):
        if target not in ins:
            continue
        m = re.search(r"printf\s+'((?:[^']|'\\'')*)'\s*" + re.escape(target), ins)
        if not m:
            continue
        text = m.group(1).encode().decode("unicode_escape")
        overrides = json.loads(text).get("overrides")
        g = re.search(r'"\$(\w+)_VERSION"\s*=\s*"([0-9][0-9.]*)"', ins)
        guard = (g.group(1).lower(), g.group(2)) if g else None
        return overrides, guard
    return None, None


# ------------------------------------------------------------------ registry

class NpmRegistry:
    def __init__(self, web):
        self.web = web
        self._docs: Dict[str, dict] = {}
        self._times: Dict[str, dict] = {}

    def _abbreviated(self, name: str) -> dict:
        if name not in self._docs:
            self._docs[name] = self.web.get_json(f"{REGISTRY}/{quote(name, safe='@')}", headers=ABBREVIATED) or {}
        return self._docs[name]

    def versions(self, name: str) -> List[str]:
        return list(self._abbreviated(name).get("versions", {}))

    def dist_tag(self, name: str, tag: str = "latest") -> Optional[str]:
        """What `npm install <name>` picks: the dist-tag, not the highest semver."""
        return (self._abbreviated(name).get("dist-tags") or {}).get(tag) or self.latest(name)

    def latest(self, name: str) -> Optional[str]:
        stable = [v for v in self.versions(name) if not is_prerelease(v) and parse(v)]
        return max(stable, key=parse) if stable else None

    def publish_time(self, name: str, version: str) -> Optional[datetime]:
        """From the full document's `time` map (large for some packages: generous timeout)."""
        if name not in self._times:
            doc = self.web.get_json(f"{REGISTRY}/{quote(name, safe='@')}", timeout=180)
            self._times[name] = (doc or {}).get("time", {})
        t = self._times[name].get(version)
        return parse_time(t) if t else None


# ------------------------------------------------------------------ npm-internal

class NpmCli:
    """What a given npm release bundles, and when it was released."""

    def __init__(self, web, registry: NpmRegistry):
        self.web = web
        self.registry = registry
        self._locks: Dict[str, Optional[dict]] = {}
        self._released: Dict[str, Optional[datetime]] = {}

    def _lock(self, version: str) -> Optional[dict]:
        if version not in self._locks:
            doc = self.web.get_json(f"https://raw.githubusercontent.com/npm/cli/v{version}/package-lock.json",
                                    ok_404=True)
            self._locks[version] = (doc or {}).get("packages") if doc else None
        return self._locks[version]

    def bundled(self, version: str, key: str) -> Optional[str]:
        """Version of `key` (e.g. node_modules/tar) inside npm `version`: the npm/cli lockfile,
        or the published tarball when the tag is missing on GitHub."""
        lock = self._lock(version)
        if lock is not None:
            return (lock.get(key) or {}).get("version")
        meta = self.web.get_json(f"{REGISTRY}/npm/{version}")
        blob = self.web.get_bytes(meta["dist"]["tarball"], timeout=180)
        with tarfile.open(fileobj=io.BytesIO(blob), mode="r:gz") as tar:
            try:
                member = tar.extractfile(f"package/{key}/package.json")
            except KeyError:
                return None
            return json.load(member).get("version") if member else None

    def released(self, version: str) -> Optional[datetime]:
        if version not in self._released:
            doc = self.web.get_json(f"https://api.github.com/repos/npm/cli/releases/tags/v{version}", ok_404=True)
            when = (doc or {}).get("published_at")
            self._released[version] = parse_time(when) if when else self.registry.publish_time("npm", version)
        return self._released[version]

    def installed_at(self, npm_major: int, moment: datetime, max_lookups: int = 20) -> Optional[str]:
        """The newest npm <major>.x released at or before `moment` (what an unpinned
        `npm i -g npm@<major>` installed in a build that started then)."""
        stable = sorted((v for v in self.registry.versions("npm")
                         if not is_prerelease(v) and parse(v) and parse(v)[0][0] == npm_major),
                        key=parse, reverse=True)
        for version in stable[:max_lookups]:
            when = self.released(version)
            if when is not None and when <= moment:
                return version
        return None


def npm_internal_key(path: str) -> Optional[str]:
    """/usr/lib/node_modules/npm/node_modules/a/node_modules/b -> node_modules/a/node_modules/b"""
    return path[len(NPM_INTERNAL_ROOT):].rstrip("/") if path.startswith(NPM_INTERNAL_ROOT) else None


def latest_npm(registry: NpmRegistry, npm_major: int) -> Optional[str]:
    return latest_on_major(registry.versions("npm"), npm_major)


# ------------------------------------------------------------------ bzt -install-tools simulation

def simulate_tool_dir(run, packages: List[str], overrides: Optional[dict], timeout_s: int,
                      npm_major: Optional[int], scratch: Path) -> dict:
    """Resolve `packages` (with `overrides`) the way `npm install --prefix <dir>` would today,
    without installing anything. Returns the lockfile's `packages` map.

    Fidelity: runs the npm MAJOR the image installs (`npx npm@<major>`), not whatever npm the
    host has (override resolution differs across npm majors); with its own cache and an empty
    user config under the scratch dir, so a developer's ~/.npmrc or ~/.npm never leaks in.
    bzt installs the packages of one dir one after another into the same prefix; the second
    install re-resolves the whole tree, so resolving them together gives the same tree."""
    if npm_major is None:
        raise RuntimeError("cannot read the npm major from the Dockerfile `npm i -g npm@...`")
    scratch.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix="prisma-graph-npm-", dir=scratch) as tmp:
        manifest = {"name": "prisma-graph-simulation", "private": True}
        if overrides:
            manifest["overrides"] = overrides
        Path(tmp, "package.json").write_text(json.dumps(manifest))
        Path(tmp, "empty-npmrc").write_text("")
        env = {**os.environ, "npm_config_cache": str(scratch / "npm-cache"),
               "npm_config_userconfig": str(Path(tmp, "empty-npmrc")), "npm_config_update_notifier": "false"}
        cmd = ["npx", "--yes", f"npm@{npm_major}", "install", "--package-lock-only", "--ignore-scripts",
               "--no-audit", "--no-fund", "--loglevel=error", *packages]
        proc = run(cmd, cwd=tmp, env=env, capture_output=True, text=True, timeout=timeout_s, check=False)
        lock = Path(tmp, "package-lock.json")
        if proc.returncode != 0 or not lock.exists():
            tail = (proc.stderr or proc.stdout or "").strip().splitlines()[-3:]
            raise RuntimeError(f"`{shlex.join(cmd)}` failed (exit {proc.returncode}): {' | '.join(tail)}")
        return json.loads(lock.read_text()).get("packages", {})


def pinners(lock: dict, name: str) -> List[Tuple[str, str, str]]:
    """Every package in a resolved lockfile that requires `name`: (package, its version, the range
    it declares), from each entry's own dependencies - not from the flagged paths, which miss a
    parent npm deduped (vulnerability_history.md: enumerate every pinner)."""
    out = set()
    for key, entry in lock.items():
        if not key:
            continue                    # the simulation's own root manifest
        declared = {**(entry.get("peerDependencies") or {}), **(entry.get("optionalDependencies") or {}),
                    **(entry.get("dependencies") or {})}
        if name in declared:
            out.add((entry.get("name") or npm_name_from_path(key) or key, entry.get("version") or "?",
                     str(declared[name])))
    return sorted(out)


def tool_dir_of(path: str, tool_dirs: Dict[str, List[str]]) -> Optional[str]:
    for d in sorted(tool_dirs, key=len, reverse=True):
        if path.startswith(d.rstrip("/") + "/node_modules/"):
            return d.rstrip("/")
    return None


def npm_name_from_path(path: str) -> Optional[str]:
    """.../node_modules/@scope/name -> @scope/name; .../node_modules/name -> name"""
    m = re.search(r"node_modules/((?:@[^/]+/)?[^/]+)/?$", path)
    return m.group(1) if m else None
