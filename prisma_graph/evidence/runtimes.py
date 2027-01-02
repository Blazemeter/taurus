"""Runtime evidence: Node.js (NodeSource) and the .NET SDK.

Node.js: Prisma matches NodeSource's `nodejs <v>-1nodesourceN` against Ubuntu's nodejs entry,
so the Ubuntu feed says nothing about it (SKILL.md step 15). The authority is the Node.js
security working group's CVE index (vulnerable / patched semver ranges per CVE).

.NET: a `/usr/share/dotnet/sdk/` row is fixable only if a release newer than the Dockerfile's
DOTNET_SDK_VERSION names the CVE in its cve-list AND that release's tarball ships a newer
version in the flagged file (SKILL.md category 2: `dotnet-format`'s Pkcs 8.0.1 is named in a
cve-list and still ships unpatched).
"""
from __future__ import annotations

import json
import re
import tarfile
import tempfile
from datetime import datetime
from pathlib import Path
from typing import Dict, List, Optional, Tuple

from prisma_graph.clients import parse_time
from prisma_graph.evidence.versions import compare, major, parse

SECURITY_WG = "https://raw.githubusercontent.com/nodejs/security-wg/main/vuln/core/index.json"
NODE_DIST = "https://nodejs.org/dist/index.json"
NODESOURCE = "https://deb.nodesource.com/node_{major}.x/dists/nodistro/main/binary-amd64/Packages"
DOTNET_RELEASES = "https://builds.dotnet.microsoft.com/dotnet/release-metadata/{channel}/releases.json"


# ------------------------------------------------------------------ semver ranges (node security-wg style)

class RangeError(ValueError):
    pass


def _token_matches(version: str, token: str) -> bool:
    m = re.fullmatch(r"(\^|>=|<=|>|<|=)?v?(\d+)(?:\.(\d+|x|\*))?(?:\.(\d+|x|\*))?", token)
    if not m:
        raise RangeError(f"unsupported range token {token!r}")
    op, a, b, c = m.groups()
    wild_minor = b in (None, "x", "*")
    wild_patch = c in (None, "x", "*")
    if op in (None, "=") and (wild_minor or wild_patch):        # 22.x, 22, 22.3.x
        same = major(version) == int(a)
        if not wild_minor:
            same = same and parse(version)[0][1:2] == (int(b),)
        return same
    if op == "<=" and wild_minor:                                # <=22 means any 22.x
        return major(version) <= int(a)
    bound = ".".join(x for x in (a, b if not wild_minor else "0", c if not wild_patch else "0"))
    cmp = compare(version, bound)
    if op == "^":
        return major(version) == int(a) and cmp >= 0
    return {None: cmp == 0, "=": cmp == 0, ">=": cmp >= 0, ">": cmp > 0, "<=": cmp <= 0, "<": cmp < 0}[op]


def satisfies(version: str, rng: str) -> bool:
    """`rng` like '^20.19.2 || ^22.15.1', '22.x || 24.x', '>= 21.6.2', '>=18 <20'."""
    rng = re.sub(r"(>=|<=|>|<|=)\s+", r"\1", rng.strip())
    if rng in ("*", ""):
        return True
    return any(all(_token_matches(version, t) for t in clause.split()) for clause in rng.split("||"))


def same_major_fix(patched: str, node_major: int) -> Optional[str]:
    """The `^<major>.y.z` (or >=) bound in a patched range for this major, if any."""
    for clause in patched.split("||"):
        m = re.search(r"(?:\^|>=\s*)v?(\d+\.\d+\.\d+)", clause)
        if m and major(m.group(1)) == node_major:
            return m.group(1)
    return None


def nodesource_upstream(version: str) -> Optional[str]:
    """22.23.5-1nodesource1 -> 22.23.5; None when it is not a NodeSource build."""
    m = re.match(r"^(\d+\.\d+\.\d+)-\d*nodesource\d*$", version.strip())
    return m.group(1) if m else None


class NodeSources:
    def __init__(self, web):
        self.web = web
        self._index = None
        self._dist = None
        self._repo: Dict[int, List[str]] = {}

    def advisory(self, cve: str) -> Optional[dict]:
        if self._index is None:
            self._index = self.web.get_json(SECURITY_WG) or {}
        return next((v for v in self._index.values() if cve in (v.get("cve") or [])), None)

    def released(self, version: str) -> Optional[datetime]:
        if self._dist is None:
            self._dist = {d["version"].lstrip("v"): d.get("date") for d in (self.web.get_json(NODE_DIST) or [])}
        d = self._dist.get(version)
        return parse_time(d + "T00:00:00Z") if d else None

    def nodesource_versions(self, node_major: int) -> List[str]:
        if node_major not in self._repo:
            text = (self.web.get_bytes(NODESOURCE.format(major=node_major)) or b"").decode("utf-8", "replace")
            pkgs, cur = [], None
            for line in text.splitlines():
                if line.startswith("Package: "):
                    cur = line.split(": ", 1)[1]
                elif line.startswith("Version: ") and cur == "nodejs":
                    up = nodesource_upstream(line.split(": ", 1)[1])
                    if up:
                        pkgs.append(up)
            self._repo[node_major] = pkgs
        return self._repo[node_major]


def node_major_from_dockerfile(dockerfile: str) -> Optional[int]:
    m = re.search(r"^ARG NODE_VERSION=(\d+)", dockerfile, re.MULTILINE)
    return int(m.group(1)) if m else None


# ------------------------------------------------------------------ .NET

def dotnet_sdk_version(dockerfile: str) -> Optional[str]:
    m = re.search(r"^ARG DOTNET_SDK_VERSION=(\S+)", dockerfile, re.MULTILINE)
    return m.group(1) if m else None


def newer_releases(releases_doc: dict, current_sdk: str) -> Optional[List[dict]]:
    """Releases newer than the one whose SDK is `current_sdk`, newest first; None when the
    current SDK is not a primary SDK of any release (the list would be meaningless)."""
    out = []
    for r in releases_doc.get("releases", []):
        if (r.get("sdk") or {}).get("version") == current_sdk:
            return out
        out.append(r)
    return None


def sdk_tarball(release: dict) -> Tuple[str, str]:
    f = next(x for x in release["sdk"]["files"] if x["name"].endswith("linux-x64.tar.gz"))
    return f["url"], release["sdk"]["version"]


def deps_json_version(deps_json: dict, package: str) -> Optional[str]:
    """Version of `package` in a .deps.json, read from the lowercase `path` fields (which no
    Dockerfile sed rewrites), falling back to the library key."""
    libs = deps_json.get("libraries") or {}
    for key, meta in libs.items():
        path = (meta or {}).get("path") or ""
        if path.lower().startswith(package.lower() + "/"):
            return path.split("/", 1)[1]
    for key in libs:
        name, _, ver = key.partition("/")
        if name.lower() == package.lower():
            return ver
    return None


def flagged_file_in_tarball(tar_path: Path, flagged: str, sdk_version: str) -> Optional[dict]:
    """The .deps.json at the flagged path, re-rooted on the new SDK version, from the tarball."""
    m = re.match(r"^/usr/share/dotnet/sdk/[^/]+/(.+)$", flagged)
    if not m:
        return None
    wanted = {f"sdk/{sdk_version}/{m.group(1)}", f"./sdk/{sdk_version}/{m.group(1)}"}
    with tarfile.open(tar_path, "r:gz") as tar:
        for member in tar:
            if member.name in wanted:
                return json.load(tar.extractfile(member))
    return None
