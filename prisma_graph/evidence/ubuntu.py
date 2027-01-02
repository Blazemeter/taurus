"""Ubuntu-side evidence: the CVE feed, Launchpad, the master build log, and ubuntu:24.04.

Feed rule (SKILL.md step 15): a row is fixable only if the noble entry is `released`, in
the `security` or `updates` pocket, with a fixed version that is not +esm/~esm. And only if
that version is above the installed one: `released` at or below it means the image is
already patched - a Prisma false positive and a suppression candidate, not a fix.

The feed rate-limits: at most 4 lookups at a time, each GET retried with backoff, results
cached in a file outside the git tree, and the pass ends early if 15 of the first 20 CVEs
fail or after ~10 minutes. Whatever stays unresolved is INCONCLUSIVE, never "not fixable".
The pre-PR re-check reads the same cache with a shorter age limit: it reuses answers fetched in
the last 30 minutes (config) and spends its budget on the older and the unresolved CVEs.
"""
from __future__ import annotations

import json
import re
import shlex
import threading
import time
from concurrent.futures import ThreadPoolExecutor
from datetime import datetime
from pathlib import Path
from typing import Callable, Dict, List, Optional, Tuple
from urllib.parse import urlencode

from prisma_graph.clients import parse_time

FEED = "https://ubuntu.com/security/cves/{cve}.json"
LAUNCHPAD = "https://api.launchpad.net/1.0/ubuntu/+archive/primary"
NOBLE = "https://api.launchpad.net/1.0/ubuntu/noble"
CACHE_MAX_AGE_S = 12 * 3600      # and only for the same scope (scan): a monitor verdict lives one run


class UbuntuFeed:
    """noble statuses per CVE, with a file cache and the skill's early-abort rule."""

    def __init__(self, web, cache_file: Path, scope: str, workers: int = 4, budget_s: float = 600,
                 clock: Callable[[], float] = time.monotonic, max_age_s: float = CACHE_MAX_AGE_S):
        """`scope` (the baseline scan) bounds the cache: a new scan re-checks every CVE, because
        Fix Status moves on its own between runs; a rerun on the same scan may reuse it.
        Threads share the HTTP session: GETs without cookies, which requests handles safely."""
        self.web = web
        self.cache_file = cache_file
        self.scope = scope
        self.workers, self.budget_s, self.clock = workers, budget_s, clock
        self.max_age_s = max_age_s
        self.cache = self._load()
        self.reused = 0                       # CVEs of the last statuses() call answered from the cache
        self.lock = threading.Lock()

    def _load(self) -> dict:
        try:
            data = json.loads(self.cache_file.read_text())
        except (OSError, ValueError):
            return {}
        if not isinstance(data, dict) or data.get("scope") != self.scope:
            return {}
        now = time.time()
        # everything the file may hold is kept (and saved back); `max_age_s` only decides what is reused
        return {k: v for k, v in (data.get("entries") or {}).items() if now - v.get("fetched", 0) < CACHE_MAX_AGE_S}

    def _fresh(self, cve: str, now: float) -> bool:
        entry = self.cache.get(cve)
        return entry is not None and now - entry.get("fetched", 0) < self.max_age_s

    def _save(self) -> None:
        try:
            self.cache_file.parent.mkdir(parents=True, exist_ok=True)
            tmp = self.cache_file.with_suffix(".tmp")
            tmp.write_text(json.dumps({"scope": self.scope, "entries": self.cache}))
            tmp.replace(self.cache_file)          # atomic: a crash never leaves a half-written cache
        except OSError:
            pass   # the cache is an optimisation; never fail the run over it

    def statuses(self, cves: List[str]) -> Tuple[Dict[str, dict], List[str], str]:
        """({cve: {source package: {status, version, pocket}}}, unresolved cves, note)."""
        now = time.time()
        todo = [c for c in dict.fromkeys(cves) if not self._fresh(c, now)]
        self.reused = len(dict.fromkeys(cves)) - len(todo)
        started = self.clock()
        failures, attempted, aborted = [0], [0], [""]

        def fetch(cve: str) -> None:
            if aborted[0]:
                return
            if self.clock() - started > self.budget_s:
                aborted[0] = f"stopped after {int(self.budget_s)}s"
                return
            try:
                doc = self.web.get_json(FEED.format(cve=cve), ok_404=True)
                entry = {"fetched": time.time(), "packages": _noble(doc)}
                with self.lock:
                    attempted[0] += 1
                    self.cache[cve] = entry
                    self._save()
            except Exception:  # noqa: BLE001 - counted, reported INCONCLUSIVE
                with self.lock:
                    attempted[0] += 1
                    failures[0] += 1
                    if attempted[0] <= 20 and failures[0] >= 15:
                        aborted[0] = "the feed is failing (15 of the first 20 lookups)"

        with ThreadPoolExecutor(max_workers=self.workers) as pool:
            list(pool.map(fetch, todo))
        # an entry too old to reuse and not fetched again (the budget ran out) is unresolved
        # (an entry fetched by this call is newer than `now`, so it counts as fresh)
        resolved = {c: self.cache[c]["packages"] for c in cves if self._fresh(c, now)}
        unresolved = [c for c in dict.fromkeys(cves) if c not in resolved]
        note = aborted[0] or (f"{len(unresolved)} lookups failed" if unresolved else "")
        return resolved, unresolved, note


def _noble(doc: Optional[dict]) -> Dict[str, dict]:
    out = {}
    for pkg in (doc or {}).get("packages") or []:
        for s in pkg.get("statuses") or []:
            if s.get("release_codename") == "noble":
                out[pkg.get("name")] = {"status": s.get("status"), "version": s.get("description") or "",
                                        "pocket": s.get("pocket") or ""}
    return out


# ------------------------------------------------------------------ Launchpad

class Launchpad:
    def __init__(self, web):
        self.web = web
        self._binaries: Dict[str, Optional[List[str]]] = {}

    def binaries(self, source: str) -> Optional[List[str]]:
        """Binary package names built from the noble `source` (never -proposed, no -dbgsym).
        None when the source is not in the Ubuntu archive (e.g. third-party packages)."""
        if source in self._binaries:
            return self._binaries[source]
        q = f"{LAUNCHPAD}?" + urlencode({"ws.op": "getPublishedSources", "source_name": source, "exact_match": "true",
                                         "distro_series": NOBLE, "status": "Published"})
        entries = [e for e in (self.web.get_json(q) or {}).get("entries", []) if e.get("pocket") != "Proposed"]
        if not entries:
            self._binaries[source] = None
            return None
        url, names = entries[0]["self_link"] + "?" + urlencode({"ws.op": "getPublishedBinaries", "ws.size": 300}), set()
        while url:   # 300 per page, one entry per architecture: follow every page
            page = self.web.get_json(url) or {}
            names |= {e["binary_package_name"] for e in page.get("entries", [])}
            url = page.get("next_collection_link")
        self._binaries[source] = sorted(n for n in names if not n.endswith("-dbgsym"))
        return self._binaries[source]

    def published(self, binary: str, version: str) -> Optional[datetime]:
        """Earliest date the fixed version reached a noble pocket (one row per arch/pocket)."""
        q = f"{LAUNCHPAD}?" + urlencode({"ws.op": "getPublishedBinaries", "binary_name": binary, "exact_match": "true",
                                         "version": version, "status": "Published"})   # libstdc++6, +dfsg
        dates = [parse_time(e["date_published"]) for e in (self.web.get_json(q) or {}).get("entries", [])
                 if e.get("date_published")]
        return min(dates) if dates else None

    def in_noble_pocket(self, binary: str, version: str) -> bool:
        """Whether a noble pocket apt installs from (release, security, updates; never -proposed)
        publishes `version` of `binary`: the version an exact pin may be raised to."""
        q = f"{LAUNCHPAD}?" + urlencode({"ws.op": "getPublishedBinaries", "binary_name": binary, "exact_match": "true",
                                         "version": version, "status": "Published"})
        return any(e.get("pocket") in ("Release", "Security", "Updates")
                   and "/noble/" in (e.get("distro_arch_series_link") or "")
                   for e in (self.web.get_json(q) or {}).get("entries", []))


# ------------------------------------------------------------------ master build log

STEP = re.compile(r"Step (\d+)/(\d+) : (.*)")


class BuildLog:
    """Where each binary was set up / found current / removed in the --no-cache master build."""

    def __init__(self, text: str):
        self.text = text
        steps = STEP.findall(text)
        self.complete = bool(steps) and steps[-1][0] == steps[-1][1] and "Setting up " in text

    def events(self, binary: str) -> List[Tuple[str, str, Optional[str]]]:
        """[(event, step command, version)] in log order; event: setup | current | removed."""
        b = re.escape(binary)
        pat = re.compile(rf"Step \d+/\d+ : (.*)|Setting up {b}(?::\w+)? \(([^)]+)\)|"
                         rf"(?:^|\s){b} is already the newest version \(([^)]+)\)|Removing {b}(?::\w+)? ")
        out, step = [], ""
        for m in pat.finditer(self.text):
            if m.group(1) is not None:
                step = m.group(1)
            elif m.group(2):
                out.append(("setup", step, m.group(2)))
            elif m.group(3):
                out.append(("current", step, m.group(3)))
            else:
                out.append(("removed", step, None))
        return out


def pinned_in(step: str, binary: str) -> bool:
    return bool(re.search(rf"(?:^|\s){re.escape(binary)}=\S", step))


# ------------------------------------------------------------------ ubuntu:24.04

# --pull=always: "today's ubuntu:24.04" must be the registry's, not a stale copy on the agent.
# --rm removes the container on normal exit; a docker CLI killed by the timeout can leave one
# behind, which the ephemeral CI pod discards.
DOCKER_UBUNTU = ["docker", "run", "--rm", "--pull=always", "--platform", "linux/amd64", "ubuntu:24.04"]

def base_image_versions(run, binaries: List[str], timeout_s: int = 300) -> Dict[str, str]:
    """Versions today's ubuntu:24.04 ships for `binaries` (absent ones are omitted)."""
    script = "dpkg-query -W -f='${Package} ${Version}\\n' " + " ".join(shlex.quote(b) for b in binaries) + " 2>/dev/null; true"
    proc = run(DOCKER_UBUNTU + ["sh", "-c", script], capture_output=True, text=True, timeout=timeout_s, check=False)
    if proc.returncode != 0:
        raise RuntimeError(f"docker run ubuntu:24.04 failed (exit {proc.returncode}): {(proc.stderr or '')[-200:]}")
    out = {}
    for line in (proc.stdout or "").splitlines():
        parts = line.split()
        if len(parts) == 2 and parts[0] in binaries:
            out[parts[0]] = parts[1]
    return out


def dependency_drag(run, logged: List[str], wanted: List[str], timeout_s: int = 600) -> Dict[str, str]:
    """vulnerability_history.md, strict-dependency drag (libc6 via libc6-dev): which of `wanted`
    a fresh unpinned install of the `logged` siblings would upgrade today, and to what."""
    script = ("apt-get update -qq >/dev/null 2>&1 || { echo 'APT-UPDATE-FAILED'; exit 3; }; "
              "apt-get install -s --no-install-recommends " + " ".join(shlex.quote(b) for b in logged))
    proc = run(DOCKER_UBUNTU + ["sh", "-c", script], capture_output=True, text=True, timeout=timeout_s, check=False)
    # a failed update or simulation must never read as "nothing would be upgraded"
    if proc.returncode != 0 or not re.search(r"^\d+ upgraded, \d+ newly installed", proc.stdout or "", re.MULTILINE):
        raise RuntimeError(f"apt-get install -s in ubuntu:24.04 failed (exit {proc.returncode}): "
                           f"{((proc.stdout or '') + (proc.stderr or ''))[-200:]}")
    out = {}
    for m in re.finditer(r"^Inst (\S+) (?:\[[^\]]*\] )?\((\S+)", proc.stdout or "", re.MULTILINE):
        if m.group(1) in wanted:
            out[m.group(1)] = m.group(2)
    return out


def tag_pushed(web, image: str = "library/ubuntu", tag: str = "24.04") -> Optional[datetime]:
    doc = web.get_json(f"https://hub.docker.com/v2/repositories/{image}/tags/{tag}", ok_404=True)
    return parse_time(doc["last_updated"]) if doc and doc.get("last_updated") else None
