"""PyPI and OSV lookups.

OSV proves a fix the way SKILL.md requires: the query at the installed version lists the
CVE (by id or alias), and a re-query at the candidate version returns nothing for it.
`last_affected` ranges (no `fixed` event) are handled by taking the next published
version (vulnerability_history.md: "an OSV advisory can lack a fixed event").
"""
from __future__ import annotations

import ast
import re
from datetime import datetime
from typing import Dict, List, Optional, Tuple
from urllib.parse import quote

from prisma_graph.clients import parse_time
from prisma_graph.evidence.versions import compare, is_prerelease, parse, sort_versions

OSV_QUERY = "https://api.osv.dev/v1/query"


def normalize_pypi(name: str) -> str:
    return re.sub(r"[-_.]+", "-", name).lower()


class PyPI:
    def __init__(self, web):
        self.web = web
        self._docs: Dict[str, Optional[dict]] = {}

    def _doc(self, name: str) -> Optional[dict]:
        if name not in self._docs:
            self._docs[name] = self.web.get_json(f"https://pypi.org/pypi/{quote(name)}/json", ok_404=True)
        return self._docs[name]

    def versions(self, name: str) -> List[str]:
        return list(((self._doc(name) or {}).get("releases") or {}).keys())

    def upload_time(self, name: str, version: str) -> Optional[datetime]:
        doc = self.web.get_json(f"https://pypi.org/pypi/{quote(name)}/{quote(version)}/json", ok_404=True)
        files = (doc or {}).get("urls") or []
        return parse_time(files[0]["upload_time_iso_8601"]) if files else None


def pip_constraints(services_py: str) -> Dict[str, str]:
    """`PipInstaller.pip_constraints` from bzt/modules/services.py - the only pins on the
    `bzt -install-tools` Python tree."""
    m = re.search(r"pip_constraints\s*=\s*(\{[^}]*\})", services_py)
    return {normalize_pypi(k): v for k, v in ast.literal_eval(m.group(1)).items()} if m else {}


# ------------------------------------------------------------------ OSV

def osv_vulns(web, name: str, ecosystem: str, version: str) -> List[dict]:
    vulns, token = [], None
    while True:
        body = {"package": {"name": name, "ecosystem": ecosystem}, "version": version}
        if token:
            body["page_token"] = token
        data = web.query_json(OSV_QUERY, body) or {}
        vulns.extend(data.get("vulns", []))
        token = data.get("next_page_token")
        if not token:
            return vulns


def matching(vulns: List[dict], cve: str) -> Optional[dict]:
    return next((v for v in vulns if v.get("id") == cve or cve in (v.get("aliases") or [])), None)


def _same_package(a: str, b: str, ecosystem: str) -> bool:
    return normalize_pypi(a) == normalize_pypi(b) if ecosystem == "PyPI" else a == b


def fix_events(vuln: dict, name: str, ecosystem: str) -> Tuple[List[str], List[str]]:
    """(fixed versions, last_affected versions) for this package in the advisory."""
    fixed, last = [], []
    for affected in vuln.get("affected") or []:
        pkg = affected.get("package") or {}
        if pkg.get("ecosystem") != ecosystem or not _same_package(pkg.get("name", ""), name, ecosystem):
            continue
        for rng in affected.get("ranges") or []:
            for event in rng.get("events") or []:
                if "fixed" in event:
                    fixed.append(event["fixed"])
                if "last_affected" in event:
                    last.append(event["last_affected"])
    return fixed, last


def candidates(installed: str, fixed: List[str], last_affected: List[str], published: List[str]) -> List[str]:
    """Published, non-prerelease versions above `installed` that could close the CVE, lowest first."""
    stable = [v for v in sort_versions(published) if not is_prerelease(v)]
    out = set(f for f in fixed if f in published or not published)
    for last in last_affected:
        nxt = next((v for v in stable if compare(v, last) == 1), None)
        if nxt:
            out.add(nxt)
    return [v for v in sort_versions(out) if parse(v) and compare(v, installed) == 1]
