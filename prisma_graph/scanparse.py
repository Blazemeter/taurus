"""Parse prisma-cloud-ondemand-scan artifacts into Findings.

The CSV is the normal source. taurus.json is the fallback for a scan whose pipeline
failed after twistcli succeeded (vulnerability_history.md, "Baseline scan job can fail
after twistcli succeeds"): it has no per-finding Path, so the path is recovered by
joining (packageName, packageVersion) to entityInfo.packages[].pkgs[].
"""
from __future__ import annotations

import csv
import io
import json
from typing import List, Optional, Set, Tuple

from prisma_graph.state import Finding

# CSV columns copied into Finding fields; the rest (minus the long Description) go to raw
_MAPPED = {"CVE ID", "Severity", "CVSS", "Source Package", "Package Version", "Fix Status", "Path"}
_DROPPED = {"Description"}


def _cvss(value) -> Optional[float]:
    try:
        return float(value)
    except (TypeError, ValueError):
        return None


def parse_csv(text: str) -> Tuple[List[Finding], Set[str]]:
    """Findings and the set of `Image ID` values seen (one, for a sane artifact)."""
    findings, image_ids = [], set()
    for row in csv.DictReader(io.StringIO(text)):
        if row.get("Image ID"):
            image_ids.add(row["Image ID"])
        findings.append(Finding(
            cve_id=row.get("CVE ID") or row.get("Vulnerability ID") or "",
            severity=(row.get("Severity") or "").lower(),
            cvss=_cvss(row.get("CVSS")),
            package=row.get("Source Package") or "",
            version=row.get("Package Version") or "",
            fix_status=row.get("Fix Status") or "",
            path=row.get("Path") or "",
            raw={k: v for k, v in row.items() if k not in _MAPPED and k not in _DROPPED},
        ))
    return findings, image_ids


def parse_json(text: str) -> Tuple[List[Finding], Optional[str]]:
    """Findings (one per matching package path) and the image id from twistcli's JSON."""
    info = json.loads(text)["results"][0]["entityInfo"]
    paths = {}
    for group in info.get("packages", []):
        for pkg in group.get("pkgs", []):
            paths.setdefault((pkg.get("name"), pkg.get("version")), []).append(pkg.get("path") or "")

    findings = []
    for v in info.get("vulnerabilities", []):
        key = (v.get("packageName"), v.get("packageVersion"))
        for path in paths.get(key) or [""]:
            findings.append(Finding(
                cve_id=v.get("cve") or str(v.get("id", "")),
                severity=(v.get("severity") or "").lower(),
                cvss=_cvss(v.get("cvss")),
                package=v.get("packageName") or "",
                version=v.get("packageVersion") or "",
                fix_status=v.get("status") or "",
                path=path,
                raw={"source": "taurus.json", "packageType": v.get("packageType")},
            ))
    return findings, info.get("id")
