"""Deterministic classification of scan findings (SKILL.md "Fix classification rules", steps 5-6).

Order matters and mirrors the skill: category 0 (not fixable in a standard build, by
Fix Status / kind) -> category 1 (JMeter/Gatling, by Path) -> no released patch ->
category 2 (.NET SDK, needs the servicing check) -> category 3 (fix type by Path).

What needs an outside lookup is NOT guessed here: the finding carries `pending`
evidence that a later phase resolves (the category-4 rebuild-clearable gate, the .NET
servicing check, the Ubuntu feed / OSV re-checks, the npm lockfile check). Until then
the bucket is provisional, and the counts say so.
"""
from __future__ import annotations

import re
from collections import Counter
from typing import Iterable, List, Optional, Tuple

from prisma_graph.outcomes import cve_outcome
from prisma_graph.state import (Bucket, Classification, Counts, Finding, FixType, Label, Pending, Recipe)


# ----------------------------------------------------------------------------- parsing

_ESM = re.compile(r"[+~]esm\d+$")


def fixed_versions(fix_status: str) -> List[str]:
    """'fixed in 1.2, 1.3,...' -> ['1.2', '1.3']; [] when the status is not 'fixed in'.
    Prisma truncates long lists with ',...', which is dropped (the list is then partial)."""
    if not fix_status.startswith("fixed in"):
        return []
    body = fix_status[len("fixed in"):].strip().rstrip(".").rstrip(",")
    return [v.strip() for v in body.split(",") if v.strip() and v.strip() != "..."]


def scanner_has_fix(fix_status: str) -> bool:
    """Prisma's own record has a fixed version ('fixed in ...'). Without one (needed, deferred, open,
    empty) it flags the row at every version, so no upgrade clears it from the scan until it does."""
    return fix_status.startswith("fixed in")          # the same test as classify() and fixed_versions()


def is_truncated(fix_status: str) -> bool:
    return fix_status.rstrip().endswith("...")


def _major(version: str) -> Optional[int]:
    m = re.match(r"v?(\d+)", version)
    return int(m.group(1)) if m else None


# ----------------------------------------------------------------------------- rules

JMETER = "/root/.bzt/jmeter-taurus/"
GATLING = "/root/.bzt/gatling-taurus/"
NPM_INTERNAL = "/usr/lib/node_modules/npm/node_modules/"
DISTRO_PIP = "/usr/lib/python3/dist-packages/pip-"
JVM = "/usr/lib/jvm/"
DOTNET_SDK = "/usr/share/dotnet/sdk/"
JMETER_PLUGINS_MANAGER = re.compile(r"^/tmp/jmeter-plugins-manager-[^/]*\.jar")

# which recipes may fix which fix type (the plan step's answers are checked against this)
RECIPES_FOR = {
    FixType.PYTHON_REQUIREMENTS: {Recipe.REQUIREMENTS_PIN},
    FixType.PYTHON_SETUPTOOLS_VENDORED: {Recipe.SETUPTOOLS_PIN},
    FixType.PYTHON_BZT_TOOLS: {Recipe.PIP_CONSTRAINT},
    FixType.PYTHON_DISTRO: {Recipe.OS_ONLY_UPGRADE},
    FixType.NPM_OVERRIDE_NEWMAN: {Recipe.NPM_OVERRIDE},
    FixType.NPM_OVERRIDE_MOCHA: {Recipe.NPM_OVERRIDE},
    FixType.NPM_DIRECT: {Recipe.NPM_DIRECT_BUMP},
    FixType.OS_PACKAGE: {Recipe.OS_ONLY_UPGRADE, Recipe.OS_PIN_BUMP},   # a pin only where the gate saw one
    FixType.DOTNET_SDK: {Recipe.DOTNET_SDK_BUMP},
    FixType.RUBY_GEM: {Recipe.RUBY_VERSION_BUMP, Recipe.RUBY_GEM_INSTALL},
    FixType.JARTOOL: {Recipe.JARTOOL_BUMP},
    FixType.NPM_INTERNAL: set(),          # never patched in place: R or upstream-not-bundled
}

# labels the plan step may give a fixable package it decides NOT to fix this run
DEFER_LABELS = {Label.MAJOR_JUMP, Label.SETUPTOOLS_PIN, Label.RUNTIME_PATCHED, Label.LOW_VALUE,
                Label.UPSTREAM_NOT_BUNDLED, Label.INCONCLUSIVE}

# category-3 path rows that the category-4 gate must check before any fix
# (SKILL.md category 4 "Evidence required per source": apt incl. distro Python, npm-internal,
# `bzt -install-tools` npm and Python packages). The wheel's own transitive deps under
# /usr/local/lib/python3.x are not an R source in the skill, so they get no gate.
R_CANDIDATES = {FixType.OS_PACKAGE: [Pending.R_GATE], FixType.PYTHON_DISTRO: [Pending.R_GATE],
                FixType.PYTHON_BZT_TOOLS: [Pending.R_GATE], FixType.NPM_DIRECT: [Pending.R_GATE],
                FixType.NPM_OVERRIDE_NEWMAN: [Pending.R_GATE], FixType.NPM_OVERRIDE_MOCHA: [Pending.R_GATE],
                FixType.NPM_INTERNAL: [Pending.NPM_LOCKFILE]}
NODESOURCE = re.compile(r"nodesource\d*$")


def _fix_type(path: str, package_type: Optional[str] = None) -> Optional[FixType]:
    """The category-3 row for a Path (SKILL.md category 3 table), or None.
    `package_type` comes from taurus.json (the CSV never has empty paths): an empty path
    there is an OS package only when twistcli says so."""
    if "/root/.bzt/newman/node_modules/" in path:
        return FixType.NPM_OVERRIDE_NEWMAN
    if "/root/.bzt/selenium-taurus/mocha/node_modules/" in path:
        return FixType.NPM_OVERRIDE_MOCHA
    if re.search(r"/root/\.bzt/selenium-taurus/[^/]+/node_modules/", path):
        return FixType.NPM_DIRECT
    if re.match(r"/root/\.bzt/selenium-taurus/[^/]+\.jar$", path):
        return FixType.JARTOOL
    if NPM_INTERNAL in path:
        return FixType.NPM_INTERNAL
    if path.startswith("/usr/local/rbenv/") or path.startswith("/usr/local/lib/ruby/"):
        return FixType.RUBY_GEM
    if path.startswith("/usr/share/dotnet/"):
        return FixType.DOTNET_SDK
    if path.startswith("/root/.bzt/python-packages/"):
        return FixType.PYTHON_BZT_TOOLS
    if re.match(r"/usr/local/lib/python3[.\d]*/", path):
        return FixType.PYTHON_SETUPTOOLS_VENDORED if "/setuptools/_vendor/" in path else FixType.PYTHON_REQUIREMENTS
    if path.startswith("/usr/lib/python3/dist-packages/"):
        return FixType.PYTHON_DISTRO
    if path == "":
        return FixType.OS_PACKAGE if package_type in (None, "package") else None
    if path == "/var/lib/dpkg/status" or path.startswith(("/usr/lib/", "/lib/")):
        return FixType.OS_PACKAGE
    # SKILL.md "OS packages": a system package's path is also anywhere else in /usr/ or /bin/
    # (/usr/bin/, /usr/share/, ...). /usr/local/ is not apt's; a jar or Go binary there is not a package.
    if path.startswith(("/usr/", "/bin/")) and not path.startswith("/usr/local/") \
            and package_type in (None, "package"):
        return FixType.OS_PACKAGE
    return None


def classify(f: Finding) -> Classification:
    path, status = f.path, f.fix_status
    package_type = f.raw.get("packageType")
    versions = fixed_versions(status)
    is_fixed_in = status.startswith("fixed in")

    # ---- category 0: not fixable in a standard build (by kind / Fix Status)
    if path == "/usr/bin/k6" or path.startswith("/usr/bin/k6/"):
        return Classification(bucket=Bucket.NOT_ACTIONABLE, category="0", label=Label.K6_INTERNAL,
                              fixed_versions=versions, note="Go library compiled into the k6 binary")
    if path.startswith(DISTRO_PIP):
        return Classification(bucket=Bucket.NOT_ACTIONABLE, category="0", label=Label.DISTRO_PIP,
                              fixed_versions=versions, note="apt pip; noble cannot reach the fix")
    if is_fixed_in and versions and all(_ESM.search(v) for v in versions):
        return Classification(bucket=Bucket.NOT_ACTIONABLE, category="0", label=Label.UBUNTU_ESM,
                              fixed_versions=versions, pending=[Pending.UBUNTU_FEED],
                              note="only an Ubuntu Pro ESM fix is offered")
    if path.startswith(JVM) and is_fixed_in:
        installed = _major(f.version)
        majors = [_major(v) for v in versions]
        if installed is not None and majors and all(m is not None and m > installed for m in majors):
            if is_truncated(status):
                return Classification(bucket=Bucket.UNCLASSIFIED, category="?", fixed_versions=versions,
                                      note=f"Fix Status truncated: the hidden versions may include a "
                                           f"{installed}.x fix, so later-major-only is not proven")
            return Classification(bucket=Bucket.NOT_ACTIONABLE, category="0", label=Label.JDK_LATER_MAJOR,
                                  fixed_versions=versions, note=f"no {installed}.x fix; only later Java majors")

    # ---- category 1: JMeter / Gatling bundled (out of scope, monitor only)
    if JMETER in path or GATLING in path:
        return Classification(bucket=Bucket.NOT_ACTIONABLE, category="1", label=Label.JMETER_GATLING,
                              fixed_versions=versions)
    if JMETER_PLUGINS_MANAGER.match(path):
        # not in the skill's tables: the plugins manager jar is extracted to /tmp at build time;
        # closest rule is category 1 (it belongs to the JMeter install)
        return Classification(bucket=Bucket.NOT_ACTIONABLE, category="1", label=Label.JMETER_GATLING,
                              fixed_versions=versions, note="jmeter-plugins-manager temp copy (JMeter install)")

    # ---- category 2: .NET SDK component - fixable only if a servicing release fixes the flagged file
    if path.startswith(DOTNET_SDK):
        return Classification(bucket=Bucket.NOT_ACTIONABLE, category="2", label=Label.DOTNET_NO_SERVICING,
                              fix_type=FixType.DOTNET_SDK, fixed_versions=versions,
                              pending=[Pending.DOTNET_SERVICING],
                              note="provisional: an SDK servicing release may fix it (then X, SDK bump)"
                                   + ("; Fix Status truncated" if is_truncated(status) else ""))

    # ---- no released patch: display only, unless a later re-check proves a fix
    if not is_fixed_in:
        pending: List[Pending] = []
        if not f.cve_id.startswith("PRISMA-"):    # Prisma-proprietary ids: OSV can neither prove nor disprove
            ft = _fix_type(path, package_type)
            if ft is FixType.OS_PACKAGE and NODESOURCE.search(f.version):
                # not an Ubuntu-archive package: Prisma matches it against Ubuntu's nodejs entry,
                # so the Ubuntu feed would confirm Z for the wrong reason (SKILL.md step 15)
                pending = [Pending.NODEJS_UPSTREAM]
            elif ft in (FixType.OS_PACKAGE, FixType.PYTHON_DISTRO):
                pending = [Pending.UBUNTU_FEED]
            elif ft in (FixType.NPM_OVERRIDE_NEWMAN, FixType.NPM_OVERRIDE_MOCHA, FixType.NPM_DIRECT,
                        FixType.NPM_INTERNAL, FixType.PYTHON_BZT_TOOLS, FixType.PYTHON_REQUIREMENTS,
                        FixType.PYTHON_SETUPTOOLS_VENDORED, FixType.JARTOOL):
                pending = [Pending.OSV]
        return Classification(bucket=Bucket.NOT_ACTIONABLE, category="none", label=Label.NO_RELEASED_PATCH,
                              pending=pending, note=f"Fix Status: {status or 'empty'}")

    # ---- category 3: auto-fixable by Path (category-4 gate first where it applies)
    fix_type = _fix_type(path, package_type)
    if fix_type is None:
        return Classification(bucket=Bucket.UNCLASSIFIED, category="?", fixed_versions=versions,
                              note=f"no classification rule matches Path {path!r}")
    note = ""
    if fix_type is FixType.PYTHON_SETUPTOOLS_VENDORED:
        note = "vendored inside setuptools: only a setuptools bump clears it"
    return Classification(bucket=Bucket.FIXABLE, category="3", fix_type=fix_type, fixed_versions=versions,
                          pending=list(R_CANDIDATES.get(fix_type, [])), note=note)


# ----------------------------------------------------------------------------- counting

SEVERITY_ORDER = ["critical", "high", "medium", "low", "negligible", ""]


def count(pairs: Iterable[Tuple[Finding, Classification]]) -> Counts:
    pairs = list(pairs)
    x = {f.cve_id for f, c in pairs if c.bucket is Bucket.FIXABLE}
    unclassified = {f.cve_id for f, c in pairs if c.bucket is Bucket.UNCLASSIFIED} - x
    z_pairs = [(f, c) for f, c in pairs if c.bucket is Bucket.NOT_ACTIONABLE and f.cve_id not in x | unclassified]
    z_by_label: dict = {}
    for f, c in z_pairs:
        z_by_label.setdefault(c.label.value, set()).add(f.cve_id)
    # a CVE in two Z labels is counted once in Z, under the first label in vocabulary order
    seen, breakdown = set(), {}
    for label in [l.value for l in Label]:
        ids = z_by_label.get(label, set()) - seen
        if ids:
            breakdown[label] = len(ids)
            seen |= ids
    pending = Counter(p.value for _, c in pairs for p in c.pending)
    sev = Counter(f.severity for f, _ in pairs)
    # Y and R per distinct CVE, by the rule the report, Slack and the PR read (outcomes.cve_outcome):
    # fixed only when EVERY fixable copy was fixed this run; rebuild-clearable only when every copy
    # still open is (SKILL.md: R is what a rebuild actually clears - a copy left open keeps the CVE)
    by_cve: dict = {}
    for f, c in pairs:
        if c.bucket is Bucket.FIXABLE:
            by_cve.setdefault(f.cve_id, []).append(f if f.classification is c else
                                                   f.model_copy(update={"classification": c}))
    outcome = {cve: cve_outcome(rows) for cve, rows in by_cve.items()}
    y = {cve for cve, key in outcome.items() if key == "fixed"}
    r = {cve for cve, key in outcome.items() if key == "rebuild"}
    return Counts(
        fixable=len(x), fixed=len(y), rebuild_clearable=len(r), not_actionable=len(seen), unclassified=len(unclassified),
        z_breakdown=breakdown, pending=dict(pending), raw_total=len(pairs),
        raw_by_severity={s or "unassigned": sev[s] for s in SEVERITY_ORDER if sev.get(s)},
        provisional=bool(pending) or bool(unclassified),
    )


def table_order(pairs: Iterable[Tuple[Finding, Classification]]) -> List[Tuple[Finding, Classification]]:
    """critical -> high -> medium -> low/unassigned, then CVSS descending (SKILL.md step 5)."""
    rank = {s: i for i, s in enumerate(SEVERITY_ORDER)}
    return sorted(pairs, key=lambda p: (rank.get(p[0].severity, len(rank)), -(p[0].cvss or 0), p[0].cve_id))
