"""Phase 3b: the Ubuntu feed re-check and the OS-package rebuild-clearable (R) gate.

R gate = SKILL.md "OS packages" step 0: (a) prove provenance - every binary of the source
that is in the image must be covered by an unpinned install (a Dockerfile apt-get, an
automatic dependency, or a tool's own apt-get, all visible in the --no-cache master build
log), or come from the base image; (b) then the date test against the image's BUILD START.
Bias every ambiguity toward changing nothing: inconclusive, never a pin.
"""
from __future__ import annotations

from datetime import datetime
from typing import Dict, List, Optional

from prisma_graph.classify import _fix_type, scanner_has_fix
from prisma_graph.deps import Deps
from prisma_graph.evidence import dpkg
from prisma_graph.evidence.ubuntu import (BuildLog, Launchpad, UbuntuFeed, base_image_versions, dependency_drag,
                                          pinned_in, tag_pushed)
from prisma_graph.nodes.evidence import _err, _waiting, resolve, when, window_detail
from prisma_graph.state import Bucket, FixType, Label, Pending, RunState

FIX_POCKETS = ("security", "updates")


# ---------------------------------------------------------------------------------- feed


def ubuntu_feed_recheck(state: RunState, deps: Deps, recheck: bool = False) -> dict:
    """`recheck`: the pre-PR re-check. It reads the first pass's cache but reuses only answers younger
    than `ubuntu_feed_recheck_max_age_s`: a feed can publish a fix while the run fixes and builds,
    and a run that ended early (nothing to fix) should not spend another full budget re-asking what
    it asked minutes ago - only the older and the unresolved CVEs are asked again."""
    rows = [f for f in state.findings if _waiting(f, Pending.UBUNTU_FEED)]
    if not rows:
        return {"log": ["ubuntu_feed_recheck: nothing to re-check"]}
    scope = f"scan-{state.scan.build_number if state.scan else 'unknown'}"
    ev = deps.config.evidence
    age = {"max_age_s": ev.ubuntu_feed_recheck_max_age_s} if recheck else {}
    feed = UbuntuFeed(deps.web, deps.scratch_dir / "ubuntu-feed-cache.json", scope,
                      workers=ev.ubuntu_feed_workers, budget_s=ev.ubuntu_feed_budget_s, **age)
    statuses, unresolved, note = feed.statuses([f.cve_id for f in rows])
    reused = feed.reused
    out, promoted, patched, inconclusive, no_fix = [], 0, 0, 0, 0
    for f in state.findings:
        if not _waiting(f, Pending.UBUNTU_FEED):
            out.append(f)
            continue
        src = [f"ubuntu.com/security/cves/{f.cve_id}.json (noble)"]
        if f.cve_id not in statuses:
            inconclusive += 1
            out.append(resolve(f, Pending.UBUNTU_FEED, "inconclusive",
                               f"Ubuntu feed lookup did not resolve ({note or 'failed'}); stays as Prisma reports it",
                               src, note=(f.classification.note + "; feed re-check INCONCLUSIVE").lstrip("; ")))
            continue
        entry = statuses[f.cve_id].get(f.package)
        if entry is None:
            # the feed says nothing about this package: no evidence either way
            inconclusive += 1
            out.append(resolve(f, Pending.UBUNTU_FEED, "inconclusive",
                               f"the feed has no noble entry for {f.package}; stays as Prisma reports it", src))
            continue
        status, version, pocket = entry["status"], entry["version"], entry["pocket"]
        if status == "not-affected":
            out.append(resolve(f, Pending.UBUNTU_FEED, "no-fix", f"noble: not-affected - a Prisma suppression "
                               f"candidate, not a fix", src, note="suppression candidate (feed: not-affected)"))
        elif status == "released" and pocket in FIX_POCKETS and version and not dpkg.is_esm(version):
            if dpkg.compare(f.version, version) >= 0:
                patched += 1
                out.append(resolve(f, Pending.UBUNTU_FEED, "already-patched",
                                   f"noble released {version} ({pocket}); installed {f.version} is already at or "
                                   f"above it - a Prisma false positive", src,
                                   note="suppression candidate (installed >= Ubuntu's fixed version)"))
            elif not scanner_has_fix(f.fix_status):
                # vulnerability_history.md: a Prisma-`needed` row is never R. The scanner has no fixed
                # version, so it flags the row at every version: the rebuild (or an apt line) installs
                # Ubuntu's fix and the scan still reports it (branch build #606: tar, cups, libxi).
                no_fix += 1
                fix_type = _fix_type(f.path, f.raw.get("packageType")) or FixType.OS_PACKAGE
                out.append(resolve(f, Pending.UBUNTU_FEED, "scanner-no-fix",
                                   f"noble released {version} in {pocket}, above the installed {f.version}, but "
                                   f"Prisma reads '{f.fix_status or 'no status'}': it flags every version until it "
                                   "records the fix, so neither a rebuild nor a code change clears it", src,
                                   bucket=Bucket.FIXABLE, category="3", label=Label.NOT_LANDED, fix_type=fix_type,
                                   fixed_versions=[version], pending=[], scanner_no_fix=True,
                                   note=f"suppression candidate (Ubuntu fixed it in {version}; Prisma reads "
                                        f"'{f.fix_status or 'no status'}')"))
            else:
                promoted += 1
                fix_type = _fix_type(f.path, f.raw.get("packageType")) or FixType.OS_PACKAGE
                out.append(resolve(f, Pending.UBUNTU_FEED, "fix-found",
                                   f"noble released {version} in {pocket} (Prisma: '{f.fix_status}')", src,
                                   bucket=Bucket.FIXABLE, category="3", label=None, fix_type=fix_type,
                                   fixed_versions=[version], pending=[Pending.R_GATE],
                                   note="Prisma's feed lags Ubuntu's; the category-4 gate decides next"))
        else:
            out.append(resolve(f, Pending.UBUNTU_FEED, "no-fix",
                               f"noble: {status}{f' {version}' if version else ''}{f' ({pocket})' if pocket else ''}",
                               src))
    caveats = []
    if unresolved:
        caveats.append(f"Ubuntu feed: {len(set(unresolved))} CVEs could not be resolved ({note}); their rows are "
                       "counted as Prisma reports them and are INCONCLUSIVE, not proven unfixable")
    return {"findings": out, "caveats": caveats,
            "log": [f"ubuntu_feed_recheck: {len(set(f.cve_id for f in rows))} CVEs"
                    + (f" ({reused} reused from the cache, under 30 min old)" if recheck and reused else "")
                    + f", {promoted} rows now fixable, {patched} already patched (false positives), "
                    + (f"{no_fix} fixed by Ubuntu but with no fix in Prisma's record (suppression candidates), "
                       if no_fix else "")
                    + f"{inconclusive} inconclusive"]}


# ---------------------------------------------------------------------------------- OS R gate

def os_r_gate(state: RunState, deps: Deps) -> dict:
    rows = [f for f in state.findings if _waiting(f, Pending.R_GATE, {FixType.OS_PACKAGE, FixType.PYTHON_DISTRO})]
    if not rows:
        return {"log": ["os_r_gate: nothing to check"]}
    gate = _OsGate(state, deps)
    out, tally = [], {}
    for f in state.findings:
        if f in rows:
            try:
                f = gate.decide(f)
            except Exception as exc:  # noqa: BLE001
                f = resolve(f, Pending.R_GATE, "inconclusive", f"gate failed: {_err(exc)}", label=Label.INCONCLUSIVE,
                            missing=True)
            v = f.classification.evidence[-1].verdict
            tally[v] = tally.get(v, 0) + 1
        out.append(f)
    return {"findings": out, "log": ["os_r_gate: " + ", ".join(f"{k} {v}" for k, v in sorted(tally.items()))]}


class _OsGate:
    def __init__(self, state: RunState, deps: Deps):
        self.deps = deps
        self.build = state.master_build
        self.lp = Launchpad(deps.web)
        self._log: Optional[BuildLog] = None
        self._base: Dict[str, Dict[str, str]] = {}

    def log(self) -> Optional[BuildLog]:
        if self._log is None and self.build is not None:
            self._log = BuildLog(self.deps.jenkins.console_text(self.deps.config.jenkins.master_job, self.build.number))
        return self._log

    def decide(self, f):
        kind = Pending.R_GATE
        inconclusive = dict(label=Label.INCONCLUSIVE)
        missing = dict(label=Label.INCONCLUSIVE, missing=True)    # a lookup failed or a fact is unknown
        window = dict(label=Label.INCONCLUSIVE, window=True)      # the fix was published inside the build window
        if f.classification.fix_type is FixType.PYTHON_DISTRO:
            return resolve(f, kind, "inconclusive", "distro-Python provenance needs the Debian package name behind "
                           f"{f.path}; not automated yet", **missing)
        if self.build is None:
            return resolve(f, kind, "inconclusive", "the master build that produced the image is unknown", **missing)
        log = self.log()
        if not log.complete:
            return resolve(f, kind, "inconclusive", f"master #{self.build.number} log is missing or incomplete",
                           **missing)
        fixed = next((v for v in f.classification.fixed_versions if not dpkg.is_esm(v)), None)
        if fixed is None:
            return resolve(f, kind, "inconclusive", "no non-ESM fixed version to test against", **missing)
        binaries = self.lp.binaries(f.package)
        if binaries is None:
            return resolve(f, kind, "inconclusive", f"{f.package} is not a noble source in the Ubuntu archive",
                           **missing)

        logged, removed = {}, set()
        for b in binaries:
            ev = log.events(b)
            if ev and ev[-1][0] == "removed":
                removed.add(b)
            elif ev:
                last = [e for e in ev if e[0] in ("setup", "current")][-1]
                logged[b] = last
        unlogged = [b for b in binaries if b not in logged and b not in removed]
        base = self._base_versions(unlogged) if unlogged else {}
        in_image = list(logged) + list(base)
        if not in_image:
            return resolve(f, kind, "inconclusive", f"no binary of {f.package} is in the build log or ubuntu:24.04",
                           **missing)

        # the steps that installed the row (settle_rebuild: could a cached branch layer hold it?); none
        # when a binary comes from ubuntu:24.04, whose layer a branch build always may reuse
        steps = dict(install_steps=sorted({step for _, step, _ in logged.values()}) if not base else [])
        found = dict(binaries=sorted(in_image), **steps)    # recorded on R too: a judge's needs-fix needs them
        pins = {b: step for b, (_, step, _) in logged.items() if pinned_in(step, b)}
        if pins:
            # SKILL.md step 1: the fixed version must exist in a noble pocket before the pin moves to it
            src = [f"master #{self.build.number} log", f"launchpad getPublishedBinaries <pinned binary> {fixed}"]
            where = "; ".join(f"{b} in step: {step[:120]}" for b, step in sorted(pins.items()))
            absent = [b for b in sorted(pins) if not self.lp.in_noble_pocket(b, fixed)]
            if absent:
                return resolve(f, kind, "inconclusive", f"installed with an exact pin ({where}), but no noble pocket "
                               f"publishes {', '.join(absent)} {fixed}: the pin cannot be raised to it", src,
                               **missing)
            return resolve(f, kind, "needs-fix", f"installed with an exact pin ({where}): not covered by an unpinned "
                           f"line; raise the pin to {fixed} (published in a noble pocket)", src,
                           binaries=sorted(pins), pins=pins)
        base_stale = {b: v for b, v in base.items() if dpkg.compare(v, fixed) < 0}
        if base_stale:
            drag = dependency_drag(self.deps.run, list(logged), list(base_stale)) if logged else {}
            still = [b for b in base_stale if not (b in drag and dpkg.compare(drag[b], fixed) >= 0)]
            if still:
                return resolve(f, kind, "needs-fix",
                               f"{', '.join(still)} come from ubuntu:24.04 at {', '.join(base_stale[b] for b in still)} "
                               f"(below {fixed}) and no unpinned install upgrades them: add to the --only-upgrade list",
                               [f"docker run ubuntu:24.04 dpkg-query; master #{self.build.number} log"],
                               binaries=still)
        base_fresh = [b for b in base if b not in base_stale]

        start, details, src = self.build.started_at, [], [f"master #{self.build.number} log"]
        # every evidence row that applies must say "after the push"; any window/before -> not R
        if base_fresh:
            pushed = tag_pushed(self.deps.web)
            src.append("hub.docker.com library/ubuntu:24.04")
            if pushed is None:
                return resolve(f, kind, "inconclusive", "ubuntu:24.04 push time unavailable", src, **missing)
            w = when(pushed, self.build)
            if w == "window":
                return resolve(f, kind, "inconclusive", window_detail("ubuntu:24.04", pushed, self.build), src,
                               **window)
            if w == "before":
                return resolve(f, kind, "inconclusive", f"ubuntu:24.04 already shipped the fix when the build started "
                               f"({pushed.isoformat()}), yet the image is flagged: investigate", src, **inconclusive)
            details.append(f"ubuntu:24.04 now ships {', '.join(f'{b} {base[b]}' for b in base_fresh)} and was pushed "
                           f"{pushed.isoformat()}, after the image was pushed")
            if not logged:
                return resolve(f, kind, "rebuild-clearable", "; ".join(details), src, label=Label.REBUILD_CLEARABLE,
                               **found)

        # covered by unpinned apt installs: Launchpad publish date of the fixed version vs build start
        probe = next(iter(logged))
        published = self.lp.published(probe, fixed)
        src.insert(0, f"launchpad getPublishedBinaries {probe} {fixed}")
        if published is None:
            return resolve(f, kind, "inconclusive", f"Launchpad has no publication of {probe} {fixed}", src,
                           **missing)
        w = when(published, self.build)
        if w == "window":
            return resolve(f, kind, "inconclusive", window_detail(f"{probe} {fixed}", published, self.build), src,
                           **window, **steps)
        if w == "after":
            details.insert(0, f"{probe} {fixed} was published {published.isoformat()}, after the image was pushed; "
                              f"{probe} is installed unpinned (step: {logged[probe][1][:80]})")
            return resolve(f, kind, "rebuild-clearable", "; ".join(details), src, label=Label.REBUILD_CLEARABLE,
                           **found)
        logged_version = logged[probe][2]
        return resolve(f, kind, "inconclusive",
                       f"{probe} {fixed} was published {published.isoformat()}, before the build started, and the "
                       f"package is covered (logged {logged_version}, fixed {fixed}, scanned {f.version}): something "
                       f"other than staleness holds it back - investigate, add no entry", src, **inconclusive, **steps)

    def _base_versions(self, binaries: List[str]) -> Dict[str, str]:
        key = " ".join(binaries)
        if key not in self._base:
            self._base[key] = base_image_versions(self.deps.run, binaries)
        return self._base[key]
