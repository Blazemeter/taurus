"""Scan acquisition: SKILL.md steps 1-4.

Every node takes (state, deps) and returns the dict of state fields it changes.
Waiting (queue, build) is a plain loop inside the node using deps.sleep: the run
cannot end early by "backgrounding" a wait, which is the failure the skill's polling
rules guard against.
"""
from __future__ import annotations

import re
from datetime import timedelta
from typing import Optional

from prisma_graph.clients import RegistryUnavailable, from_millis, is_transient
from prisma_graph.deps import Deps
from prisma_graph.scanparse import parse_csv, parse_json
from prisma_graph.state import Freshness, MasterBuild, RunState, ScanRef, ScanStatus

SCAN_FIELDS = "number,timestamp,result,building,actions[parameters[name,value]]"
MASTER_FIELDS = "number,timestamp,duration,result,building"
MASTER_BUILDS_CHECKED = 50
MAX_CONSECUTIVE_POLL_ERRORS = 10   # transient errors in a row (each GET already retried) before giving up


def _is_our_image(image_url: Optional[str], repository: str) -> bool:
    return bool(image_url) and (image_url.startswith(repository + ":") or image_url.startswith(repository + "@"))


def _image_url(build: dict) -> Optional[str]:
    for action in build.get("actions") or []:
        for param in (action or {}).get("parameters") or []:
            if param.get("name") == "IMAGE_URL":
                return param.get("value")
    return None


def _status(build: dict) -> ScanStatus:
    if build.get("building"):
        return ScanStatus.BUILDING
    return ScanStatus.SUCCESS if build.get("result") == "SUCCESS" else ScanStatus.FAILURE


def _scan_ref(build: dict, image_url: str) -> ScanRef:
    return ScanRef(image_url=image_url, status=_status(build), build_number=build["number"],
                   started_at=from_millis(build["timestamp"]) if build.get("timestamp") else None)


# ---------------------------------------------------------------- step 1

def check_credentials(state: RunState, deps: Deps) -> dict:
    missing = deps.credentials.missing("jenkins_username", "jenkins_token", "github_token")
    if missing:
        return {"stop_reason": "missing credentials: " + ", ".join(missing),
                "log": ["check_credentials: missing " + ", ".join(missing)]}
    return {"log": ["check_credentials: OK"]}


# ---------------------------------------------------------------- step 2

def find_valid_scan(state: RunState, deps: Deps) -> dict:
    """SKILL.md step 2: a valid scan is used; otherwise a running taurus scan is waited for;
    otherwise the run triggers a new one."""
    cfg = deps.config
    job = cfg.jenkins.scan_job

    if state.requested_scan is not None:
        build = deps.jenkins.build(job, state.requested_scan, SCAN_FIELDS)
        image_url = _image_url(build) or ""
        if not _is_our_image(image_url, cfg.image.repository):
            return {"stop_reason": f"--scan {state.requested_scan}: IMAGE_URL '{image_url}' is not a "
                                   f"{cfg.image.repository} scan",
                    "log": [f"find_valid_scan: scan #{state.requested_scan} is not a {cfg.image.repository} scan"]}
        scan = _scan_ref(build, image_url)
        if scan.status is ScanStatus.FAILURE:
            return _scan_failed(scan, build.get("result"), deps, "find_valid_scan")
        return {"scan": scan, "scan_valid": scan.status is ScanStatus.SUCCESS,
                "log": [f"find_valid_scan: using requested scan #{scan.build_number} ({image_url}, "
                        f"{scan.status.value}); age and push-time checks skipped"]}

    try:
        pushed_at = deps.registry.tag_last_updated(cfg.image.repository, cfg.image.tag)
    except Exception as exc:  # noqa: BLE001 - say clearly which service failed
        return {"stop_reason": f"Docker Hub: cannot read when {cfg.image.ref} was last pushed ({exc})",
                "log": [f"find_valid_scan: Docker Hub unavailable - {exc}"]}

    ours = sorted(((b, _image_url(b)) for b in deps.jenkins.builds(job, SCAN_FIELDS)
                   if _is_our_image(_image_url(b), cfg.image.repository)),
                  key=lambda b: b[0]["number"], reverse=True)
    log = [f"find_valid_scan: {cfg.image.ref} last pushed {pushed_at.isoformat()}"]

    # 1. the most recent successful scan of the tag, if it is valid
    latest = next(((b, u) for b, u in ours if u == cfg.image.ref and b.get("result") == "SUCCESS"), None)
    if latest is not None:
        scan = _scan_ref(*latest)
        after_push = scan.started_at > pushed_at
        fresh_enough = deps.now() - scan.started_at <= timedelta(hours=cfg.baseline.max_age_hours)
        if after_push and fresh_enough:
            log.append(f"find_valid_scan: latest scan #{scan.build_number} started {scan.started_at.isoformat()} - valid")
            return {"unstable_pushed_at": pushed_at, "scan": scan, "scan_valid": True, "log": log}
        reasons = ([] if after_push else ["ran before the last push"]) + \
                  ([] if fresh_enough else [f"older than {cfg.baseline.max_age_hours}h"])
        log.append(f"find_valid_scan: latest scan #{scan.build_number} started {scan.started_at.isoformat()} - "
                   f"not valid ({', '.join(reasons)})")
    else:
        log.append(f"find_valid_scan: no successful {cfg.image.ref} scan in the last 50 builds")

    # 2. no valid scan: a taurus scan already running is waited for (the shared job runs one at a time)
    if ours and ours[0][0].get("building"):
        scan = _scan_ref(*ours[0])
        log.append(f"find_valid_scan: scan #{scan.build_number} ({scan.image_url}) is already running; waiting for it")
        return {"unstable_pushed_at": pushed_at, "scan": scan, "scan_valid": False, "log": log}

    # 3. otherwise the router sends the run to trigger_scan
    return {"unstable_pushed_at": pushed_at, "scan": None, "scan_valid": False, "log": log}


# ---------------------------------------------------------------- step 3 (and the step-4 re-baseline)

def trigger_scan(state: RunState, deps: Deps) -> dict:
    cfg = deps.config
    rebaseline = state.freshness is Freshness.STALE
    image_url = f"{cfg.image.repository}@{state.image.manifest_digest}" if rebaseline else cfg.image.ref

    queue_url = deps.jenkins.trigger(cfg.jenkins.scan_job, {"IMAGE_URL": image_url})   # guarded
    update = {"scan": ScanRef(image_url=image_url, status=ScanStatus.QUEUED, queue_url=queue_url),
              "scan_valid": False,
              "log": [f"trigger_scan: queued a {'re-baseline ' if rebaseline else ''}scan of {image_url} ({queue_url})"]}
    if rebaseline:
        update.update({"rebaselined": True, "freshness": Freshness.UNKNOWN, "scan_image_id": None, "findings": []})
    return update


def poll_scan(state: RunState, deps: Deps) -> dict:
    """Wait for the scan: queue item -> build number -> finished build. A transient error
    (each GET is already retried) counts as "not finished yet"; the queue timeout and the
    hung deadline still apply, and too many errors in a row stop the run with a reason."""
    cfg, job = deps.config, deps.config.jenkins.scan_job
    scan = state.scan
    log = []
    errors = 0

    if scan.status is ScanStatus.QUEUED:
        waited = 0.0
        while True:
            try:
                item = deps.jenkins.queue_item(scan.queue_url)
                errors = 0
            except Exception as exc:  # noqa: BLE001
                if not is_transient(exc):
                    raise
                errors += 1
                item = {}
                if errors >= MAX_CONSECUTIVE_POLL_ERRORS:
                    return _poll_gave_up(scan, exc, log)
            if item.get("cancelled"):
                return {"stop_reason": f"scan of {scan.image_url} was cancelled in the Jenkins queue",
                        "log": log + ["poll_scan: queue item cancelled"]}
            number = (item.get("executable") or {}).get("number")
            if number:
                scan = scan.model_copy(update={"build_number": number, "status": ScanStatus.BUILDING})
                log.append(f"poll_scan: scan #{number} started; waiting for it to finish")
                break
            if waited >= cfg.polling.queue_timeout_s:
                return {"scan": scan, "stop_reason": f"scan of {scan.image_url} still queued after "
                                                     f"{int(waited)}s ({scan.queue_url})",
                        "log": log + ["poll_scan: gave up waiting in the queue"]}
            deps.sleep(cfg.polling.queue_interval_s)
            waited += cfg.polling.queue_interval_s

    errors = 0
    while True:
        try:
            build = deps.jenkins.build(job, scan.build_number, "number,timestamp,result,building")
            errors = 0
        except Exception as exc:  # noqa: BLE001
            if not is_transient(exc):
                raise
            errors += 1
            if errors >= MAX_CONSECUTIVE_POLL_ERRORS:
                return _poll_gave_up(scan, exc, log)
            deps.sleep(cfg.polling.scan_interval_s)
            continue
        scan = _scan_ref(build, scan.image_url).model_copy(update={"queue_url": scan.queue_url})
        if scan.status is ScanStatus.SUCCESS:
            return {"scan": scan, "scan_valid": True, "log": log + [f"poll_scan: scan #{scan.build_number} SUCCESS"]}
        if scan.status is ScanStatus.FAILURE:
            return _scan_failed(scan, build.get("result"), deps, "poll_scan", log)
        if (deps.now() - scan.started_at).total_seconds() > cfg.polling.scan_hung_after_s:
            # never abort it: the job is shared with other teams
            hung = scan.model_copy(update={"status": ScanStatus.HUNG,
                                           "console_url": deps.jenkins.console_url(job, scan.build_number)})
            note = f"scan #{hung.build_number} hung, no current baseline - {hung.console_url}"
            return {"scan": hung, "stop_reason": note, "no_pr_note": note, "log": log + [f"poll_scan: {note}"]}
        deps.sleep(cfg.polling.scan_interval_s)


def _poll_gave_up(scan: ScanRef, exc: BaseException, log: list) -> dict:
    where = f"scan #{scan.build_number}" if scan.build_number else f"queued scan {scan.queue_url}"
    reason = (f"lost contact with Jenkins while waiting for {where} "
              f"({MAX_CONSECUTIVE_POLL_ERRORS} errors in a row, last: {exc}); it was not aborted")
    return {"scan": scan, "stop_reason": reason, "log": log + [f"poll_scan: {reason}"]}


def _scan_failed(scan: ScanRef, result: Optional[str], deps: Deps, node: str, log=None) -> dict:
    """A FAILURE with the .json artifact archived is still a usable scan (the CSV post-step can
    crash after twistcli succeeded); ABORTED/UNSTABLE/other results, or no artifact, stop the run."""
    job = deps.config.jenkins.scan_job
    if result == "FAILURE" and deps.jenkins.artifact_text(job, scan.build_number, f"{scan.artifact_stem}.json") is not None:
        ok = scan.model_copy(update={"status": ScanStatus.SUCCESS})
        return {"scan": ok, "scan_valid": True,
                "log": (log or []) + [f"{node}: scan #{scan.build_number} ended FAILURE but archived "
                                      f"{scan.artifact_stem}.json; using it"]}
    failed = scan.model_copy(update={"console_url": deps.jenkins.console_url(job, scan.build_number)})
    note = f"scan #{failed.build_number} failed, no current baseline - {failed.console_url}"   # SKILL.md step 2 wording
    return {"scan": failed, "stop_reason": note, "no_pr_note": note,
            "log": (log or []) + [f"{node}: scan #{failed.build_number} ended {result or 'without a result'} - {note}"]}


# ---------------------------------------------------------------- step 4

def fetch_scan(state: RunState, deps: Deps) -> dict:
    job, scan = deps.config.jenkins.scan_job, state.scan
    text = deps.jenkins.artifact_text(job, scan.build_number, f"{scan.artifact_stem}.csv")
    findings, image_ids = parse_csv(text) if text is not None else ([], set())
    if findings:
        source = f"{scan.artifact_stem}.csv"
        if len(image_ids) > 1:
            return {"stop_reason": f"scan #{scan.build_number}: CSV has several Image IDs {sorted(image_ids)}",
                    "log": [f"fetch_scan: several Image IDs in {source}"]}
        image_id = next(iter(image_ids), None)
    else:
        text = deps.jenkins.artifact_text(job, scan.build_number, f"{scan.artifact_stem}.json")
        if text is None:
            return {"stop_reason": f"scan #{scan.build_number} has neither {scan.artifact_stem}.csv nor .json",
                    "log": ["fetch_scan: no scan artifact"]}
        findings, image_id = parse_json(text)
        source = (f"{scan.artifact_stem}.json ({'CSV missing' if text is None else 'CSV empty'}; "
                  "paths joined from the package list)")
    return {"findings": findings, "scan_image_id": image_id,
            "log": [f"fetch_scan: {len(findings)} findings from scan #{scan.build_number} {source}, "
                    f"Image ID {image_id}"]}


def freshness_gate(state: RunState, deps: Deps) -> dict:
    cfg = deps.config
    try:
        image = deps.registry.image(cfg.image.repository, cfg.image.tag)
    except RegistryUnavailable as exc:
        msg = f"freshness INCONCLUSIVE - registry digest could not be resolved ({exc})"
        return {"freshness": Freshness.INCONCLUSIVE, "caveats": [msg], "log": [f"freshness_gate: {msg}"]}

    update = {"image": image}
    if not state.scan_image_id:
        msg = "freshness INCONCLUSIVE - the scan artifact has no Image ID"
        update.update({"freshness": Freshness.INCONCLUSIVE, "caveats": [msg], "log": [f"freshness_gate: {msg}"]})
        return update

    if state.scan_image_id == image.config_digest:
        update.update({"freshness": Freshness.FRESH,
                       "log": [f"freshness_gate: fresh - scan Image ID matches registry config {image.config_digest}"]})
        return update

    detail = f"scan saw {state.scan_image_id}, registry {cfg.image.ref} is config {image.config_digest}"
    update["freshness"] = Freshness.STALE
    if state.rebaselined:
        update.update({"stop_reason": f"still stale after the re-scan by digest ({detail})",
                       "log": [f"freshness_gate: still stale after re-baseline - {detail}"]})
    else:
        update["log"] = [f"freshness_gate: stale - {detail}; re-scanning {cfg.image.repository}@{image.manifest_digest}"]
    return update


_PUSH_LINE = re.compile(r"(?:^|\s)unstable: digest: (sha256:[0-9a-f]{64})", re.MULTILINE)


def identify_master_build(state: RunState, deps: Deps) -> dict:
    """The taurus-community-master build whose window contains the image's `created` time
    and whose log pushed `unstable` at the registry's digest. Its start is the R date reference."""
    image = state.image
    if image is None or image.created is None:
        msg = "master build unknown (no image `created` time): R evidence and provenance inconclusive"
        return {"caveats": [msg], "log": [f"identify_master_build: {msg}"]}

    job = deps.config.jenkins.master_job
    now = deps.now()
    candidates = []
    for b in deps.jenkins.builds(job, MASTER_FIELDS, limit=MASTER_BUILDS_CHECKED):
        start = from_millis(b["timestamp"])
        end = now if b.get("building") else from_millis(b["timestamp"] + b.get("duration", 0))
        if start <= image.created <= end:
            candidates.append((b["number"], start, end))
    if not candidates:
        msg = (f"none of the last {MASTER_BUILDS_CHECKED} {job} builds has a window containing the image's "
               f"created time {image.created.isoformat()}: the image may not be a master build; "
               "R evidence and provenance inconclusive")
        return {"caveats": [msg], "log": [f"identify_master_build: {msg}"]}

    wanted = {d for d in (image.manifest_digest, image.index_digest) if d}
    for number, start, end in sorted(candidates, reverse=True):
        pushed = set(_PUSH_LINE.findall(deps.jenkins.console_text(job, number)))
        if pushed & wanted:
            return {"master_build": MasterBuild(number=number, started_at=start, finished_at=end),
                    "log": [f"identify_master_build: {job} #{number} (started {start.isoformat()}) "
                            f"pushed unstable at {image.manifest_digest}"]}
    msg = (f"{job} builds {[c[0] for c in candidates]} cover the created time but none pushed unstable at "
           f"{image.manifest_digest} (another job may have pushed it): R evidence and provenance inconclusive")
    return {"caveats": [msg], "log": [f"identify_master_build: {msg}"]}
