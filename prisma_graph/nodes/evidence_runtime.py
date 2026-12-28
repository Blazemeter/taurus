"""Phase 3c: Node.js (NodeSource) and .NET SDK evidence."""
from __future__ import annotations

import tempfile
from pathlib import Path

from prisma_graph.deps import Deps
from prisma_graph.evidence.runtimes import (DOTNET_RELEASES, NodeSources, deps_json_version,
                                            dotnet_sdk_version, flagged_file_in_tarball, newer_releases,
                                            node_major_from_dockerfile, nodesource_upstream, same_major_fix,
                                            satisfies, sdk_tarball)
from prisma_graph.evidence.versions import compare, fixing_version, major
from prisma_graph.nodes.evidence import _err, _waiting, resolve, when, window_detail
from prisma_graph.state import Bucket, FixType, Label, Pending, RunState


# ---------------------------------------------------------------------------------- Node.js

def nodejs_upstream(state: RunState, deps: Deps) -> dict:
    rows = [f for f in state.findings if _waiting(f, Pending.NODEJS_UPSTREAM)]
    if not rows:
        return {"log": ["nodejs_upstream: nothing to check"]}
    node = NodeSources(deps.web)
    dockerfile_major = node_major_from_dockerfile(deps.read_repo_file("Dockerfile"))
    build = state.master_build
    out, tally = [], {}
    for f in state.findings:
        if f in rows:
            try:
                f = _node_verdict(f, node, dockerfile_major, build)
            except Exception as exc:  # noqa: BLE001 - includes RangeError (an unparsable advisory range)
                f = resolve(f, Pending.NODEJS_UPSTREAM, "inconclusive", f"Node.js check failed: {_err(exc)}",
                            missing=True)
            v = f.classification.evidence[-1].verdict
            tally[v] = tally.get(v, 0) + 1
        out.append(f)
    return {"findings": out, "log": ["nodejs_upstream: " + ", ".join(f"{k} {v}" for k, v in sorted(tally.items()))]}


def _node_verdict(f, node: NodeSources, dockerfile_major, build):
    kind = Pending.NODEJS_UPSTREAM
    installed = nodesource_upstream(f.version)
    adv = node.advisory(f.cve_id)
    src = ["nodejs/security-wg vuln/core/index.json"]
    if installed is None or adv is None:
        return resolve(f, kind, "inconclusive", f"{f.cve_id} is not in the Node.js security-wg index" if adv is None
                       else f"{f.version} is not a NodeSource version", src, missing=True)
    vulnerable, patched = adv.get("vulnerable") or "", adv.get("patched") or ""
    if patched and satisfies(installed, patched):
        return resolve(f, kind, "already-patched", f"Node.js {installed} is already patched ({patched}): a Prisma "
                       "false positive", src, note="suppression candidate (installed Node.js is past the fix)")
    if vulnerable and not satisfies(installed, vulnerable):
        return resolve(f, kind, "already-patched", f"Node.js {installed} is outside the vulnerable range "
                       f"({vulnerable}): a Prisma false positive", src,
                       note="suppression candidate (Node.js line not affected)")
    node_major = int(installed.split(".")[0])
    fix = same_major_fix(patched, node_major)
    if fix is None:
        return resolve(f, kind, "no-fix", f"no {node_major}.x fix ({patched}); only a later Node.js major fixes it: "
                       "manual (ARG NODE_VERSION bump)", src, note="manual: needs a Node.js major bump")
    if fix not in node.nodesource_versions(node_major):
        return resolve(f, kind, "no-fix", f"Node.js {fix} fixes it but deb.nodesource.com node_{node_major}.x does "
                       "not carry it yet", src)
    fixable = dict(bucket=Bucket.FIXABLE, category="3", fix_type=FixType.OS_PACKAGE, fixed_versions=[fix])
    released = node.released(fix)
    if build is None or released is None or dockerfile_major != node_major:
        return resolve(f, kind, "inconclusive", f"Node.js {fix} on NodeSource fixes it; the date test cannot run "
                       "(unknown build, release date, or NODE_VERSION mismatch)", src,
                       label=Label.INCONCLUSIVE, missing=True, **fixable)
    w = when(released, build)       # nodejs.org gives a date only: midnight UTC of the release day
    if w == "after":
        return resolve(f, kind, "rebuild-clearable", f"Node.js {fix} was released {released.date()}, after the image "
                       f"was pushed; the unpinned `apt-get install -y nodejs` picks it up", src,
                       label=Label.REBUILD_CLEARABLE, **fixable)
    if w == "window":
        return resolve(f, kind, "inconclusive", window_detail(f"Node.js {fix}", released, build), src,
                       label=Label.INCONCLUSIVE, window=True, **fixable)
    return resolve(f, kind, "inconclusive", f"Node.js {fix} was released {released.date()}, before the build started, "
                   f"yet the image runs {installed}: investigate", src, label=Label.INCONCLUSIVE, **fixable)


# ---------------------------------------------------------------------------------- .NET SDK

def dotnet_servicing(state: RunState, deps: Deps) -> dict:
    rows = [f for f in state.findings if _waiting(f, Pending.DOTNET_SERVICING)]
    if not rows:
        return {"log": ["dotnet_servicing: nothing to check"]}
    current = dotnet_sdk_version(deps.read_repo_file("Dockerfile"))
    out, tally, tarballs = [], {}, {}
    try:
        channel = ".".join(current.split(".")[:2])
        newer = newer_releases(deps.web.get_json(DOTNET_RELEASES.format(channel=channel)), current)
        setup_error = None if newer is not None else f"SDK {current} is not a primary SDK in releases.json"
    except Exception as exc:  # noqa: BLE001
        newer, setup_error = None, f"releases.json: {_err(exc)}"
    deps.scratch_dir.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix="prisma-graph-dotnet-", dir=deps.scratch_dir) as tmp:
        for f in state.findings:
            if f in rows:
                try:
                    if setup_error:
                        f = resolve(f, Pending.DOTNET_SERVICING, "inconclusive", setup_error)
                    else:
                        f = _dotnet_verdict(f, deps, current, newer, tarballs, Path(tmp))
                except Exception as exc:  # noqa: BLE001
                    f = resolve(f, Pending.DOTNET_SERVICING, "inconclusive", f".NET check failed: {_err(exc)}")
                v = f.classification.evidence[-1].verdict
                tally[v] = tally.get(v, 0) + 1
            out.append(f)
    return {"findings": out, "log": ["dotnet_servicing: " + ", ".join(f"{k} {v}" for k, v in sorted(tally.items()))]}


def _dotnet_verdict(f, deps, current, newer, tarballs, tmp: Path):
    kind = Pending.DOTNET_SERVICING
    naming = [r for r in newer if f.cve_id in {c["cve-id"] for c in r.get("cve-list", [])}]
    src = [f"releases.json newer than SDK {current}"]
    if not naming:
        return resolve(f, kind, "no-fix", f"no .NET release newer than SDK {current} names {f.cve_id} "
                       f"({len(newer)} newer release(s) checked)", src)
    latest = newer[0]                                   # the bump always goes to the latest release
    url, sdk = sdk_tarball(latest)
    if url not in tarballs:
        dest = tmp / f"dotnet-sdk-{sdk}.tar.gz"
        deps.web.download(url, dest)
        tarballs[url] = dest
    deps_json = flagged_file_in_tarball(tarballs[url], f.path, sdk)
    src.append(url)
    if deps_json is None:
        return resolve(f, kind, "inconclusive", f"SDK {sdk} does not contain the flagged file re-rooted from {f.path}",
                       src)
    shipped = deps_json_version(deps_json, f.package)
    listed = [v for v in f.classification.fixed_versions if major(v) == major(shipped or "0")]
    # newer than the image, and - when the advisory lists a fix for this line - at least that fix
    if shipped is not None and compare(shipped, f.version) == 1 and \
            (not listed or fixing_version(shipped, f.classification.fixed_versions)):
        return resolve(f, kind, "fix-found", f"SDK {sdk} (release {latest['release-version']}) names {f.cve_id} and "
                       f"ships {f.package} {shipped} in that file (image: {f.version})", src,
                       bucket=Bucket.FIXABLE, category="3", label=None, fixed_versions=[shipped],
                       note=f".NET SDK bump to {sdk}")
    return resolve(f, kind, "no-fix", f"SDK {sdk} names {f.cve_id} but still ships {f.package} {shipped} in that "
                   f"file: monitor", src, note="servicing release names the CVE but ships the old version in this file")
