"""Code checks that a fix target exists, before the edit agent writes it (phase 9 finding: a
model asked to bump Ruby to a release that does not exist did so, and nothing stopped it).

The .NET SDK target is already checked against Microsoft's release metadata (fixing._facts).
These cover the other agent recipes:
- Ruby version bump: ruby-build has the version, and that Ruby bundles a fixed version of the gem
  (SKILL.md Ruby step 1: "Check what a candidate Ruby bundles before writing any gem install").
- Ruby gem install: rubygems.org publishes that gem version.
- JarTool bump: Maven Central has that artifact version.

Each raises TargetMissing with the reason; a lookup that cannot be made also raises (a version
the run cannot confirm is not written).
"""
from __future__ import annotations

import json
import re
from typing import Iterable, Optional

from prisma_graph.evidence.versions import fixing_version

RUBY_BUILD = "https://api.github.com/repos/rbenv/ruby-build/contents/share/ruby-build/{version}"
RUBY_SRC = "https://raw.githubusercontent.com/ruby/ruby/{tag}/{path}"
RUBYGEMS = "https://rubygems.org/api/v1/versions/{gem}.json"
MAVEN = "https://repo1.maven.org/maven2/{group}/{artifact}/{version}/{artifact}-{version}.pom"
_VERSION_RB = re.compile(r"""\bVERSION\s*=\s*["']([^"']+)["']""")
_REMOTE_PATH = re.compile(r"""REMOTE_PATH\s*=\s*["']([^"']+)["']""")


class TargetMissing(RuntimeError):
    pass


def _get(web, url: str) -> Optional[bytes]:
    """The body, or None for a 404. Only api.github.com gets the token (WebClient's rule)."""
    try:
        return web.get_bytes(url, ok_404=True, authenticated=url.startswith("https://api.github.com/"))
    except Exception as exc:  # noqa: BLE001
        raise TargetMissing(f"cannot check {url}: {type(exc).__name__}: {exc}"[:300]) from exc


def ruby_tag(version: str) -> str:
    """Ruby's git tag: v3_4_12 for 3.x, v4.0.9 for 4.x and later (SKILL.md Ruby step 1)."""
    return "v" + re.sub(r"[.\-]", "_", version) if version.startswith(("2.", "3.")) else f"v{version}"


def bundled_gem_version(web, ruby: str, gem: str) -> Optional[str]:
    """The version of `gem` a Ruby release ships, as a default gem or a bundled gem."""
    tag = ruby_tag(ruby)
    for path in (f"lib/{gem}/version.rb", f"ext/{gem}/lib/{gem}/version.rb", f"lib/{gem}.rb"):
        body = _get(web, RUBY_SRC.format(tag=tag, path=path))
        if body is not None:
            m = _VERSION_RB.search(body.decode("utf-8", "replace"))
            if m:
                return m.group(1)
    body = _get(web, RUBY_SRC.format(tag=tag, path="gems/bundled_gems"))
    if body is not None:
        for line in body.decode("utf-8", "replace").splitlines():
            parts = line.split()
            if len(parts) >= 2 and parts[0] == gem:
                return parts[1]
    return None


def check_ruby_version(web, ruby: str, gem: str, fixed_versions: Iterable[str]) -> str:
    """The gem version `ruby` bundles, when ruby-build has `ruby` and that version is fixed."""
    if _get(web, RUBY_BUILD.format(version=ruby)) is None:
        raise TargetMissing(f"ruby-build has no Ruby {ruby}")
    bundled = bundled_gem_version(web, ruby, gem)
    if bundled is None:
        raise TargetMissing(f"cannot find which {gem} Ruby {ruby} bundles")
    fixed = list(fixed_versions)
    if not fixed:
        raise TargetMissing(f"no advisory fix version to check Ruby {ruby}'s {gem} {bundled} against")
    if not fixing_version(bundled, fixed):
        raise TargetMissing(f"Ruby {ruby} bundles {gem} {bundled}, which is not fixed ({', '.join(fixed)})")
    return bundled


def check_gem_version(web, gem: str, version: str) -> None:
    body = _get(web, RUBYGEMS.format(gem=gem))
    if body is None:
        raise TargetMissing(f"rubygems.org has no gem {gem}")
    try:
        published = {v.get("number") for v in json.loads(body)}
    except ValueError as exc:
        raise TargetMissing(f"cannot read the {gem} versions from rubygems.org") from exc
    if version not in published:
        raise TargetMissing(f"rubygems.org has no {gem} {version}")


def maven_coordinate(tools_py: str, jar_path: str):
    """(group path, artifact) of the JarTool whose jar is `jar_path`, from its REMOTE_PATH in
    bzt/modules/java/tools.py, or None."""
    name = jar_path.rsplit("/", 1)[-1]
    for remote in _REMOTE_PATH.findall(tools_py):
        parts = remote.split("/")
        if len(parts) < 4:
            continue
        group, artifact = "/".join(parts[:-3]), parts[-3]
        # the artifact name, then nothing or "-<version starting with a digit>": junit must not
        # match junit-jupiter-api-5.10.3.jar
        if re.fullmatch(rf"{re.escape(artifact)}(-\d[\w.\-]*)?\.jar", name):
            return group, artifact
    return None


def check_jar_version(web, tools_py: str, jar_path: str, version: str) -> None:
    coordinate = maven_coordinate(tools_py, jar_path)
    if coordinate is None:
        raise TargetMissing(f"no JarTool REMOTE_PATH in bzt/modules/java/tools.py matches {jar_path}")
    group, artifact = coordinate
    if _get(web, MAVEN.format(group=group, artifact=artifact, version=version)) is None:
        raise TargetMissing(f"Maven Central has no {group.replace('/', '.')}:{artifact}:{version}")
