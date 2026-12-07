"""Version comparison for npm / PyPI / plain dotted versions.

Semver-style: numeric dotted core, then a pre-release ("-rc.1", "a1", "b2", "rc1") that
ranks BELOW the release with the same core. Build metadata (+...) is ignored. A version
with no numeric core cannot be ordered: callers treat None as "cannot establish".
"""
from __future__ import annotations

import re
from typing import Iterable, List, Optional, Tuple

_CORE = re.compile(r"^v?(\d+(?:\.\d+)*)(.*)$")


def parse(version: str) -> Optional[Tuple[Tuple[int, ...], Tuple]]:
    version = version.strip().split("+", 1)[0]
    m = _CORE.match(version)
    if not m:
        return None
    core = tuple(int(x) for x in m.group(1).split("."))
    while len(core) > 1 and core[-1] == 0:      # 1.2 == 1.2.0
        core = core[:-1]
    rest = m.group(2).lstrip("-.").lower()
    if not rest:
        return core, (1,)                        # a release sorts after its pre-releases...
    tokens = tuple((0, int(t)) if t.isdigit() else (1, t) for t in re.findall(r"\d+|[a-z]+", rest))
    if tokens and tokens[0][1] in ("post", "rev", "r", "sp"):
        return core, (2,) + tokens               # ...and before its post-releases (PEP 440 .postN)
    return core, (0,) + tokens                   # rc10 > rc2: numbers compare as numbers


def compare(a: str, b: str) -> Optional[int]:
    pa, pb = parse(a), parse(b)
    if pa is None or pb is None:
        return None
    return (pa > pb) - (pa < pb)


def major(version: str) -> Optional[int]:
    p = parse(version)
    return p[0][0] if p else None


def is_prerelease(version: str) -> bool:
    p = parse(version)
    return bool(p) and p[1][0] == 0              # post-releases (2,...) are not pre-releases


def _line(version: str, depth: int) -> Tuple[int, ...]:
    core = parse(version)[0]
    return (core + (0, 0))[:depth]


def fixing_version(candidate: str, fixed_versions: Iterable[str]) -> Optional[str]:
    """The listed fixed version that `candidate` satisfies, or None.

    Advisories list one fix per maintenance line ('fixed in 14.0.2, 13.0.7'). A line is the
    major, or major.minor when several listed fixes share a major (4.1.13, 4.2.8) and always
    for 0.x. A candidate on a listed line must reach that line's fix. A candidate on an
    unlisted line counts as fixed only if it is above every listed line (a newer line past
    all fixes); a candidate below some listed line is not fixed.
    """
    fixed = [f for f in fixed_versions if parse(f) is not None]
    if parse(candidate) is None or not fixed:
        return None
    cmaj = major(candidate)
    same_major = [f for f in fixed if major(f) == cmaj]
    depth = 2 if cmaj == 0 or len(same_major) > 1 else 1
    key = _line(candidate, depth)
    same_line = [f for f in fixed if _line(f, depth) == key]
    if same_line:
        ok = [f for f in same_line if compare(candidate, f) >= 0]
        return min(ok, key=parse) if ok else None
    lines = {_line(f, depth) for f in fixed}
    if all(line < key for line in lines):
        return max(fixed, key=parse)
    return None


def latest_on_major(versions: Iterable[str], wanted_major: int) -> Optional[str]:
    same = [v for v in versions if major(v) == wanted_major and not is_prerelease(v)]
    return max(same, key=parse) if same else None


def sort_versions(versions: Iterable[str]) -> List[str]:
    return sorted((v for v in versions if parse(v) is not None), key=parse)
