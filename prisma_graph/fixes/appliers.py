"""Deterministic appliers for the mechanical fix recipes (SKILL.md step 7).

Each applier edits exactly one file in the fix worktree and returns the files it changed. It
refuses (ApplyError) rather than guesses: an unversioned PACKAGE_NAME, a target outside an
existing cap, overrides the Dockerfile currently skips. Recipes that need judgment (.NET SDK,
Ruby, JarTool) go to the edit agent instead.
"""
from __future__ import annotations

import ast
import json
import re
import shlex
import textwrap
from pathlib import Path
from typing import List, Optional, Sequence, Tuple

from prisma_graph.evidence import dpkg
from prisma_graph.evidence.npm import dockerfile_instructions, tool_dir_overrides
from prisma_graph.evidence.pypi_osv import normalize_pypi
from prisma_graph.evidence.versions import compare
from prisma_graph.state import Recipe

FILE_FOR = {
    Recipe.REQUIREMENTS_PIN: "requirements.txt",
    Recipe.SETUPTOOLS_PIN: "requirements.txt",
    Recipe.PIP_CONSTRAINT: "bzt/modules/services.py",
    Recipe.NPM_DIRECT_BUMP: "bzt/modules/javascript.py",
    Recipe.NPM_OVERRIDE: "Dockerfile",
    Recipe.OS_ONLY_UPGRADE: "Dockerfile",
    Recipe.OS_PIN_BUMP: "Dockerfile",
    Recipe.DOTNET_SDK_BUMP: "Dockerfile",
    Recipe.RUBY_VERSION_BUMP: "Dockerfile",
    Recipe.RUBY_GEM_INSTALL: "Dockerfile",
    Recipe.JARTOOL_BUMP: "bzt/modules/java/tools.py",
}


PINNERS_NOT_VERIFIED = "pinners not verified"
NEW_PIN = " (new transitive pin, removal marker added)"


class ApplyError(RuntimeError):
    pass


def _edit(worktree: Path, relative: str, old: str, new: str) -> None:
    path = worktree / relative
    text = path.read_text()
    if text.count(old) != 1:
        raise ApplyError(f"{relative}: expected exactly one occurrence to replace, found {text.count(old)}")
    path.write_text(text.replace(old, new))


# ------------------------------------------------------------------ requirements.txt

_REQ = re.compile(r"^(?P<name>[A-Za-z0-9_.\-\[\]]+)\s*(?P<spec>[<>=!~][^#;]*)?(?P<rest>.*)$")


def _compatible_cap(version: str) -> str:
    """`~=X.Y` allows < X+1; `~=X.Y.Z` allows < X.(Y+1) (PEP 440 compatible release)."""
    parts = version.split(".")
    if len(parts) <= 2:
        return f"{int(parts[0]) + 1}"
    return f"{parts[0]}.{int(parts[1]) + 1}"


class AlreadySet(ApplyError):
    """The target is already in the file: on master, or set by an earlier fix of this run."""


def already_on_master(what: str, current: str, target: str) -> ApplyError:
    return AlreadySet(f"{what} is already {current}, at or above {target}: master already has this fix "
                      f"(the scanned image predates it; it clears on the next master build). Not lowering it.")


def requirements_pin(worktree: Path, package: str, target: str, cves: Sequence[str] = ()) -> Tuple[List[str], str]:
    """`pkg==old` -> `pkg==target`; a range keeps its caps and raises its floor (only if the
    target stays inside the caps, `~=` included); a missing package is appended under its
    `# remove ... when` marker (a transitive pin is a temporary fix). Never lowers a pin:
    master may already be past the scanned image."""
    rel = "requirements.txt"
    path = worktree / rel
    lines = path.read_text().splitlines(keepends=True)
    for i, line in enumerate(lines):
        m = _REQ.match(line.rstrip("\n"))
        if not m or normalize_pypi(re.sub(r"\[.*\]", "", m.group("name"))) != normalize_pypi(package):
            continue
        raw_spec = m.group("spec") or ""
        spec, gap = raw_spec.strip(), raw_spec[len(raw_spec.rstrip()):]      # keep the space before a comment
        if spec.startswith("==") or not spec:
            current = spec[2:].strip()
            if current and compare(target, current) != 1:
                raise already_on_master(f"requirements.txt {m.group('name')}", current, target)
            new_spec = f"=={target}"
        else:
            parts = [p.strip() for p in spec.split(",") if p.strip()]
            for p in parts:
                op, ver = re.match(r"([<>=!~]+)\s*(.+)", p).groups()
                cap = {"<": ver, "<=": ver, "~=": _compatible_cap(ver)}.get(op)
                too_high = cap and (compare(target, cap) != -1 if op in ("<", "~=") else compare(target, cap) == 1)
                if too_high:
                    raise ApplyError(f"{package} {target} is outside the cap {p} in requirements.txt (major-jump?)")
                if op in (">=", ">", "~=") and compare(target, ver) != 1:
                    raise already_on_master(f"requirements.txt {m.group('name')}{p}", ver, target)
            floors = [p for p in parts if p.startswith((">=", ">", "~="))]
            caps = [f"<{_compatible_cap(p[2:].strip())}" if p.startswith("~=") else p for p in parts if p not in floors
                    or p.startswith("~=")]
            caps = [c for c in caps if not c.startswith((">=", ">"))]
            new_spec = ",".join([f">={target}"] + caps)
        newline = "\n" if line.endswith("\n") else ""
        lines[i] = f"{m.group('name')}{new_spec}{gap if m.group('rest') else ''}{m.group('rest')}{newline}"
        path.write_text("".join(lines))
        return [rel], f"requirements.txt: {line.strip()} -> {lines[i].strip()}"
    text = "".join(lines)
    marker = "".join(m + "\n" for m in transitive_marker(package, target, cves))
    path.write_text(text + ("" if text.endswith("\n") or not text else "\n") + marker + f"{package}=={target}\n")
    return [rel], f"requirements.txt: added {package}=={target}{NEW_PIN}"


# ------------------------------------------------------------------ pip_constraints

def pip_constraint(worktree: Path, package: str, target: str, cves: Sequence[str] = ()) -> Tuple[List[str], str]:
    """Raise or add `package` in PipInstaller.pip_constraints. A new key is a temporary pin and
    gets its `# remove ... when` marker; the comments already in the dict are kept."""
    rel = "bzt/modules/services.py"
    text = (worktree / rel).read_text()
    m = re.search(r"pip_constraints\s*=\s*(\{[^}]*\})", text)
    if not m:
        raise ApplyError("bzt/modules/services.py: no pip_constraints dict")
    constraints = ast.literal_eval(m.group(1))
    comments, pending = {}, []           # key -> the comment lines directly above it
    for line in m.group(1).splitlines():
        if line.strip().startswith("#"):
            pending.append(line.strip())
            continue
        k = re.match(r"\s*['\"]([^'\"]+)['\"]\s*:", line)
        if k:
            comments[k.group(1)], pending = pending, []
    key = next((k for k in constraints if normalize_pypi(k) == normalize_pypi(package)), package)
    if key in constraints and compare(target, constraints[key]) != 1:
        raise already_on_master(f"pip_constraints {key}", constraints[key], target)
    new = key not in constraints
    if new:
        comments[key] = transitive_marker(key, target, cves)
    constraints[key] = target
    body = ",\n".join("".join(f"        {c}\n" for c in comments.get(k, [])) + f"        {k!r}: {v!r}"
                       for k, v in constraints.items())
    _edit(worktree, rel, m.group(1), "{\n" + body + "\n    }")
    return [rel], f"pip_constraints: {key} -> {target}" + (NEW_PIN if new else "")


# ------------------------------------------------------------------ javascript.py PACKAGE_NAME

def npm_direct_bump(worktree: Path, package: str, target: str) -> Tuple[List[str], str]:
    rel = "bzt/modules/javascript.py"
    text = (worktree / rel).read_text()
    m = re.search(rf'PACKAGE_NAME = "({re.escape(package)})(?:@([^"]+))?"', text)
    if not m:
        raise ApplyError(f"no PACKAGE_NAME for {package} in {rel}")
    if not m.group(2):
        raise ApplyError(f'PACKAGE_NAME "{package}" is unversioned (tracks npm latest); it cannot be bumped here')
    if compare(target, m.group(2)) != 1:
        raise already_on_master(f"PACKAGE_NAME {package}", m.group(2), target)
    _edit(worktree, rel, m.group(0), f'PACKAGE_NAME = "{package}@{target}"')
    return [rel], f"{rel}: {package}@{m.group(2)} -> {package}@{target}"


# ------------------------------------------------------------------ Dockerfile overrides

def npm_override(worktree: Path, tool_dir: str, package: str, target: str,
                 current_guard_version: Optional[str] = None, pinners: Sequence = (),
                 cves: Sequence[str] = ()) -> Tuple[List[str], str]:
    """Add or raise `package` in the overrides printf'd into `<tool_dir>/package.json`, and write
    its `# remove "<package>" when ...` marker above the RUN (SKILL.md step 7: JSON has no
    comments). `pinners`: every package in the tool's tree that requires `package` (Pinner
    records); empty means they could not be determined, and the marker says so."""
    rel = "Dockerfile"
    text = (worktree / rel).read_text()
    overrides, guard = tool_dir_overrides(text, tool_dir)
    if overrides is None:
        raise ApplyError(f"the Dockerfile writes no overrides package.json for {tool_dir}")
    if guard and current_guard_version and current_guard_version != guard[1]:
        raise ApplyError(f"the {tool_dir} overrides only apply when {guard[0]} is {guard[1]}, but it is "
                         f"{current_guard_version}: move the guard first (see lessons_learned.md)")
    target_dir = f"> {tool_dir}/package.json"
    old = next(re.search(r"printf\s+'((?:[^']|'\\'')*)'\s*" + re.escape(target_dir), ins).group(1)
               for ins in dockerfile_instructions(text) if target_dir in ins)
    before = overrides.get(package)
    if isinstance(before, str) and compare(target, before.lstrip("^~>=")) != 1:
        raise already_on_master(f"the {tool_dir} override {package}", before, target)
    overrides[package] = f"^{target}"
    rendered = json.dumps({"overrides": overrides}, indent=2).replace("\n", "\\n") + "\\n"
    if "'" in rendered:
        raise ApplyError("override value contains a single quote; refusing to build the printf")
    if text.count(old) != 1:
        raise ApplyError(f"the overrides printf for {tool_dir} occurs {text.count(old)} times in the Dockerfile")
    text = text.replace(old, rendered)
    if before is None:   # SKILL.md step 7: the echo message names the overridden packages
        text = _add_to_echo(text, rendered, package)
    tool = guard[0] if guard else tool_dir.rstrip("/").rsplit("/", 1)[-1]
    text = _set_marker(text, rendered, package, override_marker(package, target, cves, pinners, tool))
    (worktree / rel).write_text(text)
    return [rel], f"{tool_dir} overrides: {package} {before or '(new)'} -> ^{target}"


def _add_to_echo(text: str, rendered: str, package: str) -> str:
    """Add `package` to the `echo "Applying ... overrides for CVE fix (a, b)"` of the same RUN."""
    at = text.index(rendered)
    run_start = max(text.rfind("\nRUN ", 0, at), 0)      # the RUN may be the file's first line
    segment = text[run_start:at]
    m = re.search(r"(overrides for CVE fix \()([^)]*)(\))", segment)
    if not m or package in [x.strip() for x in m.group(2).split(",")]:
        return text
    new_segment = segment[:m.start(2)] + f"{m.group(2)}, {package}" + segment[m.end(2):]
    return text[:run_start] + new_segment + text[at:]




def _wrap(text: str) -> List[str]:
    """A Dockerfile/requirements comment in the existing style: `# ` then `#   ` continuations."""
    glued = re.sub(r">= (\S)", "\x00\\1", text)            # never break ">= <version>"
    return [l.replace("\x00", ">= ") for l in textwrap.wrap(glued, width=110, initial_indent="# ",
                                                            subsequent_indent="#   ", break_long_words=False,
                                                            break_on_hyphens=False)]


def _and(names: List[str]) -> str:
    return names[0] if len(names) == 1 else f"{', '.join(names[:-1])} and {names[-1]}"


def override_marker(package: str, target: str, cves: Sequence[str], pinners: Sequence, tool: str) -> List[str]:
    """`# remove "<pkg>" when <every pinner> declare(s) <pkg> >= <target> (<CVEs>; today: <pinner> <v> -> <spec>, ...)`.
    The override can go only when every package that requires <pkg> admits the fix, not only
    the ones at the flagged paths (vulnerability_history.md: enumerate every pinner)."""
    cve = ", ".join(sorted(set(cves)))
    if not pinners:
        return _wrap(f'remove "{package}" when every package in the {tool} tree that requires {package} declares '
                     f"{package} >= {target} ({cve + '; ' if cve else ''}{PINNERS_NOT_VERIFIED}: list them from the "
                     "resolved tree before removing)")
    names = list(dict.fromkeys(p.package for p in pinners))
    verb = "declares" if len(names) == 1 else "all declare"
    today = ", ".join(f"{p.package} {p.version} -> {p.spec}" for p in pinners)
    return _wrap(f'remove "{package}" when {_and(names)} {verb} {package} >= {target} '
                 f"({cve + '; ' if cve else ''}every package in the {tool} tree that requires it, today: {today})")


def _set_marker(text: str, rendered: str, package: str, marker: List[str]) -> str:
    """Put `marker` directly above the RUN that writes `rendered`, replacing an earlier marker for
    the same package (its line and `#   ` continuations) in that RUN's comment block."""
    lines = text.splitlines(keepends=True)
    at = text[:text.index(rendered)].count("\n")
    run = next(i for i in range(at, -1, -1) if lines[i].startswith("RUN "))
    start = run
    while start > 0 and lines[start - 1].lstrip().startswith("#"):
        start -= 1
    block, i = [], start
    head = re.compile(r'^#\s*remove\s+"' + re.escape(package) + r'"\s')
    while i < run:
        if head.match(lines[i]):
            i += 1
            while i < run and lines[i].startswith("#   "):
                i += 1
            continue
        block.append(lines[i])
        i += 1
    return "".join(lines[:start] + block + [m + "\n" for m in marker] + lines[run:])


def transitive_marker(package: str, target: str, cves: Sequence[str] = ()) -> List[str]:
    """A new pin on a package nothing in the file required before: a temporary fix (SKILL.md step 7)."""
    cve = ", ".join(sorted(set(cves)))
    return _wrap(f'remove "{package}" when every package that requires {package} declares {package} >= {target} '
                 f"({cve + '; ' if cve else ''}transitive pin, {PINNERS_NOT_VERIFIED})")


# ------------------------------------------------------------------ Dockerfile --only-upgrade list

BLOCK_MARK = "self-maintaining"


def os_only_upgrade(worktree: Path, binaries: List[str], source: str, cves: List[str], fixed: str
                    ) -> Tuple[List[str], str, List[str]]:
    """Append binaries to the unpinned --only-upgrade list and document their CVEs in the
    block's comment. Returns (files, description, all names now in the block)."""
    rel = "Dockerfile"
    lines = (worktree / rel).read_text().splitlines(keepends=True)
    mark = next((i for i, l in enumerate(lines) if BLOCK_MARK in l), None)
    if mark is None:
        raise ApplyError("no unpinned --only-upgrade block (comment 'self-maintaining') in the Dockerfile")
    start = next(i for i in range(mark, len(lines)) if "--only-upgrade" in lines[i])
    end = next(i for i in range(start, len(lines)) if lines[i].rstrip().endswith("&& \\"))
    names = [l.strip().rstrip("\\").replace("&&", "").strip() for l in lines[start + 1:end + 1]]
    new = [b for b in binaries if b not in names]
    if not new:
        raise AlreadySet(f"{', '.join(binaries)} already in the --only-upgrade list: the entry is not what is missing")
    indent = re.match(r"\s*", lines[end]).group(0)
    lines[end:end] = [f"{indent}{b} \\\n" for b in new]
    entries = [i for i in range(mark) if re.match(r"#   \S", lines[i])]
    label = f"{', '.join(new)} ({source})" if new != [source] else source
    comment = f"#   {label + ':':<24}{', '.join(cves)} (-> {fixed})\n"
    lines.insert(entries[-1] + 1 if entries else mark, comment)
    (worktree / rel).write_text("".join(lines))
    return [rel], f"--only-upgrade: added {', '.join(new)}", names + new


# ------------------------------------------------------------------ Dockerfile exact apt pins

def os_pin_bump(worktree: Path, binaries: List[str], target: str) -> Tuple[List[str], str]:
    """Raise each binary's exact apt pin `<binary>=<old>` in the Dockerfile to `target`. Each binary
    must be pinned exactly once outside comments, with a plain version (no glob). Never lowers a
    pin; a pin already at or above the target is left alone."""
    rel = "Dockerfile"
    lines = (worktree / rel).read_text().splitlines(keepends=True)
    raised = []
    for b in binaries:
        # a quote ends the version (a quoted pin keeps its closing quote)
        pat = re.compile(rf"(?<![\w.+:-]){re.escape(b)}=([^\s;&|\\'\"]+)")
        hits = [(i, m) for i, l in enumerate(lines) if not l.lstrip().startswith("#") for m in pat.finditer(l)]
        if len(hits) != 1:
            raise ApplyError(f"Dockerfile: expected exactly one exact pin {b}=<version>, found {len(hits)}")
        i, m = hits[0]
        old = m.group(1)
        if any(ch in old for ch in "*?["):
            raise ApplyError(f"Dockerfile: {b}={old} is a glob pin; refusing to rewrite it")
        if "$" in old:
            raise ApplyError(f"Dockerfile: {b}={old} pins a variable, not a version; refusing to rewrite it")
        if dpkg.compare(target, old) <= 0:
            continue
        lines[i] = lines[i][:m.start(1)] + target + lines[i][m.end(1):]
        raised.append(f"{b}={old} -> {b}={target}")
    if not raised:
        raise already_on_master(f"the Dockerfile pin(s) {', '.join(binaries)}", "pinned", target)
    (worktree / rel).write_text("".join(lines))
    return [rel], "Dockerfile apt pin: " + ", ".join(raised)


def dead_names(run, names: List[str], timeout_s: int = 600) -> List[str]:
    """lessons_learned.md: --only-upgrade skips absent names silently; sweep the whole block."""
    loop = "; ".join(
        f"c=$(apt-cache policy {shlex.quote(n)} 2>/dev/null | awk -F': ' '/Candidate/{{print $2}}'); "
        f"{{ [ -z \"$c\" ] || [ \"$c\" = '(none)' ]; }} && echo DEAD:{shlex.quote(n)}" for n in names)
    script = "apt-get update -qq >/dev/null 2>&1 || { echo APT-UPDATE-FAILED; exit 3; }; " + loop + "; true"
    proc = run(["docker", "run", "--rm", "--pull=always", "--platform", "linux/amd64", "ubuntu:24.04", "sh", "-c",
                script], capture_output=True, text=True, timeout=timeout_s, check=False)
    if proc.returncode != 0:
        raise ApplyError(f"dead-name sweep failed (exit {proc.returncode}): {(proc.stdout or proc.stderr or '')[-200:]}")
    return re.findall(r"^DEAD:(\S+)", proc.stdout or "", re.MULTILINE)
