"""Git operations for the fix branch (SKILL.md step 8) and the diff guard.

All local: fetch, branch, worktree, diff, commit. Pushing is phase 5 and goes through the
write guard. Commands run through `deps.run` as argument lists (no shell).
"""
from __future__ import annotations

import re
from datetime import date
from pathlib import Path
from typing import List, Optional, Sequence

SECRET = re.compile(r"(gh[pousr]_[A-Za-z0-9]{20,}|xox[abpr]-[A-Za-z0-9-]{10,}|AKIA[0-9A-Z]{16}|sk-[A-Za-z0-9_-]{20,}"
                    r"|-----BEGIN [A-Z ]*PRIVATE KEY-----)")


class GitError(RuntimeError):
    pass


def git(run, cwd: Path, *args: str, check: bool = True, timeout: int = 300) -> str:
    proc = run(["git", *args], cwd=str(cwd), capture_output=True, text=True, timeout=timeout, check=False)
    if check and proc.returncode != 0:
        raise GitError(f"git {' '.join(args)} failed (exit {proc.returncode}): {(proc.stderr or proc.stdout or '')[-300:]}")
    return proc.stdout or ""


def branch_exists(run, repo: Path, name: str) -> bool:
    """On origin (a fresh CI pod has no local branches) or locally (a repeat local run).
    `ls-remote --exit-code` exits 2 when the ref is absent; any other failure (network, auth)
    is an error, never "absent" - that would reuse a name already on origin."""
    remote = run(["git", "ls-remote", "--exit-code", "--heads", "origin", name], cwd=str(repo),
                 capture_output=True, text=True, timeout=120, check=False)
    if remote.returncode not in (0, 2):
        raise GitError(f"git ls-remote origin failed (exit {remote.returncode}): {(remote.stderr or '')[-200:]}")
    local = run(["git", "show-ref", "--verify", "--quiet", f"refs/heads/{name}"], cwd=str(repo),
                capture_output=True, text=True, timeout=60, check=False)
    return remote.returncode == 0 or local.returncode == 0


def next_branch_name(run, repo: Path, prefix: str, today: date) -> str:
    """CVE-fixes_YYYY-MM-DD, then -2, -3 ... (decided per exact name, SKILL.md step 8)."""
    base = f"{prefix}_{today.isoformat()}"
    name, n = base, 2
    while branch_exists(run, repo, name):
        name, n = f"{base}-{n}", n + 1
    return name


def clear_stale_worktree(run, repo: Path, path: Path) -> None:
    """A leftover directory (an earlier run that died) makes `worktree add` fail: remove it."""
    git(run, repo, "worktree", "remove", "--force", str(path), check=False)
    if path.exists():
        import shutil
        shutil.rmtree(path)
    git(run, repo, "worktree", "prune", check=False)


def create_worktree(run, repo: Path, branch: str, base: str = "origin/master") -> Path:
    remote, base_branch = base.split("/", 1)
    # an explicit refspec: a CI checkout often fetches only its own branch, so a bare
    # `fetch origin master` would leave origin/master missing or stale
    git(run, repo, "fetch", remote, f"+refs/heads/{base_branch}:refs/remotes/{remote}/{base_branch}")
    path = repo / ".worktrees" / branch
    clear_stale_worktree(run, repo, path)
    git(run, repo, "worktree", "add", str(path), "-b", branch, base)
    return path


def changed_files(run, worktree: Path) -> List[str]:
    """Changed and untracked paths, unquoted (NUL-separated porcelain: a space or a non-ASCII
    name stays exact). A rename lists its new path."""
    out = git(run, worktree, "status", "--porcelain=v1", "-z", "--untracked-files=all")
    entries, paths, i = out.split("\0"), [], 0
    while i < len(entries):
        e = entries[i]
        i += 1
        if len(e) < 4:
            continue
        paths.append(e[3:])
        if e[0] in "RC":
            i += 1                  # the original path of a rename / copy follows
    return paths


def undo_new_changes(run, worktree: Path, before: Sequence[str]) -> List[str]:
    """Put back every path that changed since `before` (changed_files() taken earlier): tracked
    files to HEAD, new files removed. The unit tests write into tests/resources and leave files
    behind; they are not the fix's, and the diff guard would refuse them. Returns the paths.
    A path already changed before (a fix edit) is never touched, even if the run wrote to it too."""
    new = [p for p in changed_files(run, worktree) if p not in set(before)]
    if not new:
        return []
    # literal pathspecs: a name with * ? [ must never match (and reset) a fix-edited file
    tracked = {p for p in git(run, worktree, "--literal-pathspecs", "ls-files", "-z", "--", *new).split("\0") if p}
    if tracked:
        git(run, worktree, "--literal-pathspecs", "checkout", "HEAD", "--", *sorted(tracked), check=False)
    untracked = [p for p in new if p not in tracked]
    if untracked:
        git(run, worktree, "--literal-pathspecs", "clean", "-fq", "--", *untracked, check=False)
    return new


def diff(run, worktree: Path) -> str:
    return git(run, worktree, "diff", "HEAD")


def guard_diff(run, worktree: Path, allowed: Sequence[str], max_lines: int = 400) -> List[str]:
    """Violations that block a commit (fail closed): a file outside `allowed`, a new file,
    a secret in the diff, or a diff larger than the budget."""
    violations = []
    files = changed_files(run, worktree)
    for f in files:
        if f not in allowed:
            violations.append(f"{f} is not a file this fix may change")
    untracked = git(run, worktree, "ls-files", "--others", "--exclude-standard").split()
    violations += [f"new file {u} (fixes only edit existing files)" for u in untracked]
    text = diff(run, worktree)
    if SECRET.search(text):
        violations.append("the diff contains something that looks like a credential")
    changed = sum(1 for l in text.splitlines() if l[:1] in "+-" and not l.startswith(("+++", "---")))
    if changed > max_lines:
        violations.append(f"the diff changes {changed} lines (budget {max_lines})")
    for f in files:
        if Path(f).name.startswith("Dockerfile") and f not in untracked:
            violations += appeasement(changed_lines(run, worktree, f))
    return violations


HUNK = re.compile(r"^@@ -(\d+)(?:,\d+)? \+(\d+)(?:,\d+)? @@")


def instructions(text: str) -> dict:
    """{line number: the whole Dockerfile instruction holding it}: continuation lines (ending in
    a backslash) are joined, comment lines inside a continued RUN belong to it, a top-level
    comment is its own."""
    lines, out, block, cont = text.splitlines(), {}, [], False
    for n, line in enumerate(lines, 1):
        block.append(n)
        if cont and line.strip().startswith("#"):
            continue
        cont = line.rstrip().endswith("\\")
        if not cont:
            out.update(dict.fromkeys(block, " ".join(lines[i - 1].strip() for i in block)))
            block = []
    out.update(dict.fromkeys(block, " ".join(lines[i - 1].strip() for i in block)))
    return out


def changed_lines(run, worktree: Path, rel: str) -> List[tuple]:
    """(sign, line, its instruction) for every non-blank line of `rel` changed against HEAD:
    '-' lines with their instruction on HEAD, '+' lines with theirs in the worktree."""
    old = instructions(git(run, worktree, "show", f"HEAD:{rel}", check=False))
    new = instructions((worktree / rel).read_text() if (worktree / rel).exists() else "")
    out, o, n = [], 0, 0
    for l in git(run, worktree, "diff", "-U0", "HEAD", "--", rel).splitlines():
        m = HUNK.match(l)
        if m:
            o, n = int(m.group(1)), int(m.group(2))
        elif l.startswith(("+++", "---")):
            continue
        elif l[:1] == "-":
            if l[1:].strip():
                out.append(("-", l[1:], old.get(o, l[1:])))
            o += 1
        elif l[:1] == "+":
            if l[1:].strip():
                out.append(("+", l[1:], new.get(n, l[1:])))
            n += 1
    return out


# Scanner appeasement (SKILL.md category 2, the Ruby section, step 15: "a presence test cannot
# detect appeasement (gemspec deletion, .deps.json or dpkg sed); those stay governed by the
# existing rules"): the rules in code, on every added Dockerfile line of a fix or a review edit.
DEFAULT_GEMSPEC = re.compile(r"specifications/default|default\S*\.gemspec")
REMOVES = re.compile(r"\b(?:rm|mv|unlink|shred)\b|-delete\b|File\.(?:delete|unlink)|FileUtils\.(?:rm|mv)")
DEPS_JSON = re.compile(r"[\w*/}-]\.deps\.json")            # a path, not the words ".deps.json" in prose
DPKG_STATUS = re.compile(r"/var/lib/dpkg/status")
WRITES = re.compile(r"\bsed\b[^|;&]*\s-[a-zA-Z]*i|--in-place|\bperl\b[^|;&]*\s-[a-zA-Z]*i|\bawk\b[^|;&]*inplace"
                    r"|\bpython3?\b[^|;&]*\s-c\b|\bruby\b[^|;&]*\s-[a-zA-Z]*i|\btee\b|\btruncate\b|\bdd\b"
                    r"|\b(?:cp|mv|install)\b[^|;&]*(?:deps\.json|dpkg/status)|(?<![0-9&])>>?\s*[\"']?[/$]")
VERSION = re.compile(r"\d+(?:\\?\.\d+)+")


def _shape(line: str) -> str:
    """A line with its version numbers blanked: two lines of the same shape differ only in versions."""
    return VERSION.sub("V", line).strip()


def appeasement(lines: List[tuple]) -> List[str]:
    """Violations among the added lines (changed_lines() of a Dockerfile):
    - a removal in an instruction that names a default gemspec (never delete
      specifications/default/<gem>-<old>.gemspec: Prisma goes quiet while the old stdlib code runs);
    - any added line in an instruction that writes /var/lib/dpkg/status (the Firefox sed is the
      pattern not to repeat; a new one is a gated manual last resort, never a fix);
    - an added line in an instruction that edits a .deps.json in place, unless it is an existing
      line with only its versions changed: the SDK bump re-check (SKILL.md .NET step 3) deletes a
      dead sed or moves its target, it never adds a sed or extends one (step 4, category 2)."""
    removed = {_shape(t) for s, t, _ in lines if s == "-"}
    out = []
    for sign, text, inst in lines:
        if sign != "+" or text.strip().startswith("#"):
            continue
        short = text.strip()[:80]
        if DEFAULT_GEMSPEC.search(inst) and REMOVES.search(text):
            out.append(f"appeasement: '{short}' removes a Ruby default gemspec (never delete "
                       "specifications/default/<gem>-<old>.gemspec)")
        elif DPKG_STATUS.search(inst) and WRITES.search(inst):
            out.append(f"appeasement: '{short}' is in a step that rewrites /var/lib/dpkg/status")
        elif DEPS_JSON.search(inst) and WRITES.search(inst) and _shape(text) not in removed:
            out.append(f"appeasement: '{short}' adds to a .deps.json in-place edit (only a version change "
                       "of an existing sed line is allowed)")
    return out


def commit_with_message(run, worktree: Path, files: Sequence[str], message: str) -> str:
    """Stage exactly `files` and commit; returns the new commit sha."""
    git(run, worktree, "add", "--", *files)
    proc = run(["git", "commit", "-q", "-F", "-"], cwd=str(worktree), input=message, capture_output=True,
               text=True, timeout=120, check=False)
    if proc.returncode != 0:
        raise GitError(f"git commit failed: {(proc.stderr or proc.stdout or '')[-300:]}")
    return git(run, worktree, "rev-parse", "HEAD").strip()


def remove_worktree(run, repo: Path, worktree: Path, delete_branch: Optional[str] = None) -> None:
    git(run, repo, "worktree", "remove", "--force", str(worktree), check=False)
    if delete_branch:
        git(run, repo, "branch", "-D", delete_branch, check=False)
