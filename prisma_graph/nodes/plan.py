"""Phase 4a: decide, per package, whether to fix it this run (the first step that uses a model).

Input: fixable findings the evidence steps left without a label (a code change would be
needed). The model reads `lessons_learned.md` as binding fix reasoning and answers per
package: APPLY (recipe + target version) or DEFER (a reason label from the skill's
vocabulary). Its answer is then checked in code: a recipe that does not fit the fix type, a
target that does not reach the advisory's fix, an unknown label or a missing answer becomes
`inconclusive` - never trusted, never guessed.
"""
from __future__ import annotations

import json
import re
from pathlib import Path
from typing import Dict, List, Literal, Optional, Tuple

from pydantic import BaseModel

from prisma_graph.classify import DEFER_LABELS, RECIPES_FOR
from prisma_graph.deps import Deps
from prisma_graph.evidence import dpkg
from prisma_graph.evidence.npm import npm_name_from_path, tool_dir_of, tool_dir_overrides
from prisma_graph.evidence.pypi_osv import normalize_pypi
from prisma_graph.evidence.versions import compare, fixing_version, major, parse
from prisma_graph.llm import structured
from prisma_graph.nodes.evidence import _err
from prisma_graph.state import Bucket, Covered, Finding, FixType, Label, PlannedFix, Recipe, RunState

LESSONS = Path(__file__).resolve().parents[1] / "lessons_learned.md"
NODE = "plan_fixes"

# recipes whose target is a version of the flagged package itself (checked against the advisory)
TARGET_IS_PACKAGE_VERSION = {Recipe.REQUIREMENTS_PIN, Recipe.PIP_CONSTRAINT, Recipe.NPM_OVERRIDE,
                             Recipe.NPM_DIRECT_BUMP, Recipe.JARTOOL_BUMP, Recipe.RUBY_GEM_INSTALL,
                             Recipe.OS_ONLY_UPGRADE}


class Decision(BaseModel):
    group: str
    action: Literal["apply", "defer"]
    recipe: Optional[str] = None
    target_version: Optional[str] = None
    label: Optional[str] = None
    reason: str
    lesson: Optional[str] = None
    # a lesson whose stated facts this group's evidence contradicts: its "### " title, and what
    # in the evidence contradicts it
    contradicted_lesson: Optional[str] = None
    contradiction: Optional[str] = None


class PlanAnswer(BaseModel):
    decisions: List[Decision]


SYSTEM = """You decide how to fix CVEs found in the blazemeter/taurus Docker image.

For each package group you get the scanner finding(s), the evidence already gathered (registry
lookups, today's dependency resolution, advisory data) and the relevant lines of the repo.
Answer per group with exactly one decision:
- "apply": the fix is safe and sanctioned. Give `recipe` (one of the recipes allowed for that
  group) and `target_version` (for package recipes: a version that reaches the advisory's fix;
  for a Ruby or .NET bump: the Ruby / SDK version).
- "defer": the package is not fixed this run. Give `label`, one of: {labels}.

The LESSONS below are binding. Never apply a fix a lesson says does not work, unless the
lesson's re-check condition is met by the evidence given (then say so in `reason`). When a
lesson explains why a package is deferred, defer it with that lesson's label and name the
lesson's heading in `lesson`. Prefer the smallest safe change. A fix that crosses a major
version, or that a lesson calls a major jump, is "defer" with "major-jump" unless a lesson
explicitly allows it. If you are not sure, defer with "inconclusive" and explain - a wrong
fix costs more than no fix. `reason` is one or two sentences a reviewer can check.

Each CVE of a group carries its own fixed versions: read them all, they can differ (one CVE may
have a backfix on an older line that another lacks). When the evidence contradicts a fact a
lesson states (for example the lesson says an advisory has no backfix and a CVE here lists one),
only that fact yields to the evidence: the lesson's other reasoning (why a fix breaks a tool, why
it is deferred) still binds. Set `contradicted_lesson` (the entry's title: its "### " heading, or
the bold lead of its bullet) and `contradiction` (what in the evidence contradicts it), so the
entry gets corrected.

LESSONS (lessons_learned.md):
{lessons}
"""


def _group_key(f: Finding) -> str:
    c = f.classification
    return f"{c.fix_type.value}|{f.package}|{f.version}|{f.path}"


def _needs_plan(f: Finding) -> bool:
    c = f.classification
    return (c is not None and c.bucket is Bucket.FIXABLE and c.label is None and not c.pending
            and c.fix_type is not None)


def _repo_context(deps: Deps, fix_type: FixType, package: str, path: str) -> str:
    """Only the repo lines a decision for this fix type depends on."""
    try:
        if fix_type in (FixType.PYTHON_REQUIREMENTS, FixType.PYTHON_SETUPTOOLS_VENDORED):
            req = deps.read_repo_file("requirements.txt").splitlines()
            hits = [l for l in req if re.match(rf"\s*({re.escape(package)}|setuptools)\b", l, re.IGNORECASE)]
            return "requirements.txt: " + ("; ".join(hits) if hits else f"(no line for {package})")
        if fix_type is FixType.PYTHON_BZT_TOOLS:
            m = re.search(r"pip_constraints\s*=\s*\{[^}]*\}", deps.read_repo_file("bzt/modules/services.py"))
            return "bzt/modules/services.py: " + (m.group(0) if m else "(no pip_constraints)")
        dockerfile = deps.read_repo_file("Dockerfile")
        if fix_type in (FixType.NPM_OVERRIDE_NEWMAN, FixType.NPM_OVERRIDE_MOCHA, FixType.NPM_DIRECT):
            tool_dirs = deps.config.evidence.npm_tool_dirs
            tool_dir = tool_dir_of(path, tool_dirs)
            overrides, guard = tool_dir_overrides(dockerfile, tool_dir) if tool_dir else (None, None)
            return (f"bzt -install-tools installs {tool_dirs.get(tool_dir)} into {tool_dir}; Dockerfile overrides: "
                    f"{json.dumps(overrides)}" + (f" (applied only when {guard[0]} == {guard[1]})" if guard else ""))
        if fix_type is FixType.RUBY_GEM:
            lines = [l.strip() for l in dockerfile.splitlines()
                     if re.search(r"ARG RUBY_VERSION|gem install|want\s*=", l)]
            return "Dockerfile: " + " | ".join(lines)[:1500]
        if fix_type is FixType.DOTNET_SDK:
            return "Dockerfile: " + " | ".join(l for l in dockerfile.splitlines() if "DOTNET_" in l and "ARG" in l)
    except OSError as exc:
        return f"(repo context unavailable: {_err(exc)})"
    return ""


def _groups(findings: List[Finding]) -> Dict[str, List[Finding]]:
    groups: Dict[str, List[Finding]] = {}
    for f in findings:
        if _needs_plan(f):
            groups.setdefault(_group_key(f), []).append(f)
    return groups


def _cve_rows(rows: List[Finding]) -> Dict[str, Finding]:
    """One row per CVE of a group (the first one seen)."""
    out: Dict[str, Finding] = {}
    for r in rows:
        out.setdefault(r.cve_id, r)
    return out


def _describe(gid: str, rows: List[Finding], deps: Deps) -> dict:
    f = rows[0]
    c = f.classification
    evidence = [f"{e.kind.value}: {e.verdict} - {e.detail}" for e in c.evidence]
    cves = []
    for cve, r in sorted(_cve_rows(rows).items()):
        entry = {"cve": cve, "severity": r.severity, "fixed_versions": r.classification.fixed_versions}
        own = [f"{e.kind.value}: {e.verdict} - {e.detail}" for e in r.classification.evidence]
        if own != evidence:
            entry["evidence"] = own
        cves.append(entry)
    return {"group": gid, "package": f.package, "installed": f.version, "path": f.path, "fix_type": c.fix_type.value,
            "allowed_recipes": sorted(r.value for r in allowed_recipes(rows)),
            "cves": cves, "severity": max((r.severity for r in rows), key=_sev),
            "evidence": evidence, "note": c.note, "repo": _repo_context(deps, c.fix_type, f.package, f.path)}


def allowed_recipes(rows: List[Finding]) -> set:
    """RECIPES_FOR, narrowed for OS rows: a binary the OS gate found installed with an exact pin is
    fixed by raising that pin (an --only-upgrade entry next to it is overridden or contradicts it);
    without a recorded pin there is no pin to raise."""
    allowed = set(RECIPES_FOR.get(rows[0].classification.fix_type, set()))
    if any(r.classification.pins for r in rows):
        return allowed & {Recipe.OS_PIN_BUMP}
    return allowed - {Recipe.OS_PIN_BUMP}


def pin_versions(rows: List[Finding]) -> List[str]:
    """The fixed version the OS gate confirmed in a noble pocket for each pinned row (its first
    non-ESM fixed version, the one the gate checked)."""
    out = {next((v for v in r.classification.fixed_versions if not dpkg.is_esm(v)), None)
           for r in rows if r.classification.pins}
    return sorted(v for v in out if v)


def _sev(s: str) -> int:
    return ["", "negligible", "low", "medium", "high", "critical"].index(s) if s in (
        "", "negligible", "low", "medium", "high", "critical") else 0


class RepoFacts(BaseModel):
    """Current repo values the code checks a model's target against."""
    ruby_version: Optional[str] = None
    dotnet_sdk: Optional[str] = None
    gem_installs: Dict[str, str] = {}          # gem -> version the Dockerfile's gem RUN installs


def repo_facts(deps: Deps) -> RepoFacts:
    try:
        dockerfile = deps.read_repo_file("Dockerfile")
    except OSError:
        return RepoFacts()
    ruby = re.search(r"^ARG RUBY_VERSION=(\S+)", dockerfile, re.MULTILINE)
    sdk = re.search(r"^ARG DOTNET_SDK_VERSION=(\S+)", dockerfile, re.MULTILINE)
    gems = {}
    for line in dockerfile.splitlines():
        if line.lstrip().startswith("#"):
            continue
        for gem, version in re.findall(r"gem install\s+(\S+)\s+-v\s+(\S+)", line):
            gems[gem.strip("'\"")] = version.strip("'\"")
    return RepoFacts(ruby_version=ruby.group(1) if ruby else None, dotnet_sdk=sdk.group(1) if sdk else None,
                     gem_installs=gems)


def _target_problem(recipe: Recipe, target: str, installed: str, fixed: List[str], facts: RepoFacts) -> Optional[str]:
    """Why a target is not acceptable, checked in code (None when it is)."""
    if recipe in TARGET_IS_PACKAGE_VERSION and recipe is not Recipe.OS_ONLY_UPGRADE:
        if fixed and not fixing_version(target, fixed):
            return f"target {target} does not reach the advisory's fix ({', '.join(fixed)})"
        if major(target) is not None and major(installed) is not None and major(target) != major(installed):
            return f"target {target} crosses a major from {installed}: that is a major-jump, not a fix to apply"
    if recipe is Recipe.SETUPTOOLS_PIN:
        if compare(target, "82") != -1:
            return f"setuptools {target} is >= 82, which removed pkg_resources (lessons_learned.md)"
    if recipe is Recipe.RUBY_VERSION_BUMP:
        cur = facts.ruby_version
        if not cur or parse(target) is None:
            return "cannot check the Ruby target against ARG RUBY_VERSION"
        if parse(target)[0][:2] != parse(cur)[0][:2] or compare(target, cur) != 1:
            return (f"Ruby {target} is not a newer release of the current {'.'.join(cur.split('.')[:2])}.x line "
                    f"({cur}): a minor or major Ruby change is a major-jump")
    if recipe is Recipe.DOTNET_SDK_BUMP:
        cur = facts.dotnet_sdk
        if not cur or parse(target) is None or parse(target)[0][:2] != parse(cur)[0][:2] or compare(target, cur) != 1:
            return f"SDK {target} is not a newer SDK on the current channel ({cur})"
    return None


def validate(decision: Optional[Decision], rows: List[Finding], facts: Optional[RepoFacts] = None
             ) -> Tuple[str, Optional[Label], Optional[PlannedFix], str]:
    """(verdict, label, planned fix, note) for one group - the code check on the model's answer."""
    facts = facts or RepoFacts()
    f = rows[0]
    c = f.classification
    if decision is None:
        return "inconclusive", Label.INCONCLUSIVE, None, "plan step gave no decision for this package"
    if decision.action == "defer":
        try:
            label = Label(decision.label or "")
        except ValueError:
            label = None
        if label not in DEFER_LABELS:
            return "inconclusive", Label.INCONCLUSIVE, None, f"plan step used an invalid label {decision.label!r}"
        return "defer", label, None, decision.reason
    try:
        recipe = Recipe(decision.recipe or "")
    except ValueError:
        recipe = None
    if recipe not in RECIPES_FOR.get(c.fix_type, set()):
        return ("inconclusive", Label.INCONCLUSIVE, None,
                f"plan step proposed recipe {decision.recipe!r}, which does not fit {c.fix_type.value}")
    if recipe not in allowed_recipes(rows):
        why = ("the OS gate found it installed with an exact pin: raise the pin" if recipe is Recipe.OS_ONLY_UPGRADE
               else "the OS gate recorded no exact pin for it")
        return "inconclusive", Label.INCONCLUSIVE, None, f"plan step proposed recipe {recipe.value}, but {why}"
    target = (decision.target_version or "").strip()
    if not target:
        return "inconclusive", Label.INCONCLUSIVE, None, "plan step gave no target version"
    per_cve = _cve_rows(rows)
    if recipe is Recipe.OS_PIN_BUMP:
        confirmed = pin_versions(rows)
        if target not in confirmed or any(dpkg.compare(target, v) < 0 for v in confirmed):
            return ("inconclusive", Label.INCONCLUSIVE, None,
                    f"plan step's pin target {target} is not the highest version the OS gate confirmed in a noble "
                    f"pocket ({', '.join(confirmed) or 'none'})")
    if (recipe is Recipe.RUBY_GEM_INSTALL and facts.gem_installs.get(f.package) == target
            and any(r.classification.fixed_versions for r in per_cve.values())
            and all(fixing_version(target, r.classification.fixed_versions)
                    for r in per_cve.values() if r.classification.fixed_versions)):
        # the loaded gem is already fixed; Prisma reads the stale default gemspec (lessons_learned.md)
        return ("defer", Label.RUNTIME_PATCHED, None,
                f"{f.package} {target} is already installed by the Dockerfile's gem RUN: runtime-patched")
    problem = None
    for cve, r in sorted(per_cve.items()):     # each CVE of the group has its own fixed versions
        problem = _target_problem(recipe, target, f.version, r.classification.fixed_versions, facts)
        if problem:
            problem = f"{problem} for {cve}" if len(per_cve) > 1 else problem
            break
    if problem:
        return "inconclusive", Label.INCONCLUSIVE, None, f"plan step's {problem}"
    planned = PlannedFix(group=_group_key(f), fix_type=c.fix_type, package=f.package, version=f.version, path=f.path,
                         cves=sorted({r.cve_id for r in rows}), recipe=recipe, target_version=target,
                         reason=decision.reason, lesson=decision.lesson)
    return "apply", None, planned, decision.reason


def edit_target(recipe: Recipe, package: str, path: str, tool_dirs: Dict[str, List[str]]) -> Tuple[str, str, str]:
    """(recipe, what is edited, where): two plans with the same target and the same edit_target
    make the same edit (one override for two copies of a package, one --only-upgrade entry for
    one source at two versions, one pin for two copies)."""
    if recipe is Recipe.NPM_OVERRIDE:
        return recipe.value, npm_name_from_path(path) or package, tool_dir_of(path, tool_dirs) or path
    if recipe is Recipe.SETUPTOOLS_PIN:
        return recipe.value, "setuptools", ""
    if recipe in (Recipe.REQUIREMENTS_PIN, Recipe.PIP_CONSTRAINT):
        return recipe.value, normalize_pypi(package), ""
    if recipe is Recipe.JARTOOL_BUMP:
        return recipe.value, package, path
    return recipe.value, package, ""


def merge_same_edits(plan: List[PlannedFix], tool_dirs: Dict[str, List[str]]) -> List[PlannedFix]:
    """One entry per edit: plans that make the same edit (same edit_target and target version)
    become one entry carrying the union of their CVEs and every group it covers, so each
    covered row gets the edit's outcome and the decision gate checks every copy."""
    merged: Dict[Tuple[str, str, str, str], PlannedFix] = {}
    for p in plan:
        key = (*edit_target(p.recipe, p.package, p.path, tool_dirs), p.target_version)
        first = merged.get(key)
        if first is None:
            merged[key] = p
            continue
        covers = first.covers or [Covered(group=first.group, version=first.version, path=first.path, cves=first.cves)]
        covers = covers + [Covered(group=p.group, version=p.version, path=p.path, cves=p.cves)]
        merged[key] = first.model_copy(update={"covers": covers, "cves": sorted(set(first.cves) | set(p.cves))})
    return list(merged.values())


def norm_title(title: str) -> str:
    """A lesson title compared loosely: no leading #, bold marks, backticks or final period; case
    and spacing ignored."""
    return " ".join(title.strip().lstrip("#").replace("**", "").replace("`", "").split()).rstrip(".").lower()


BULLET_TITLE = re.compile(r"^\s*- \*\*(.+?)\*\*")


def lesson_titles(lessons: str) -> Dict[str, str]:
    """{normalized title: title} for every entry: a "### " heading, or a bold-led bullet inside one
    (e.g. one standing deferral)."""
    out = {}
    for line in lessons.splitlines():
        if line.startswith("### "):
            out[norm_title(line)] = line[4:].strip()
        else:
            m = BULLET_TITLE.match(line)
            if m:
                out.setdefault(norm_title(m.group(1)), m.group(1).strip().rstrip("."))
    return out


def _bullets(lessons: str) -> Dict[str, Tuple[str, str]]:
    """{normalized title: (title, text)} for every bold-led bullet entry, its text up to the next
    bullet, heading or blank line."""
    out, current = {}, None
    for line in lessons.splitlines():
        m = BULLET_TITLE.match(line)
        if m:
            current = norm_title(m.group(1))
            out.setdefault(current, (m.group(1).strip().rstrip("."), line))
        elif current and line.strip() and not line.startswith("#") and line.startswith(" "):
            title, text = out[current]
            out[current] = (title, f"{text} {line.strip()}")
        else:
            current = None
    return out


def suppression_lesson(lessons: str, package: str, cited: Optional[str]) -> Optional[str]:
    """The title of the standing-deferral entry for this package (the one the plan step cited, or
    the one whose title starts with the package name) when it calls the finding a Prisma
    suppression candidate (e.g. csv-parse, a version-match false positive), else None."""
    entries = _bullets(lessons)
    keys = [norm_title(cited)] if cited else []
    keys += [k for k in entries if k.startswith(norm_title(package) + " ")]
    for key in keys:
        if key in entries and "suppression candidate" in " ".join(entries[key][1].split()).lower():
            return entries[key][0]
    return None


def _conflicts(ids: Dict[str, str], groups: Dict[str, List[Finding]], by_group: Dict[str, Decision],
               lessons: str) -> Tuple[List[str], List[str]]:
    """(one line per lesson the model says the evidence contradicts - write_lesson's input, one log
    line per flag dropped because its title is not an entry of the file or it states no contradiction)."""
    titles = lesson_titles(lessons)
    out, dropped = [], []
    for gid, key in ids.items():
        d = by_group.get(gid)
        if d is None or not d.contradicted_lesson:
            continue
        f = groups[key][0]
        title = titles.get(norm_title(d.contradicted_lesson))
        if title is None or not (d.contradiction or "").strip():
            why = "no such entry in lessons_learned.md" if title is None else "no contradiction stated"
            dropped.append(f"plan_fixes: dropped a contradicted-lesson flag for {f.package} "
                           f"({d.contradicted_lesson[:80]!r}): {why}")
            continue
        cves = ", ".join(sorted({r.cve_id for r in groups[key]}))
        line = f"{f.package} {f.version} ({cves}): lesson \"{title}\" - {' '.join(d.contradiction.split())}"
        if line not in out:
            out.append(line)
    return out, dropped


def plan_fixes(state: RunState, deps: Deps) -> dict:
    groups = _groups(state.findings)
    if not groups:
        return {"log": ["plan_fixes: no fixable package needs a decision"]}
    ids = {f"g{i + 1}": key for i, key in enumerate(groups)}
    described = [_describe(gid, groups[key], deps) for gid, key in ids.items()]
    labels = ", ".join(sorted(l.value for l in DEFER_LABELS))
    lessons = LESSONS.read_text()        # one read: the titles checked are the ones the model saw
    messages = [("system", SYSTEM.format(labels=labels, lessons=lessons)),
                ("human", "Package groups:\n" + json.dumps(described, indent=1))]
    try:
        answer = structured(deps.llm(NODE), PlanAnswer, messages)
        by_group = {d.group: d for d in answer.decisions}
        failure = None
    except Exception as exc:  # noqa: BLE001 - a model failure must not sink the run
        by_group, failure = {}, _err(exc)

    conflicts, dropped = ([], []) if failure else _conflicts(ids, groups, by_group, lessons)
    plan, out, tally = [], [], {}
    verdicts = {}
    facts = repo_facts(deps)
    for gid, key in ids.items():
        rows = groups[key]
        if failure:
            verdicts[key] = ("inconclusive", Label.INCONCLUSIVE, None, f"plan step failed: {failure}")
        else:
            verdicts[key] = validate(by_group.get(gid), rows, facts)
        if verdicts[key][2]:
            plan.append(verdicts[key][2])
        tally[verdicts[key][0]] = tally.get(verdicts[key][0], 0) + 1

    for f in state.findings:
        if _needs_plan(f):
            verdict, label, planned, note = verdicts[_group_key(f)]
            text = (f"planned: {planned.recipe.value} -> {planned.target_version}; {note}" if planned
                    else f"plan: {note}")
            if verdict == "defer":
                # a deferral the lessons also call a suppression candidate: the report's manual list names it
                d = by_group.get(next(g for g, k in ids.items() if k == _group_key(f)))
                title = suppression_lesson(lessons, f.package, d.lesson if d else None)
                if title:
                    text = f"suppression candidate (lessons_learned.md: {title}); {text}"
            f = f.model_copy(update={"classification": f.classification.model_copy(update={
                "label": label, "note": "; ".join(x for x in (f.classification.note, text) if x)})})
        out.append(f)
    plan = merge_same_edits(plan, deps.config.evidence.npm_tool_dirs)
    log = [f"plan_fixes: {len(ids)} packages - " + ", ".join(f"{k} {v}" for k, v in sorted(tally.items()))]
    for p in plan:
        copies = f"; one edit for {len(p.covers)} copies" if p.covers else ""
        log.append(f"plan_fixes: apply {p.recipe.value} {p.package} -> {p.target_version} ({', '.join(p.cves)}{copies})")
    for line in conflicts:
        log.append(f"plan_fixes: the evidence contradicts a lesson - {line}")
    log += dropped
    return {"findings": out, "fix_plan": plan, "lesson_conflicts": conflicts, "log": log,
            "caveats": [f"plan step failed ({failure}); fixable packages are reported inconclusive"] if failure else []}
