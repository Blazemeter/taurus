# Lessons learned: fixing CVEs in the Taurus Docker image

Fix and rebuild reasoning for `prisma_graph`'s steps that use a model: approaches that were
tried and do not work, why, what to do instead, and the condition that lifts each deferral;
and what decides whether a rebuild clears a finding (`judge_rebuild` reads this file too).

**These lessons are binding.** A step must not try a fix this file records as not working,
or call a finding rebuild-clearable against an entry here, unless the entry's re-check
condition is met (and then it says so).

**What belongs here, and what does not.** Only reasoning about *how to fix* a vulnerability,
or *whether a rebuild clears it*. How the run works (order of steps, classification rules,
freshness checks) is code; a broken step is a code change, not an entry here. Every line must
pass the write test: *without this line, would the next run choose a wrong fix, or a wrong
rebuild verdict?* Today's versions,
which packages a scan flagged, and "still not fixed as of scan N" are status, not lessons:
the run looks them up live. The current value attached to a re-check condition is part of
the condition and stays. Replace an entry when it is superseded; never stack old and new.

Seeded on 2026-12-07 from the fix-reasoning entries of `vulnerability_history.md`.

---

## Python

### `urllib3` keeps an exact `==` pin in `requirements.txt`
Bump the `==` pin; do not convert it to a `>=` floor inside a CVE fix. The `==` is the
long-standing idiom for this line, `setup.py` turns it into the wheel's `install_requires`
(it governs the published wheel's reproducibility), and changing pin semantics is a
behavioural change that belongs in its own PR. If it is ever changed, keep the `<3.0.0` cap:
`bzt/bza_retry.py` imports from `urllib3.exceptions`.

### `urwid` is capped at `<4.0.0` on purpose: never lift the cap to clear a CVE
`requirements.txt` pins `urwid>=3.0.2,<4.0.0` (added by #1977: "Urwid 4.0.0 has breaking
changes"). A finding whose only fix is 4.x looks like a plain pin bump but is a breaking
major: `bzt/modules/console.py` imports `urwid.decoration` (`Padding`), `urwid.listbox`
(`SimpleListWalker`) and `urwid.curses_display` (`Screen`), which urwid 4 deleted. The
install succeeds and taurus then fails at import time, which pip cannot warn about.
Label `major-jump`. *Re-check condition:* `console.py` is ported to urwid 4's layout
(`urwid.widget` / `urwid.display`), as its own PR.

### setuptools: vendored CVEs are fixable at 80.10.2, the direct CVE is blocked by `pkg_resources`
`setup.py` imports `pkg_resources` and `build-artifacts.sh` runs `setup.py sdist bdist_wheel`
without build isolation, so the pinned setuptools must still ship `pkg_resources`; 82.0.0
removed it. Keep the pin at `setuptools==80.10.2`: it ships the patched vendored `wheel`
0.46.3 and `jaraco.context` 6.1.0 and still has `pkg_resources` (81.x was never verified).
- Vendored findings (`…/setuptools/_vendor/…`) are fixable only by moving that pin, and only
  up to 80.10.2.
- A direct setuptools CVE whose fix is ≥ 82 is `setuptools-pin`: it cannot be reached
  without breaking the build.
- Before any setuptools bump, check the candidate wheel's `_vendor` contents
  (`unzip -l setuptools-<v>.whl | grep _vendor`) and that `pkg_resources/__init__.py` is present.

*Re-check condition:* `setup.py` stops importing `pkg_resources` (rewrite
`pkg_resources.parse_requirements` with `packaging.requirements.Requirement`, its own PR);
then the pin can go to ≥ 83.0.0 and the direct CVE clears.

### The `bzt -install-tools` copy is fixed through `pip_constraints`, not `requirements.txt`
`/root/.bzt/python-packages/<pyver>/…` is a second copy that `PipInstaller` installs at build
time; `requirements.txt` does not reach it. When it needs a fix, `PipInstaller.pip_constraints`
in `bzt/modules/services.py` is the lever. The same package can be flagged at both paths at
different versions; each occurrence is fixed through its own mechanism.

---

## Java jars

### JMeter / Gatling bundled jars are out of scope, with one recorded exception
Do not repin bundled jars and do not bump `JMeter.VERSION` / `Gatling.VERSION`: a bump only
partly clears the bundled CVEs, carries runtime risk unit tests do not catch, and a JMeter
bump that makes `VERSION == VERSION_LATEST` drops coverage and trips `codecov/project`.
- **Exception, not a precedent: brotli4j in Gatling 3.9.5.** A Dockerfile step after
  `bzt -install-tools` swaps `brotli4j`/`service`/`native-*` 1.11.0 for 1.24.0
  (sha256-pinned), allowed only because that CVE is critical and the swap was tested with
  Gatling 3.9.5 / Netty 4.1.92 decoding `br` bodies. *Removal condition:* the step fails the
  build when the 1.11.0 jars are gone; delete it when the default Gatling bundles
  brotli4j ≥ 1.24.0.

### JarTool jars: fixable by a version constant, but `org.json` has no `VERSION`
The jars Taurus downloads itself (`JarTool` subclasses in `bzt/modules/java/tools.py`) are
fixed by updating the `VERSION` constant (and `REMOTE_PATH` if the coordinate changed), after
confirming the version exists on Maven Central. Prefer leaving them unless there is a reason.
`Json` (org.json) inherits `VERSION = ""` and hardcodes the version twice inside
`REMOTE_PATH = "org/json/json/<v>/json-<v>.jar"`: edit that string. Its `TOOL_FILE` is the
version-less `json.jar` and installation only checks the file exists, so a bump never
replaces an existing `~/.bzt/selenium-taurus/json.jar` on a persisted `~/.bzt` (fine for the
image, built from an empty `/root/.bzt`), and a user's `json-jar: {version: ...}` override is
a silent no-op. **Do not change either in a CVE bump** (do not add a `VERSION` or a
`TOOL_FILE = "json-{version}.jar"`): they alter a user-facing contract and belong in their own PR.

---

## Ruby gems (`/usr/local/rbenv/`)

### Never delete a default gem's gemspec to silence the scanner
For a pure default gem the code lives in Ruby's stdlib. Deleting
`specifications/default/<gem>-<old>.gemspec` makes Prisma go quiet while `require` loads the
old stdlib copy: verified in the published image (`ERB.version` 4.0.4 and `JSON::VERSION`
2.9.1 still loaded after the purge). `gem install` / `gem update` alone never clears a
default-gem finding either: the old default gemspec stays, and Prisma reads it.

### Bump `ARG RUBY_VERSION` first; it is the only real fix for a default gem
A newer Ruby in the current minor line that bundles the fixed gem replaces the stale default
gemspec and deletes work (3.4.9→3.4.10 cleared net-imap and erb; 3.4.10→3.4.11 cleared
resolv). Check before writing any gem install:
- default gems: `raw.githubusercontent.com/ruby/ruby/<tag>/lib/<gem>/version.rb`
  (json: `ext/json/lib/json/version.rb`); bundled gems: `…/<tag>/gems/bundled_gems`;
  tag format `v3_4_12`;
- ruby-build has the version: `api.github.com/repos/rbenv/ruby-build/contents/share/ruby-build/<version>`
  (availability changes within days: re-check every run);
- the default gemspec dir of a stock image, which is what Prisma reads:
  `docker run --rm ruby:<ver> sh -c 'ls "$(ruby -e "print Gem.default_specifications_dir")"'`
  (`Gem.dir` is the wrong variable in the official image).

A newer Ruby *minor or major* that bundles the fix is `major-jump`, never applied in a CVE
fix: it changes the runtime customers' Ruby scripts run on.

### Otherwise `gem install <gem> -v <fixed>` in `runtimes`, plus the runtime assertion
`gem install json` compiles a native extension: keep gem installs in the `runtimes` stage
(`final` has no compiler). Never `gem update` (not reproducible). Add the gem to the
assertion's `want` list, which checks `Gem.loaded_specs[<gem>].version` (what `require`
loads) and aborts the build otherwise; keep `want` exhaustive, including gems Ruby now
bundles correctly, so a Ruby downgrade also fails the build. Do not add `<Const>::VERSION`
fallback arms: they cannot tell activation from a stdlib fallback (the existing `ERB.version`
arm stays, do not strip it). Dry-run the assertion in a stock non-slim `ruby:<ver>` container
in both directions before pushing.
**Accepted cost:** Prisma keeps reporting the old version from the kept default gemspec
(`json` 2.9.1) although the loaded code is patched: label `runtime-patched`. *Re-check
condition:* a ruby-build-available Ruby in the current minor bundles `json` ≥ 2.19.9; then
bump Ruby, delete the gem install, keep its `want` entry set to the bundled version.
A Prisma suppression ("stale default gemspec; loaded code is patched") is the other
legitimate route. (3.4.12 ships 2.9.1; the 2026-12-02 run found 3.4.13, the newest in
ruby-build, still ships it.)

### Bundled (non-default) gems are different: removing the old version is a real fix
Their code lives in `gems/<gem>-<v>/lib`, so after `gem install <gem> -v <fixed>` the old
version is just stale files, and Prisma reads `specifications/<gem>-<old>.gemspec`,
`gems/<gem>-<old>/` and the cached `cache/<gem>-<old>.gem` (net-imap 0.5.8 stayed flagged
until the cached `.gem` was removed). Remove the old version (`gem uninstall <gem> -v <old>`,
or delete those three paths) and assert in the build that it is gone. Tell the kinds apart
on the unpatched image: `.rb`
files in the gem dir and no stdlib copy → bundled; empty gem dir and a stdlib copy → pure
default (never remove anything).

---

## npm

### Overrides must be written before `RUN bzt -install-tools`
The `overrides` `package.json` pre-seeded into `/root/.bzt/newman/` and
`/root/.bzt/selenium-taurus/mocha/` only takes effect if it exists before the step that
installs Newman / Mocha. JSON has no comments: put the `# remove when …` marker on the
Dockerfile `RUN` that writes it.

### An override's removal condition names every package that pins it, not the flagged paths
Before writing `# remove "<pkg>" when ...`, list every package in the tool's resolved tree
that requires `<pkg>`, at the version the tree installs (not `dist-tags.latest`). The scan's
`Path` misses a parent npm deduped: `semver` was flagged under `newman` and
`postman-collection-transformer`, but `postman-collection` pins it too (newman 6.2.3 -> 7.6.3,
postman-collection 4.4.0 -> 7.5.4, postman-collection-transformer 4.1.8 -> 7.5.4). The
override goes only when all of them declare a range that admits the fixed version.

### The Newman overrides are guarded on an exact Newman version
The block applies only when the current Newman equals the guarded version (today `6.2.3`).
When Newman releases a new version the guard goes false, the build logs
`WARNING: Newman <v> found (expected <guard>)`, and every override is skipped at once
(2026-10-16: the whole lodash/flatted/handlebars/node-forge/uuid/underscore/jose/qs batch
came back). If a batch of Newman CVEs reappears at once, check this guard first; moving it
to the new version is the fix, after re-verifying the overrides against that version.

### A caret-range override already covers in-range fixes: do not raise the floor
Every override is a caret range re-resolved at build time, so a newer in-range release lands
on the next rebuild with no edit: if the fixed in-range version was published after the
image's build, the finding is rebuild-clearable and needs no change (the run checks this by
re-resolving today). Editing the printf block to raise the floor of an in-range fix pins
something already handled. Raise or add an override only when the fix is outside the range
today's resolution picks.

### Standing deferrals (overrides would break the tool)
- **`@faker-js/faker` 5.5.3 in Newman (fix 10.5.0).** Not overridable: `postman-collection`
  pins it exactly (also in its latest 5.3.1); 10.x is ESM-only while postman-collection is
  CommonJS (`require()` fails); and postman-collection calls APIs removed in v8–v10
  (`faker.address.*`, `datatype.number`, …) behind Postman dynamic variables. Label
  `major-jump`. *Re-check:* a `postman-collection` release pinning faker ≥ 10.5.0 or
  dropping it.
- **`file-type` 3.9.0 in Newman (fix 16.5.4 / 17.1.3).** A 3→16 major jump (v16 is an
  ESM-only rewrite) reached through `postman-collection`, which pins exactly 3.9.0: there is
  no range to widen. `major-jump`. *Re-check:* a `postman-collection` release pinning
  file-type ≥ 16.
- **`csv-parse` 4.16.3 in Newman (fix 7.0.2).** Two reasons. (1) Not reachable as Newman uses
  it: the advisory needs `group_columns_by_name`, which does not exist in 4.x, and Newman
  passes neither it nor its 4.x equivalent - a version-match false positive. (2) Forcing it
  breaks Newman: csv-parse 4 exports a callable, 5+ export a namespace, and Newman calls
  `require('csv-parse')(data, …)`, so `-d` with CSV data fails at runtime with
  `parseCsv is not a function` (JSON-data integration tests would not catch it).
  `major-jump`, and because of (1) also a Prisma suppression candidate. *Re-check:* a Newman
  release declaring csv-parse ≥ 7.0.2, or the advisory gaining a 4.x line.
- **`diff` 7.0.0 in Mocha (fix 8.0.3).** No 7.x fix line; mocha 12 declares `diff ^9`, but
  clearing it means a mocha 11→12 bump (changes the runner customers' Mocha scenarios use,
  touches `bzt/modules/javascript.py` and its coverage) for a low. `major-jump`.
  *Re-check:* mocha 12 adopted for its own reasons, or a diff ≥ 8.0.3 backfix in mocha 11.x.
- **`glob` / `minimatch` in Mocha and inside npm.** The `minimatch` advisories have no
  backfix (fixed in 11.0.1 and 11.0.8), and mocha 12's `minimatch ^10.2.2` sits inside both:
  a mocha 11→12 bump does not clear them. `glob` differs per CVE: CVE-2026-118773 has a 13.0.7
  backfix beside 14.0.2, while CVE-2026-144291 and CVE-2026-137196 are fixed only in 14.0.6.
  So mocha 12's `glob ^13`, or an npm bundling glob ≥ 13.0.7, clears CVE-2026-118773 alone; the
  other two still need 14.x, which neither reaches. The Mocha copy (glob 10.x) is `major-jump`
  either way (10→13 or 10→14); npm's copies are `upstream-not-bundled`. *Re-check:* a mocha
  release pulling `glob` ≥ 14.0.6 / `minimatch` ≥ 11.0.8, or an npm 11.x release bundling them.
- **`brace-expansion` 2.x in Mocha.** The only fix is a 2→5 major; 2.1.4 is already the 2.x
  maintenance tip. Not worth an override for a CVSS-0 low: `low-value`. *Re-check:* a 2.x
  backfix in the advisory, or a Mocha whose `minimatch` pulls ≥ 5.0.8.

The general lesson behind csv-parse: an advisory range starting at `introduced: 0` is not
evidence the old major was audited. When a fix crosses a major, check whether the vulnerable
code path is reachable with the options the consumer actually passes before weighing it.

### npm's own bundled deps: bump npm, never patch inside it
- `cd /usr/lib/node_modules/npm && npm install <dep>@<fixed>` does not work: npm re-resolves
  its own `package.json`, hits unpublished `@npmcli/docs`, and the build fails with a 404.
- Unpacking a fixed dep into npm's own `node_modules` by hand (the 2025 cross-spawn fix) is
  path-dependent, has no clean removal, and was undone by the next npm. Never do it.
- Do not move to `npm@12` to clear npm-internal findings: 12.x has bundled older deps than
  11.x before. The fix is an npm 11.x release that bundles the fixed dep (label
  `upstream-not-bundled` until then).
- A "fixed" bundled version has a shelf life: re-read the lockfile every run.

---

## .NET SDK

### A runtime finding at `/usr/share/dotnet/dotnet` is genuine; the SDK bump fixes it
The runtime ships inside the SDK tarball. Bump `ARG DOTNET_SDK_VERSION` and
`ARG DOTNET_ASPNET_MIN` (both before the first `FROM`) and `DOTNET_SHA512` in `runtimes`; map
SDK to runtime through the release's `aspnetcore-runtime.version` (feature-band numbers do
not track runtime patch numbers). Keep `DOTNET_SDK_VERSION` re-declared bare in `runtimes` and
`final`: a parent stage's default does not propagate, and an empty value makes every
`.deps.json` patch step skip silently with a green build.

### Re-check every `.deps.json` sed against a fresh extraction of the new tarball
The seds fail open (`|| true`, `xargs -r`): a dead sed looks like a working one. Delete a sed
whose literal search string no longer occurs. A sed's target version must never be below the
highest version the new SDK ships natively, or the bump downgrades metadata (8.0.426 nearly
did this with `System.Security.Cryptography.Xml`). The seds are case-sensitive and rewrite
only the library key; the lowercase `"path"` field shows what the SDK really ships. Never
run the Dockerfile's sed against your reference extraction (it mutates it); re-extract.
Keep the Roslyn `.deps.json` Xml sed: those CVEs are absent *because* it hides the native
7.0.1, so their absence does not make it removable.

### The `dotnet-format.deps.json` `Microsoft.Build 17.11.31` sed was removed
8.0.425 ships `Microsoft.Build 17.11.48` natively, so the sed's search string occurs nowhere.
*Re-add condition:* a future SDK reintroduces a flagged `17.11.x`; grep that tarball for the
literal string first.

### `dotnet-format` still ships `System.Security.Cryptography.Pkcs` 8.0.1
A genuinely old DLL; Microsoft has not serviced the copy dotnet-format bundles, and bzt never
runs dotnet-format. Leave it as manual: no `.deps.json` sed (that would hide the old DLL,
not replace it); a Prisma suppression is the right route. *Re-check:* an SDK whose
`dotnet-format.deps.json` reads Pkcs ≥ 8.0.2.

---

## OS packages (Dockerfile `--only-upgrade` list)

### Add only packages the scan flags, unpinned, and sweep the block for dead names
Add the binary package name to the existing unpinned `--only-upgrade` list with its CVE in the
block's comment. Never sweep in unflagged packages: every entry is a maintenance liability.
`--only-upgrade` skips absent names silently: two entries were dead for months after Ubuntu's
64-bit `time_t` transition renamed libraries with a `t64` suffix (`libgnutls30` →
`libgnutls30t64`, `libpipewire-0.3-0` → `libpipewire-0.3-0t64`; siblings such as
`libpipewire-0.3-common` were not renamed). Whenever the block is edited, run the dead-name
sweep and report any `DEAD:` name:
```bash
docker run --rm ubuntu:24.04 sh -c \
  "apt-get update -qq >/dev/null 2>&1; for p in <all packages from the block>; do
     c=\$(apt-cache policy \$p 2>/dev/null | awk -F': ' '/Candidate/{print \$2}')
     { [ -z \"\$c\" ] || [ \"\$c\" = '(none)' ]; } && echo \"DEAD: \$p\"; done"
```

### Do not prune unpinned `--only-upgrade` entries
An unpinned entry is forward protection: it picks up security updates published after the
base tag was built, which `FROM ubuntu:24.04` alone would not. Prune pins, `sed` patches and
npm overrides (they go stale); remove an unpinned entry only when the package is gone from
the image entirely.

### Exact pins are a last resort
A pinned `--only-upgrade <pkg>=<ver>` breaks the build the moment Ubuntu supersedes that
version. Use it only to guarantee one specific version, in its own `RUN`, with a
`# remove when …` marker; never to force something an unpinned line already covers.

---

## Rebuild decisions

Whether a plain rebuild clears a finding (`judge_rebuild`), where the evidence alone misleads.

### A Prisma-`needed` Ubuntu-archive row is never rebuild-clearable
Ubuntu-archive packages only: not NodeSource's Node.js, not npm / PyPI rows.
When Prisma's Fix Status is not "fixed in" (needed, deferred, ...), its record has no fixed
version and it flags the row at every version. A rebuild that installs Ubuntu's fix patches
the binary but clears nothing in the scan, so merging a republish PR for it promises a removal
that does not happen. Measured on branch build #606: `tar`, `cups` and `libxi` arrived at
exactly Ubuntu's fixed versions and all 10 of their CVEs were still reported, still `needed`.
Such a row is a suppression candidate once the image runs the fix, never rebuild-clearable
and never a code fix (an apt line would not clear it either). The run enforces this in code.
*Re-check:* the row is judged normally once Prisma's status reads "fixed in" (it flips on its
own as Prisma's feed catches up, e.g. libsoup3 and gst-plugins-good on 2026-09-21).

---

## Scanner appeasement

### Do not rewrite metadata to silence the scanner
The Firefox `/var/lib/dpkg/status` sed ("replace firefox version to make security scanners
happy") is the pattern not to repeat: it tells the scanner something untrue and can confuse
apt. First ask true or false positive: true → fix the package; false → a Prisma Cloud
suppression with a documented reason. The `.deps.json` seds are the same kind of appeasement;
before extending them, prefer a suppression.
