---
name: prisma-taurus
description: Use when the user wants to check, fix, or verify Prisma Cloud vulnerability scan results for the Taurus Docker image (blazemeter/taurus:unstable). Run this skill on Opus 5 (1M context) or newer — choosing and applying the correct CVE fix requires strong reasoning.
---

## Model requirement — Opus 5 (1M context) or newer

> **Before doing anything else, confirm the active model is Opus 5 (1M context) (`claude-opus-5[1m]`) or a later, more capable model. If it is not, STOP and tell the user to switch with `/model` and re-invoke `/prisma-taurus` — do not proceed on a weaker model.**
>
> This is a **floor, not a pin.** A newer or more capable Opus-class model than the one named here satisfies the requirement — say so and continue rather than stopping. Only an older or smaller model (Sonnet, Haiku, or a prior Opus generation) is grounds to stop. **The 1M-context variant is part of the floor, not optional** — this run reads this skill, `vulnerability_history.md` and a 300+ row scan CSV, so a 200k-context Opus does not qualify.
>
> If a newer model has made the named floor stale, **say so in your first message and proceed.**
>
> Why: this skill makes real, hard-to-verify decisions — classifying each CVE by `Path`, choosing the right fix mechanism, recognizing traps like the Ruby default-gem problem or scanner appeasement, and reasoning about whether a fix will actually land in the image before opening a PR. Weaker models miss these and produce fixes that silently don't work. Skills run on the session's active model (there is no frontmatter field that forces a model), so the model must be set by the user before running.

## Overview

End-to-end vulnerability management for the Taurus Docker image. Fetches the latest Prisma Cloud scan, classifies findings into auto-fixable and manual categories, applies all safe fixes, runs unit tests, gets an independent local code review (if a review skill is available) and amends accepted fixes **before pushing**, then **builds the fixed branch into a Docker image and re-scans it** to confirm the fixes actually land in the real image. A PR that claims a fix is opened **only after** that branch scan shows the fixed versions gone (step 15's gate) — never at an early stage. Three variants carry no fix (the first two also skip the branch build): **R-only** (rebuild-clearable findings; merging republishes `unstable` and clears them), **notes-only** (the run learned a durable lesson worth recording), and the **failed-fix** route (notes-only, or R-only when `R > 0`) when the decision gate rejects a fix. None of them may claim a verified fix — see step 15. The PR then requests a GitHub Copilot review and triages it once (only when Copilot is configured for the repo, step 15b), and finally posts a "ready for review" summary to Slack (best-effort; on a Jenkins-triggered run, this posts even when there was nothing to fix, so a scheduled run is never silent).

**Why verify before the PR:** unit tests do not exercise the Dockerfile (gem/npm/apt changes) and a fix that "looks" applied can be a no-op against the scanner (e.g. `gem update` installs a patched gem but leaves the vulnerable Ruby *default-gem* version on disk, which Prisma still reports). The `taurus-branch-builder` Jenkins job can build any branch into an image and scan it with Prisma — so the fixes are proven in the image *before* a PR is created, not assumed.

**`vulnerability_history.md` takes priority over this file.** Read it before classifying or fixing anything. Every lesson a run learns goes in the notes. When the two conflict, follow the notes.

## When to Use

- User asks about Taurus CVEs, vulnerabilities, or security scan results
- User wants to fix vulnerabilities found in `blazemeter/taurus`
- User wants to verify that a previous fix resolved a CVE
- User asks to run or check the Prisma scan for Taurus

## Common Mistakes

- **Triggering `taurus-community-master` (the publish job) without explicit approval** — it overwrites the public `unstable` tag and notifies the team channel. "I want the CVE gone" is NOT approval to publish; ask, state the side effects, and wait for a yes
- **Trying to publish with `taurus-branch-builder`** — it only pushes to internal GCR, never Docker Hub, so its image can't be consumed by taurus-cloud (`FROM blazemeter/taurus`). Nothing can promote a branch image; only `taurus-community-master` publishes
- **Reporting "nothing to do" when the real answer is "rebuild"** — a finding already covered by an unpinned Dockerfile line, whose patch was published after the image was built, needs no code change but is not "nothing". Classify it as R (category 4) and say so
- Triggering a new scan when a valid one already exists (one already ran **in the last 24 hours** and after the last `unstable` push) — always check first
- **Fixing JMeter/Gatling-bundled CVEs** — any finding whose `Path` is under `/root/.bzt/jmeter-taurus/` or `/root/.bzt/gatling-taurus/` is out of scope. Do not repin jars and **do not bump `JMeter.VERSION` / `Gatling.VERSION`** (a version bump is a JMeter/Gatling fix). List them only.
- Writing off a `/usr/share/dotnet/sdk/` CVE as manual without checking whether a .NET servicing release fixes it — most do, and the fix is an SDK bump (see category 2). Adding a `.deps.json` `sed` to silence one is never an auto-fix. **Note `/var/lib/dpkg/status` is NOT appeasement** — it's the normal path for every OS/apt package; see category 2
- **Assuming a package is uncovered because it's absent from the `--only-upgrade` list** — it may be installed unpinned elsewhere in the Dockerfile, as an *automatic dependency* of something else, or by an `apt-get install` that a tool the Dockerfile runs issues itself (e.g. `bzt -install-tools` → Playwright `--with-deps`), which makes the finding R. `grep <pkg> Dockerfile` is not a coverage test. Prove provenance from the master build log's apt output before adding an entry (see "Prove provenance" under OS packages)
- Removing the worktree after a test failure — leave it in place on a local run (on Jenkins the workspace is wiped anyway; see step 10)
- **Opening the PR before the branch scan confirms the fixes** — push the branch, build+re-scan it via `taurus-branch-builder`, compare against the baseline, and create the PR ONLY if step 15's gate passes. The PR comes only after that verification — never early.
- **Trusting that a Dockerfile fix landed just because the build succeeded** — always confirm in the branch scan that each fixed package's vulnerable version is actually gone (except an accepted Ruby default gem — see step 15, check 1). A Ruby *default gem* installed by `gem install` keeps its old default gemspec, which the scanner still reports; only a Ruby bump clears it.

## Image target

| Image | Registry | Tag | Artifact |
|---|---|---|---|
| `blazemeter/taurus` | Docker Hub (public) | `unstable` | `taurus.csv` (CSV) |

`unstable` is normally the latest master build — pushed by Jenkins on every merge to master (step 4 checks which build produced it). This is the image to scan before a release.

## Credentials

Read from environment variables — never prompt, never hardcode:

```bash
JENKINS_USERNAME   # BlazeMeter Jenkins username
JENKINS_TOKEN      # Jenkins API token
GITHUB_TOKEN       # GitHub personal access token
```

If any of the **three above** is missing, stop and tell the user which one is absent.

**Optional — Slack notification (step 17 only):**

```bash
SLACK_BOT_TOKEN          # Slack bot token (xoxb-...) — posts the "ready for review" message
SLACK_SPARTA_CHANNEL_ID  # Slack channel id (C...) to post it to
```

These two are **optional and best-effort**: if either is unset, the skill does **not** fail, block, or prompt for them — it builds the message it would have sent and **prints it instead of posting** (see step 17). (The bot must be a member of the channel, or the post returns `not_in_channel`.)

**Jira** (used by the ticket-creation step before the PR) is accessed through the **Atlassian MCP**, not an env var — it authenticates as the developer running the skill (that's how the ticket gets assigned to them). No token to set. Note: interactively-authenticated MCP servers may be **absent in headless/cron runs**; if the Atlassian tools aren't available, create the PR without a Jira ticket and flag that the ticket must be created manually — don't block the PR.

## Polling long-running jobs (steps 2, 3, 14, 16, and the republish reference section)

This skill can be invoked headlessly via `claude --print` (e.g. from a Jenkins job) — a single, non-interactive invocation with no later turn for anything to arrive into. Every poll in this skill (waiting on `prisma-cloud-ondemand-scan`, `taurus-branch-builder`, `taurus-community-master`, or Copilot's review) must be **one status check per separate, synchronous Bash tool call** - never:
- a single shell loop (`for`/`while` with `sleep N` inside) that sleeps for the whole wait duration in one call, or
- `run_in_background: true` on the Bash call, `Monitor`, `ScheduleWakeup`, `Task`, `Agent`, or any other mechanism that defers execution and ends your turn expecting to be re-invoked later.

**Both of these have been observed causing a real, unattended run to end early with a false "success"** (in `blazect-asset-catalog`'s equivalent `all-vulnerabilities` skill, which this section's wording mirrors): once a shell loop that sleeps for 35+ minutes gets silently moved to a background task by the harness, or the model explicitly backgrounds the wait itself, ending the turn to "wait for it" just exits the process - the triggered job keeps running with nothing left to ever collect its result. If a plain foreground `sleep` is blocked (builds #5 and #6 hit this), do not substitute a deferred mechanism - use `python3 -c "import time; time.sleep(N)"` instead, in the **same** Bash call as the status check; it keeps your own turn alive, which is all the rule requires. Only if no in-turn delay works at all, repeat the check immediately with no delay; a tight busy-poll is wasteful but safe, backgrounding is silently fatal.

Check, decide, and if not done, make a fresh Bash call to check again - repeated across as many separate calls as the wait needs, never looped or deferred inside one.

**One exception for `Agent`:** the reviewer subagent that `superpowers:requesting-code-review` dispatches in step 12 is allowed (phase 1 only; the Jenkinsfile allows `Agent` there). Run it in the **foreground** (never `run_in_background: true`) and wait for its result in the same turn. Never use `Agent` to wait on a scan or a build.

## Fix classification rules

Before applying any fix, classify each CVE — first through the **category-0 pre-filter, which keys on `Fix Status` rather than `Path`**, then **by its `Path`** (for everything else the path is the definitive identifier of what the vulnerable component belongs to). Apply the categories in this order — the first match wins, with **one exception**: a finding that matches category 3 (auto-fixable) must ALSO be tested against **category 4 (rebuild-clearable)** before any fix is applied. Category 4 is not reached by first-match-wins — it is a mandatory gate on category 3, because an R finding looks exactly like an auto-fixable one and "fixing" it produces a brittle pin for something already handled.

**0. Pre-filter — not fixable in a standard build → straight to Z, before any path matching.** These are recognised by `Fix Status` or by the *kind* of component rather than by directory, so a path-based category would never catch them. Screening them out first is what keeps the OS row of category 3 from being handed something `apt` can't install:
- **Ubuntu Pro ESM** — the **only** fixed version(s) offered end in `+esmN` or `~esmN` (e.g. `7:6.1.1-3ubuntu5+esm5`). If a non-ESM fixed version is also listed, use that one and do not pre-filter. Not installable without an Ubuntu Pro subscription; plain `apt-get` fails and `--only-upgrade` cannot reach it. **55 of the 165 OS findings in scan #216 were this** (ffmpeg ×39, gnuplot ×7, python-pip ×3, openexr ×3, gst-plugins-bad1.0, qtbase-opensource-src, fonttools) — i.e. the majority of OS findings with a `fixed in` version. Do not add these to the upgrade list.
- **Go libraries compiled into a binary** — `Path` is `/usr/bin/k6` (`net/http`, `crypto/tls`, `encoding/xml`, …). Only an upgrade of the k6 apt package can change them, never a library-level fix.
- **JDK CVEs whose only fix is a later Java major** — `Path` under `/usr/lib/jvm/…` with `Fix Status` like `fixed in 22.0.1, 18, 12` (no 11.x fix exists). Unreachable by `apt --only-upgrade`; moving JMeter off OpenJDK 11 is a runtime-compatibility decision, not a CVE-run change.
- **The distro (apt) `pip`** — `Path` `/usr/lib/python3/dist-packages/pip-*.dist-info`. Noble's pip fixes are `+esmN` or a pip version apt doesn't carry. Only this path is `distro-pip`: a Prisma-proprietary `open` row (e.g. `PRISMA-2022-0168`) on the pip-upgraded `/usr/local/lib/python3.x/dist-packages/pip-*` copy is `no-released-patch`.

> Note the distinction from category 4: these have **no reachable fix at all** (monitor), whereas an R finding's fix **exists and lands by itself** on a rebuild. Both mean "no code change", for opposite reasons. Full rationale in `vulnerability_history.md` → "Findings that are NOT fixable in a standard build".

**1. JMeter / Gatling bundled → DO NOT FIX, monitor only:**
- `Path` contains `/root/.bzt/jmeter-taurus/` (e.g. `/root/.bzt/jmeter-taurus/5.5/lib/tika-core-1.28.3.jar`)
- `Path` contains `/root/.bzt/gatling-taurus/` (e.g. `/root/.bzt/gatling-taurus/3.9.5/lib/netty-codec-http-4.1.92.Final.jar`)

These jars (netty, log4j, tika, batik, xstream, jackson, logback, pebble, dnsjava, json-smart, json-path, commons-*, etc.) ship **inside** the JMeter/Gatling distributions. Taurus does not pin them individually, and **we do not remediate them** — not by replacing jars, and **not** by bumping the JMeter or Gatling version (a version bump is itself a JMeter/Gatling fix, only partially clears the CVEs, and carries runtime/behavioral risk). Display them in the report under "JMeter/Gatling — not fixed (out of scope)", never patch them (one recorded exception, brotli4j, lives in the notes; it is not a precedent).

**2. Scanner appeasement → flag as manual, never auto-fix:**
- `Path` contains `/usr/share/dotnet/sdk/` **and no .NET 8.0 servicing release fixes it** — e.g. `dotnet-format`'s bundled `System.Security.Cryptography.Pkcs` 8.0.1, which Microsoft hasn't serviced (monitor).

> ⚠️ **Check for a servicing fix before putting an SDK row here.** Most `/usr/share/dotnet/sdk/` rows are versions Microsoft actually shipped in the SDK, not strings a `sed` wrote — read the file's lowercase `"path"` field, which no sed touches. The row is **category 3 → .NET SDK bump** only if a release **newer than the current `ARG DOTNET_SDK_VERSION`** names the CVE in its `cve-list` (snippet in the .NET SDK bump section) **and** that release's tarball ships the fixed version **in the flagged file** (check its lowercase `"path"`). If the SDK is already the latest, or the newer tarball still ships the old version in that file (e.g. `dotnet-format`'s Pkcs 8.0.1, although 8.0.32's `cve-list` names its CVEs), it stays here (ordinary in-run work; #2035 and #2037 both did this). Never let the path talk you out of that check. Prisma truncates `Fix Status` with `,...`, so it can't tell you no 8.x fix exists.

> ⚠️ **`/var/lib/dpkg/status` is NOT in this category — it is the normal path for every OS/apt package.** This scanner reports **all** OS findings at `/var/lib/dpkg/status` (verified: scans #204, #215, #216 contain **zero** empty-path rows and 135/153/165 dpkg-path rows respectively). Treating that path as appeasement writes off *every* OS finding in the scan — in #216 that would have been 165 of 316 rows, including 16 with a real, non-ESM `fixed in` apt version (71 before removing Ubuntu Pro ESM). Route these to the **OS package** row of category 3 (then the category-4 gate), exactly like the libheif worked example in category 4 — whose finding also sat at `/var/lib/dpkg/status`.
>
> What genuinely belongs here is the *action*, not the path: **do not `sed`-patch `/var/lib/dpkg/status` to change a version string and silence the scanner** (see the Firefox `/var/lib/dpkg/status` sed in the Dockerfile, under "replace firefox version to make security scanners happy" — the pattern not to repeat; `vulnerability_history.md`, "When the scanner flags something that looks like a version string issue" explains why it should not have been done). A Prisma Cloud suppression is the preferred route for a genuine false positive; the sed is a gated last resort, reachable only through step 18.

**3. Auto-fixable → apply automatically (remaining CVEs where `Fix Status` starts with `fixed in`):**

> ⚠️ **Gate first:** before applying anything from this table, run the **category-4 (rebuild-clearable)** check below. If the finding is R, it needs **no change at all** — stop here for that finding.

| Path pattern | Fix type | Where to fix |
|---|---|---|
| `/root/.bzt/newman/node_modules/` | npm override | Dockerfile newman `package.json` printf block |
| `/root/.bzt/selenium-taurus/mocha/node_modules/` | npm override | Dockerfile mocha `package.json` printf block |
| `/root/.bzt/selenium-taurus/*/node_modules/` | npm direct package | `bzt/modules/javascript.py` PACKAGE_NAME constant |
| `/root/.bzt/selenium-taurus/<tool>.jar` (a `JarTool` jar Taurus downloads itself) | JarTool version | `bzt/modules/java/tools.py` — permitted but discouraged (step 11); recipe and exceptions in `vulnerability_history.md`, "When a Java jar has a CVE" |
| `/usr/lib/node_modules/npm/node_modules/` | npm-internal bundled dep | Check the **latest npm 11.x**'s lockfile: if it bundles the fixed version → **R** (the existing `npm i -g npm@11` picks it up on rebuild); if it still bundles the vulnerable version → **monitor** (no upstream fix reachable). There is **no clean in-place override** (see "npm-internal bundled deps" section) |
| `/usr/local/rbenv/` or `/usr/local/lib/ruby/` | Ruby gem | bump `ARG RUBY_VERSION`, else Dockerfile `gem install <gem> -v <fixed>` + runtime assertion (see Ruby gems section) |
| `/usr/share/dotnet/` (runtime, e.g. `/usr/share/dotnet/dotnet`, or `sdk/` when a servicing release fixes it — see category 2) | .NET SDK | Dockerfile `ARG DOTNET_SDK_VERSION` + SHA512 bump (see .NET SDK bump section) |
| `/var/lib/dpkg/status` (the usual case), OS path (`/usr/lib/`, `/lib/`), or empty path — **excluding** `/usr/lib/node_modules/npm/node_modules/` (npm-internal, see row above) | OS package | **Apply the category-0 pre-filter, then the category-4 (R) gate — provenance before date (see step 0 of the OS packages section). Most OS findings are R.** If not R → add the package to the Dockerfile's existing **unpinned** `--only-upgrade` list (see OS packages section) |
| Python pkg, `Path` under `/root/.bzt/python-packages/<pyver>/...` | `bzt -install-tools` Python copy (unpinned) | **Usually R** — rebuild clears it; NOT `requirements.txt` (see Python case 6) |
| Python pkg, `Path` under `/usr/local/lib/python3.x/...` | Python package | `requirements.txt` (feeds the wheel's `install_requires`) or a dedicated Dockerfile `pip install` step — **classify by case (1–4)**, see Python section |
| Python pkg, `Path` under `/usr/lib/python3/dist-packages/...` | distro Python (apt) | Dockerfile `apt-get install --only-upgrade`/`apt-get purge` (NOT `requirements.txt`) |

> **Note:** the `/root/.bzt/jmeter-taurus/*` and `/root/.bzt/gatling-taurus/*` paths are intentionally **absent** from this auto-fixable table — they belong to category 1 (do not fix). Do not reintroduce JMeter/Gatling jar fixes or version bumps.

CVEs where `Fix Status` is not `fixed in ...` (e.g. `needed`, `deferred`, or empty) → display only, unless step 15's npm/PyPI lookup (Maven too, for a JarTool-path jar; run it for these rows now, before step 6) proves a fix: then treat the row as `fixed in <v>` (category-4 gate first). Proved means OSV, re-queried at the candidate version, returns zero advisories for this CVE (match `id` or `aliases`) while the query at the installed version lists it. `PRISMA-*` IDs are Prisma-proprietary: OSV can neither prove nor disprove them, so skip the lookup and keep them display-only (`no-released-patch`).

**4. Rebuild-clearable (R) → NO code change; a republish of current master clears it.**

A finding can be `fixed in <v>` and fully handled by the repo *already*, yet still show up — because the image is **older than the patch**. The Dockerfile resolves several things at build time rather than pinning them (**every unpinned `apt-get install`** — whose automatic dependencies are resolved fresh too — plus `apt-get install --only-upgrade <pkgs>` with no version pins, `npm i -g npm@11`, `bzt -install-tools`, `FROM ubuntu:24.04`), and `Jenkinsfile` builds with `--no-cache`. So **identical code produces a different image at a different time.** Nothing to fix — the fix is already in the Dockerfile; the published image just predates it.

Classify a finding as **R** when ALL of these hold:
- `Fix Status` starts with `fixed in`, and
- the package is **already covered by an unpinned line** — it's in the `--only-upgrade` list, **or is installed unpinned by any earlier `apt-get install` — a Dockerfile one, an automatic dependency of one (never named there), or one issued by a tool the Dockerfile runs (e.g. `RUN bzt -install-tools` → `npx playwright install --with-deps`, `bzt/modules/javascript.py`, whose package list exists nowhere in this repo)** (prove this per step 0(a) of the OS packages section; these are the sources most often missed), or comes from `npm i -g`, `bzt -install-tools`, or the base image — and
- a release containing the fix **exists upstream now** and the unpinned line would pick it up on a rebuild, and
- the fixed version was **published after the scanned image's build started**.

> **R vs monitor — the distinguishing test.** Both mean "no code change", so keep them apart: the fix **exists now** and an existing unpinned line would install it → **R** (a rebuild clears it). The fix does **not** exist in any release that line would pick up → **monitor** (nothing clears it yet). *Example:* `undici` was monitor while npm bundled the old version, and became R once an npm release bundled the fix. In scan #203 the npm-internal findings (ip-address, brace-expansion, undici, tar) were **monitor**, because npm 11.19.0 *and* 12.0.2 both still bundled the vulnerable versions.

**Compare against the BUILD START, not the push.** The publishing pipeline runs the Prisma scan and the full integration suite between `docker build` and `docker image push` — most of the master build (live figures: `vulnerability_history.md`, "Measured job durations"). A patch published shortly before the push is still absent from the image, so using the push time misclassifies it as "not R" and sends you down the pin path.

```bash
# (a) build window (start, end) of the build that produced the scanned image
curl -sL -u "$JENKINS_USERNAME:$JENKINS_TOKEN" \
  "https://blazect-jenkins.blazemeter.com/job/taurus-community-master/api/json?tree=builds%5Bnumber%2Ctimestamp%2Cduration%2Cresult%5D" \
  | python3 -c "import json,sys,datetime; f=lambda ms: datetime.datetime.fromtimestamp(ms/1000, datetime.timezone.utc); d=json.load(sys.stdin); [print(b['number'], f(b['timestamp']), f(b['timestamp']+b['duration']), b['result']) for b in d['builds'][:5]]"
# (b) when the fixed version hit the Ubuntu pocket — OS packages only.
#     <pkg> must be the BINARY package name (Prisma reports the SOURCE name:
#     source `libheif` ships binary `libheif1`; `binary_name=libheif` returns NOTHING).
curl -s "https://api.launchpad.net/1.0/ubuntu/+archive/primary?ws.op=getPublishedBinaries&binary_name=<binary-pkg>&exact_match=true&version=<fixed-version>&status=Published" \
  | python3 -c "import json,sys; [print(e['pocket'], e['date_published']) for e in json.load(sys.stdin)['entries']]"
```
Expect **several rows** (one per architecture, and per `Security`/`Updates` pocket) — that's normal; read the earliest `date_published`. Get the binary name from the Launchpad binary list in step 0(a) of the OS packages section (or the Dockerfile's `--only-upgrade` list, for a package already in it).

**Evidence required per source — an R claim without evidence is not allowed:**
| Source | Evidence that the fix exists and post-dates the build |
|---|---|
| OS package (apt) — any unpinned `apt-get install`, incl. automatic deps and tool-issued installs | Launchpad `date_published` (above) |
| npm-internal (`npm i -g npm@11`) | the npm/cli lockfile check in the "npm-internal bundled deps" section — confirm the **latest npm 11.x** bundles the fixed version |
| `bzt -install-tools` npm packages | the registry's published version + its release date |
| `bzt -install-tools` Python packages (`/root/.bzt/python-packages/`) | the fixed version's PyPI upload time: `https://pypi.org/pypi/<pkg>/<fixed>/json` → `urls[0].upload_time_iso_8601` |
| base image — **only after `dpkg-query` confirms the base image actually ships the package AND today's `ubuntu:24.04` ships the fixed version** (step 0(a) of the OS packages section); if it still ships the flagged version, it is NOT R; if it doesn't ship the package, step 0(a) decides (in the build log → the "OS package (apt)" row; in neither → inconclusive) | the `ubuntu:24.04` tag's own push time on Docker Hub |

**Decide — and bias every ambiguity toward changing nothing:**
- fix published **after** build start → **R**. Report it; do **not** add a version pin (brittle — the build breaks when Ubuntu supersedes that exact version and drops it from the pocket).
- fix published **before** build start and still flagged → **NOT R**. If the package is not covered by an unpinned line, the fix isn't landing: treat it as auto-fixable and add it to the existing unpinned list. If it is an OS package an unpinned line covers, it is **inconclusive** — investigate and report, add nothing (OS packages step 0(b)). (A covered `bzt -install-tools` Python copy follows Python case 6 instead; any other covered package is inconclusive too.)
- **evidence missing, empty (`entries: []`), or the date falls inside the build→push window → INCONCLUSIVE. Classify as monitor, change nothing, and say it was inconclusive.** Never resolve ambiguity by adding a pin.

*Worked example (2026-08-20, scan #203):* libheif `1.17.6-1ubuntu4.6` flagged, fixed in `1ubuntu4.7`. `libheif1` was already in the unpinned upgrade list, and all three timestamps line up in this order on 2026-08-19: the image's build **started 12:06:22Z** (`taurus-community-master` #14894), it was **pushed 12:30:07Z**, and only then did noble-security **publish the fix at 12:36:56Z** — i.e. **the patch did not yet exist while the image was being built**, so no version of that image could contain it. Correct action: zero code changes, republish. Confirmed by scan #204 on the republished image: 295 → 294, libheif gone, nothing new.

## Steps

### 1. Verify credentials

```bash
: "${JENKINS_USERNAME:?JENKINS_USERNAME is not set}" && \
: "${JENKINS_TOKEN:?JENKINS_TOKEN is not set}" && \
: "${GITHUB_TOKEN:?GITHUB_TOKEN is not set}" && \
echo "credentials OK"
```

### 2. Check if last scan is still valid

> **curl gotcha (`-g`):** Jenkins `tree=` queries contain `[` and `]`, which curl treats as a glob range — an un-escaped one fails with `bad range in URL`. The commands below URL-encode the brackets (`%5B`/`%5D`) and so are safe as written. If you ever write the brackets literally (as the reference table does for readability), add `-g` (globoff): `curl -sS -g -u "$JENKINS_USERNAME:$JENKINS_TOKEN" ".../api/json?tree=foo[bar]"`.

**Get the timestamp when `unstable` was last pushed to Docker Hub:**
```bash
curl -s "https://hub.docker.com/v2/repositories/blazemeter/taurus/tags/unstable" \
  | python3 -c "import json,sys; d=json.load(sys.stdin); print(d['last_updated'])"
```

**Find the most recent successful Jenkins scan for taurus:unstable:**
```bash
curl -sL -u "$JENKINS_USERNAME:$JENKINS_TOKEN" \
  "https://blazect-jenkins.blazemeter.com/job/prisma-cloud-ondemand-scan/api/json?tree=builds%5Bnumber%2Ctimestamp%2Cresult%2Cactions%5Bparameters%5Bname%2Cvalue%5D%5D%5D%7B0%2C50%7D"
```

Look for the most recent build where:
- `result` is `SUCCESS`
- The `IMAGE_URL` parameter value is `blazemeter/taurus:unstable`

**The scan is valid only if BOTH are true:**
- Scan timestamp is **after** the `unstable` image push timestamp (correctness — the scan must reflect the current master image)
- Scan ran **within the last 24 hours** — freshness, since CVE feeds update daily and a re-scan of an unchanged image surfaces newly-disclosed CVEs (a rolling window, not the calendar day: the scheduled job starts around 23:00 UTC, so its runs cross midnight)

If valid → skip to step 4 using that build number.

Otherwise (no scan in the last 24 hours, even if the image is unchanged) → continue to step 3 and trigger a fresh scan.

**First check if a scan is already running:**
```bash
curl -sL -u "$JENKINS_USERNAME:$JENKINS_TOKEN" \
  "https://blazect-jenkins.blazemeter.com/job/prisma-cloud-ondemand-scan/api/json?tree=builds%5Bnumber%2Ctimestamp%2Cresult%2Cbuilding%2Cactions%5Bparameters%5Bname%2Cvalue%5D%5D%5D%7B0%2C50%7D"
```
The job is shared with other teams, so filter first: take the most recent build whose `IMAGE_URL` is `blazemeter/taurus:unstable` or starts with `blazemeter/taurus@sha256:` (a step-4 re-baseline) - not simply the job's most recent build. If that build has `building: true` → tell the user a scan is already running, wait for it (poll every 20 seconds), then use that build's result (a digest build's artifact is `taurus%40sha256.csv`, not `taurus.csv`). If it is still building after ~15 minutes, treat it as hung: stop and give the user that build's console URL. The job does not run builds concurrently, so a new trigger would only queue behind it. Never abort the hung build (the job is shared). Publish no counts this run; on Jenkins set `no_pr_note` for step 17 to "scan #<M> hung, no current baseline - <console URL>", so the scheduled run is not silent. If it finishes with `FAILURE` → stop and give the user the console URL (on Jenkins set `no_pr_note` to "scan #<M> failed, no current baseline - <console URL>").

### 3. Trigger a new scan (one time only — no retries)

```bash
curl -s -o /dev/null -D - -X POST \
  -u "$JENKINS_USERNAME:$JENKINS_TOKEN" \
  "https://blazect-jenkins.blazemeter.com/job/prisma-cloud-ondemand-scan/buildWithParameters?IMAGE_URL=blazemeter/taurus:unstable"
```

Capture the `Location:` header — it contains the queue item URL (e.g. `.../queue/item/XXXXX/`).

**Wait for build number** by polling the queue item every 10 seconds until `executable.number` appears (per the polling-safety section above: one check per separate Bash call, never a sleep loop or a backgrounded wait):
```bash
curl -sL -u "$JENKINS_USERNAME:$JENKINS_TOKEN" \
  "https://blazect-jenkins.blazemeter.com/queue/item/<ID>/api/json"
```

**Wait for the build to finish** by polling every 20 seconds. Tell the user the build number and that you are waiting (live figures: `vulnerability_history.md`, "Measured job durations"):
```bash
curl -sL -u "$JENKINS_USERNAME:$JENKINS_TOKEN" \
  "https://blazect-jenkins.blazemeter.com/job/prisma-cloud-ondemand-scan/<BUILD>/api/json?tree=building,result"
```

If `result` is `FAILURE` → stop and give the console URL:
`https://blazect-jenkins.blazemeter.com/job/prisma-cloud-ondemand-scan/<BUILD>/console`

### 4. Fetch the scan artifact

```bash
curl -sL -u "$JENKINS_USERNAME:$JENKINS_TOKEN" \
  "https://blazect-jenkins.blazemeter.com/job/prisma-cloud-ondemand-scan/<BUILD>/artifact/taurus.csv"
```

**Freshness gate — before classifying anything:** compare the CSV's `Image ID` against the **REGISTRY** config digest. No pull of `blazemeter/taurus` is needed for freshness or provenance:
```bash
# REGISTRY manifest + config digest of what `unstable` is right now. The manifest query goes to the
# registry, not through the agents' pull mirror (mirror.gcr.io), so it cannot return a stale image.
docker manifest inspect -v blazemeter/taurus:unstable | python3 -c "
import json,sys
d=json.load(sys.stdin); d=d if isinstance(d,list) else [d]   # list => multi-arch index
p=lambda x: x['Descriptor'].get('platform',{})
m=next(x for x in d if p(x).get('architecture','amd64')=='amd64' and p(x).get('os','linux')=='linux')   # skips BuildKit attestation entries (unknown/unknown)
b=m.get('SchemaV2Manifest') or m['OCIManifest']   # Docker v2 vs OCI manifest
print('REGISTRY manifest', m['Descriptor']['digest'], 'config', b['config']['digest'])"
# when that image was built - matches it to the taurus-community-master build that produced it
TOK=$(curl -s "https://auth.docker.io/token?service=registry.docker.io&scope=repository:blazemeter/taurus:pull" | python3 -c "import json,sys; print(json.load(sys.stdin)['token'])")
curl -sL -H "Authorization: Bearer $TOK" "https://registry-1.docker.io/v2/blazemeter/taurus/blobs/<REGISTRY config digest>" \
  | python3 -c "import json,sys; print('created', json.load(sys.stdin)['created'])"
```
Step 2's timestamp rule cannot prove what the agent pulled: scan #319 ran after the push, matched the agent's *and* a fresh local pull's digest, and was still 5 days stale (registry mirror). If the CSV `Image ID` and the REGISTRY config digest differ, re-scan with `IMAGE_URL=blazemeter/taurus@sha256:<REGISTRY manifest digest>` through step 3's trigger/poll flow — this is a re-baseline, not a retry (step 2's "already running" filter on `unstable` won't see it) — fetch `artifact/taurus%40sha256.csv`, and use that as the baseline. If the registry digest cannot be resolved (rate limit or HTTP 429, auth, a missing `docker` CLI), freshness is **INCONCLUSIVE** — say so; never treat it as fresh. If the `created` time cannot be fetched, the master build that produced the image (and its start) is unknown: R evidence and step 7's provenance check are **inconclusive** too. Take the R date reference (build start) from the master build that produced **that** image: the `taurus-community-master` build whose window (start to end) contains the config's `created` time (if several do, the one whose log digest matches decides) (category 4's snippet (a); widen its `[:5]` if needed), not simply the newest build, and not the newest one that merely started before it. Confirm the match with that build's log: its `unstable: digest:` line must show the REGISTRY manifest digest (another job can push `unstable` inside a master build's window). Note its number: step 7's provenance check reads that build's log. If no build's window contains it, `unstable` was not built by `taurus-community-master` (2026-11-11: a test job pushed a branch build to `unstable`); R evidence and provenance are then **INCONCLUSIVE** - say so in the report, and that the scanned image is not a master build.

### 5. Parse, classify, and display

Order by severity: **critical → high → medium → low/unassigned**, then by CVSS descending within each severity.

Display a table with columns:
- CVE ID
- Severity
- CVSS
- Package + Version
- Fix Status
- Fix Type (`auto-fix` / `rebuild-clearable` / `jmeter-gatling (out of scope)` / `manual` / `no fix available`)

#### Reporting rule — lead with "fixable detected → fixed", never the raw total

The raw scan total (e.g. 290) is **misleading** as a headline: the large majority of findings are things this repo can never fix (JMeter/Gatling bundled jars incl. every critical, k6 binary internals, Ubuntu ESM, no-released-patch), so "fixed 20 of 290" makes a complete run look like it did almost nothing. **Every report and PR must lead with what taurus could actually act on — not the raw total.** (The **Jira ticket is the exception**: it is a task, not a report — see step 15's field table. It states the problem and what to do, never a `<X> detected → <Y> fixed` summary. The **notes-only PR** (step 15) is another exception: it leads with the lesson. So is a **failed-fix PR** on either route (step 15): it leads with the rejected fix, then the headline.)

**Headline (use in the run report and the PR body — not the Jira ticket):**
> **Fixable in taurus, this run: `<X>` detected → `<Y>` fixed.**
> **Rebuild-clearable: `<R>`** — no code change needed; a republish of current master clears these (omit the line when `R = 0`).

Counting basis — X and Y are **distinct CVEs**:
- **X** = distinct in-scope **fixable-in-taurus** CVEs at baseline: `Fix Status` starts with `fixed in` (or the row was found fixable at the pre-PR re-check, step 15), AND NOT JMeter/Gatling, AND NOT Ubuntu Pro ESM (only fixed version(s) ending `+esmN`/`~esmN`), AND NOT a binary-internal lib (k6 Go libs under `/usr/bin/k6`), AND NOT distro pip apt can't reach, AND NOT a JDK finding whose only fix is a later Java major (`/usr/lib/jvm/…`, `fixed in 22.0.1, 18, 12` — no 11.x fix exists), AND NOT a `/usr/share/dotnet/sdk/` row no servicing SDK fixes (manual, classification category 2, belongs in Z — an SDK row a servicing release fixes IS in X). **A `/var/lib/dpkg/status` path does NOT exclude a finding from X** — that is the normal OS/apt path, so such findings are in scope and usually resolve as R (see category 2). (Includes the items we then defer/skip for cause — setuptools-vendored, breaking npm major jumps, low-value — so the denominator is honest about what was *considered*.)
- **Y** = the subset fixed by **a change made this run** to this repo's own `Dockerfile` / `requirements.txt` / `bzt/**/*.py`, whose old version is **confirmed gone in the branch re-scan**. A finding that cleared without any change this run (an existing unpinned line or an `npm@11` bump picking the fix up) is **R, not Y** — even though the branch scan shows it gone, which it will either way. If `Y < X`, list which didn't land, each with its reason label (step 5's vocabulary).

Every finding lands in **exactly one** bucket so nothing is silently omitted:
- **Fixed (Y)** — verified gone in the branch image. (A Ruby default gem patched by `gem install` is **not** Y — Prisma keeps reading its stale default gemspec. Put it in X − Y labeled `runtime-patched`; see "Ruby gems".)
- **Fixable but did NOT land (X − Y)** — each with one reason label from the vocabulary below. **R (rebuild-clearable) is a *labeled subset of this bucket*, not a fourth bucket** — an R finding is in X (it is fixed-in and in scope) and not in Y (no code change landed it this run), but it is NOT "deferred for cause": label it `rebuild-clearable` ("clears on rebuild, no code change"). So `X`, `Y` and `Z` still partition every finding; `R` only tags some of `X − Y`, and must never be added to X, Y or Z as an extra count.
- **Not actionable in this repo (Z)** — collapse into **ONE categorized count, never a per-CVE scoreboard**: monitor-only JMeter/Gatling bundled jars (incl. criticals), k6 binary internals, JDK-later-major-only, distro pip, no-released-patch (open/needed/deferred), Ubuntu ESM, .NET SDK rows with no servicing fix (manual). (In-scope OS/apt findings at `/var/lib/dpkg/status` belong in **X**, not here.)

**Reason vocabulary — use exactly these labels** for every finding that is not in Y, in the step-15 re-check, the PR body, step 18 and the step-19 summary, so the same finding carries the same label everywhere:
- **In X − Y** (fixable, not landed this run):
  - `rebuild-clearable` — R: clears on the next master build, no code change (category 4).
  - `not-landed` — a fix was applied but the branch scan still shows the old version.
  - `runtime-patched` — Ruby default gem: patched at runtime (assertion OK), Prisma reads the stale default gemspec.
  - `major-jump` — the only fix is a breaking major version (e.g. an npm transitive override).
  - `setuptools-pin` — blocked by the `setuptools==` pin: a vendored dep in `_vendor/` (Python case 4) or the direct setuptools CVE that needs the `pkg_resources`-free release (see the notes, setuptools).
  - `upstream-not-bundled` — the fixed version exists, but the parent that ships the vulnerable copy hasn't picked it up yet: npm-internal deps the latest npm 11.x still bundles. Monitor; re-check each run.
  - `low-value` — deliberately skipped (e.g. a CVSS-0 low whose only fix is a brittle override); say why.
  - `inconclusive` — the R evidence is missing or ambiguous (category 4): monitor, no change.
  - `pre-pr-recheck` — found fixable at the step-15 re-check, not in this PR.
- **In Z** (not actionable in this repo, count only): `jmeter-gatling`, `k6-internal`, `jdk-later-major`, `distro-pip`, `no-released-patch`, `ubuntu-esm`, `dotnet-no-servicing`.

If a finding fits none of these, use the closest one and add a short note — don't invent a new label in one place only.

**taurus IS the base image** — there is no "base image tag bump" and no "base-owned (cleared by a base tag)" bucket; those exist only in taurus-cloud (which builds `FROM blazemeter/taurus`). Omit them here.

Show the raw all-severity total **only as a parenthetical** for reconciliation, with **at least crit/high** (e.g. "raw scan: baseline 290 → branch 269 [crit 4→4, high 44→44]"). **X/Y are distinct CVEs; the raw total counts per-occurrence and is much larger — do NOT assert an arithmetic identity between them.** Treat the raw total as context, not a checksum.

> **Presentation only.** This framing changes reporting, **not** the decision gate: step 15's gate is its per-package test, not X/Y.

You may still display the full per-CVE table (ordered critical → high → medium → low, CVSS desc) for completeness, but the **summary sentence above the table must use the fixable-detected/fixed framing.**

### 6. Collect auto-fixable CVEs

Gather all CVEs where:
- `Path` is NOT under `/root/.bzt/jmeter-taurus/` or `/root/.bzt/gatling-taurus/` (those are out of scope — category 1)
- `Fix Status` starts with `fixed in`
- Not a `/usr/share/dotnet/sdk/` row that no servicing SDK fixes (category 2 — check the release `cve-list` first; **not** `/var/lib/dpkg/status`, which is the normal OS/apt path; see category 2)
- The only fixed version(s) do NOT end in `+esmN`/`~esmN` (Ubuntu Pro ESM — `apt-get` cannot install it), and the finding is not k6-binary-internal, JDK-later-major-only or distro pip (see category 0)

If there are no auto-fixable CVEs → report that and list any manual items. **A run that stops here still publishes `X`/`Y`/`R`/`Z`, so it still owes step 15's pre-PR re-check — run it before publishing anything (in a phased run, phase 2 owns it)** (it is also what can turn this stop into an R-only PR; see step 15, sub-step 3). ("No auto-fixable CVEs" means *after* the category-4 gate has run: R findings start out looking auto-fixable and are removed from that set by the gate, so a run can legitimately reach this branch with `R > 0`.)

**Before stopping, report any R (rebuild-clearable) findings** — see classification category 4. "Nothing to fix in the repo" and "a republish removes N CVEs" are **both** true at the same time, and stopping without mentioning R leaves a real, zero-code win on the table (and leaves taurus-cloud consuming a stale image). If `R > 0`, report it and follow "Republishing to clear R findings" below instead of just stopping.

> ⚠️ **A durable lesson also means the run is NOT over, even at `Y = 0` and `R = 0`.** Start from the null result: re-checking standing deferrals and finding them all still correctly deferred is **not** a lesson — that is status, the next run re-derives it live, and stopping with nothing pushed is the correct outcome. But if this run learned something that passes the **write test** (step 15), that lesson **is** the deliverable, and it dies with the session unless it is pushed. Only these are reachable *here*, before anything has been edited or built: a recorded re-check condition proven unreachable or already consumed, a notes entry the live lookup proved false, or a classification trap found while parsing (the kind step 5 warns about). The "a fix was tried and did not work" lessons belong to the step-15 failed-fix route, not this one (step 10's unit-test failure follows that route too). When one qualifies: push a notes-only branch (`CVE-notes_YYYY-MM-DD`) carrying just the `vulnerability_history.md` edit and open the **notes-only PR** (step 15 variant).
>
> **If `R > 0`, do not use this path.** Fold the lesson into the R-only branch below instead. **One PR per run** — that holds on every path; never open a notes-only PR beside an R-only one. (The *branch* count can be two, but only on step 15's failed-fix route, where an unmerged fix branch is deliberately left behind.)

> ⚠️ **`R > 0` means the run is NOT over — do not stop here.** The deliverable of this skill is a lower CVE count, not a diff. **Merging** a non-release PR to master rebuilds and republishes `unstable`, which is what clears R; **opening** the PR merely proposes that merge. So still do the step-15 `vulnerability_history.md` reconciliation, push the branch, and open the PR even when the code diff is empty or docs-only — then report R as *"merging this PR is expected to clear these"*, never as cleared. Do not ask the user whether to bother. Use the **docs-only / R-only PR body** variant in step 15 (no Jira, no branch-builder verification claim — there is no code fix to verify). A release tag on today's `origin/master` does not block it: the merge creates a new, untagged commit, and that build rebuilds `unstable` (`Jenkinsfile:22,30`). Full rationale and caveats: "Republishing to clear R findings" below.

### 7. Apply all auto-fixes

Work in priority order: critical → high → medium → low. For each CVE apply the fix according to the classification table above.

---

#### Before adding new fixes — prune stale ones

Past runs left temporary fixes in the Dockerfile and `requirements.txt`: npm `overrides` blocks, forced `gem install` + default-gem purges, pinned `apt-get install <pkg>=<ver>` entries (never the unpinned `--only-upgrade` list, see below), `.deps.json`/dpkg `sed` patches, and any `pip install` step outside the normal requirements install. Before adding anything new, re-evaluate each one:

- **Does the CVE it was added for still appear in the current baseline scan (step 5)?** If the parent package or base image now ships the fixed version (the CVE is gone from the baseline), **remove that line on the fix branch.** The branch re-scan (step 14) is the safety net — if a removal regresses, the scan catches it before the PR.
- **Unpinned `--only-upgrade` entries are not pruned** — not when the base image caught up, and not when the entry is inert in the `--no-cache` master build (it still applies the update in a layer-cached branch build). Remove one only when the package is gone from the image entirely (`vulnerability_history.md`, pruning note; the Dockerfile comment above that block also says to keep them).
- **Exception — the `.deps.json` Xml `sed`:** a CVE missing from the baseline does **not** mean it is removable. Its regex pattern can't grep-test as dead, and those CVEs are absent *because* the sed hides them (it holds the Roslyn file's native `7.0.1` down). Keep it; re-check it only per the .NET SDK bump section, step 3.
- If the CVE is still present → leave the fix in place.

Check `vulnerability_history.md` for any recorded removal condition before deciding.

**Convention — mark every temporary fix with its removal condition.** Each temporary fix this skill adds must carry a `# remove when <upstream condition>` comment (e.g. `# remove when nodejs ships npm with glob >= 11.1.0`) so a future run can find and re-evaluate it. Where the comment goes depends on the fix:
- **Dockerfile `RUN` steps** (gem installs, apt upgrades, sed patches, extra `pip install`) → put the `# remove when …` line directly above the `RUN`.
- **JSON-based fixes** (npm `overrides` seeded via a `printf`'d `package.json`) → JSON has no comment syntax, so put the marker on the surrounding Dockerfile `RUN`/`echo` line that writes the file, and record the per-package removal conditions in `vulnerability_history.md`.

A self-pruning runtime guard — like the Newman `NEWMAN_VERSION = 6.2.3` check that skips the override once Newman moves — satisfies this too. When the condition is non-obvious, also record it under the relevant recipe in `vulnerability_history.md`.

---

#### Python packages — classify by `Path` (not every Python fix is `requirements.txt`)

Decide the mechanism from the finding's `Path`:

1. **Pinned in `requirements.txt`** — `Path` under `/usr/local/lib/python3.x/...` and the package name *is* in `requirements.txt` → bump the existing pin. Extract the fixed version from `Fix Status` (`fixed in 2.7.0` → `2.7.0`):
   ```
   urllib3==2.6.3   →   urllib3==2.7.0
   ```
2. **Transitive dep not in `requirements.txt`** — `Path` under `/usr/local/lib/python3.x/...` but the package name is absent from `requirements.txt` → add an explicit pin to `requirements.txt`. It feeds the wheel's `install_requires` (see `setup.py`), so the Dockerfile's `pip install /tmp/bzt*.whl` step resolves the fixed version into the image. If the requirements resolver can't accommodate the pin, use a dedicated Dockerfile `pip install` step instead (case 3). `PipInstaller.pip_constraints` (`bzt/modules/services.py`) does **not** reach this copy — it governs only the separate `/root/.bzt/python-packages/` tree (case 6).
3. **Resolver constraint blocks the pin** — another dependency caps the version, so re-resolving `requirements.txt` fails → add a dedicated `pip install <pkg>==<fixed>` step in the Dockerfile right after the BZT-install pip step, with a `# remove when <condition>` marker (see the pruning convention above).
4. **Vendored inside setuptools** — `Path` contains `/setuptools/_vendor/...` → cannot be pinned directly; only bumping the pinned `setuptools==` in `requirements.txt` clears it. Bump setuptools if a patched, compatible version exists; otherwise skip a low-value vendored finding and list it.
5. **System / distro Python** — `Path` under `/usr/lib/python3/dist-packages/...` → **not** a `requirements.txt` fix; the package came from `apt`, not pip. Upgrade or remove it in the Dockerfile (`apt-get install --only-upgrade <pkg>` or `apt-get purge <pkg>`), exactly like an OS package.
6. **`bzt -install-tools` copy** — `Path` under `/root/.bzt/python-packages/<pyver>/...` → **not** a `requirements.txt` fix. The image holds a **second copy** of most Python deps: `RUN bzt -install-tools` (Dockerfile, final stage) → `PipInstaller` → `pip install -t ~/.bzt/python-packages/<pyver>`, which re-resolves its own tree at **build time**, so it is baked into the image and scanner-visible. It is unpinned (`pip_constraints` lists only `setuptools`), so it tracks latest and normally **clears on rebuild → R** (category 4, Python evidence row). Only if the fix was published before the build and is still flagged is it NOT R; then `pip_constraints` — not `requirements.txt` — is the lever.
   - The same package can be flagged at **both** paths at different versions (measured: urllib3 2.7.0 in `dist-packages`, 2.8.0 in `.bzt`). Classify each occurrence by its own `Path`.
   - At runtime `engine.py` adds this tree to `PYTHONPATH`, ahead of site-packages, so executor subprocesses (apiritif, pytest, locust, robot) import the `.bzt` copy, not the pinned one.

---

#### JMeter / Gatling jars — DO NOT FIX

Any CVE whose `Path` is under `/root/.bzt/jmeter-taurus/` or `/root/.bzt/gatling-taurus/` is **out of scope** (classification category 1). Do **not**:
- replace or repin individual bundled jars, and
- bump `JMeter.VERSION` / `Gatling.VERSION` in `bzt/modules/jmeter.py` / `bzt/modules/gatling.py` to refresh them.

A version bump is itself a JMeter/Gatling change: it only partially clears the jar CVEs (e.g. netty would still be below the fixed `4.1.135`), carries runtime/behavioral risk that unit tests don't catch, and can trip the coverage gate. Simply **list these findings** in the report under "JMeter/Gatling — not fixed (out of scope)" and move on. (The `JarTool` jars in `bzt/modules/java/tools.py` — TestNG, JUnit, org.json, etc. — are not JMeter/Gatling-bundled; they are the category-3 JarTool row.)

---

#### npm direct packages (`bzt/modules/javascript.py`)

Each npm tool has a `PACKAGE_NAME` constant:

```python
class Mocha(NPMPackage):
    PACKAGE_NAME = "mocha@11.7.5"   # versioned — bump after @

class Newman(NPMPackage):
    PACKAGE_NAME = "newman"          # UNVERSIONED — tracks npm latest; not bumped here
```

For a **versioned** constant (e.g. Mocha), bump the version after `@` to the fixed version from `Fix Status`. **Newman's `PACKAGE_NAME` has no version** (`"newman"`), so it tracks npm's latest and can't be pinned here — its transitive-dep CVEs are handled by the Dockerfile `overrides` block (guarded on Newman `6.2.3`), see the npm overrides section below. (Confirm the actual constant values in `bzt/modules/javascript.py` before editing — they change as packages are bumped.)

---

#### npm transitive dependency overrides (Dockerfile)

When a CVE is in a transitive dependency of Newman or Mocha that cannot be fixed by bumping the parent package, use npm `overrides`.

**Newman** (`/root/.bzt/newman/node_modules/`):

Find the existing `printf` block in the Dockerfile that seeds `/root/.bzt/newman/package.json`. It looks like:

```dockerfile
RUN npm install newman --prefix /tmp/newman-check --silent \
 && NEWMAN_VERSION=$(node -p "require('/tmp/newman-check/node_modules/newman/package.json').version") \
 && rm -rf /tmp/newman-check \
 && if [ "$NEWMAN_VERSION" = "6.2.3" ] && [ ! -f /root/.bzt/newman/package.json ]; then \
        echo "Applying Newman dependency overrides for CVE fix (...)" \
     && mkdir -p /root/.bzt/newman \
     && printf '{\n  "overrides": {\n    "existing-pkg": "^X.Y.Z",\n    ...\n  }\n}\n' > /root/.bzt/newman/package.json; \
    ...
    fi
```

Add the new package to the `overrides` object inside the `printf` string. Update the echo message to mention the new package.

**Mocha** (`/root/.bzt/selenium-taurus/mocha/node_modules/`):

Find the `printf` block that seeds `/root/.bzt/selenium-taurus/mocha/package.json` and add the override there.

---

#### npm-internal bundled deps (Dockerfile) — `/usr/lib/node_modules/npm/node_modules/`

Deps bundled **inside the global `npm` CLI itself** (`undici`, `glob`, `cross-spawn`, …), installed by `npm i -g npm@N`. **The only safe fix is to bump npm; otherwise monitor.**

1. **Check npm 11.x.** Here and elsewhere in this skill, "npm 11.x" means the major the Dockerfile installs (`grep -o 'npm i -g npm@[0-9.]*' Dockerfile`; today 11). If that line ever pins a full version, check that exact version instead, and an npm-internal finding is then never R (no rebuild moves a fixed pin). Check what the latest npm 11.x bundles (it's pinned in npm's own lockfile):
   ```bash
   curl -s https://raw.githubusercontent.com/npm/cli/v<NPM_VERSION>/package-lock.json \
     | python3 -c "import json,sys;d=json.load(sys.stdin);print(d['packages'].get('node_modules/<dep>',{}).get('version'))"
   ```
   If the latest npm 11.x bundles the fixed version → the existing `npm i -g npm@11` clears it on rebuild.
2. **If the latest npm 11.x still bundles the vulnerable version → MONITOR.** Do **not** try to patch it in place:
   - `cd /usr/lib/node_modules/npm && npm install <dep>@<fixed>` **does not work** — it makes npm re-resolve its *own* `package.json`, which references unpublished workspace deps (`@npmcli/docs`), and the build fails with a registry `404`. **Verified failing** in taurus build #571 and taurus-cloud `MOB-51270` build #1.
   - The only mechanism that would replace the dep is copying a temp-installed folder over npm's bundled one — that's the **brittle "manual unpack"** the cross-spawn lesson (`vulnerability_history.md`, "When cross-spawn / npm internals are flagged") warns against. Don't.
   - So the correct action is monitor: re-check each run; the fix lands automatically once an npm release bundles the patched dep and `npm i -g npm@11` picks it up.

---

#### .NET SDK bump (Dockerfile)

When a CVE is in the .NET runtime (`/usr/share/dotnet/dotnet`, `shared/…`) or in an SDK component a servicing release fixes (category 2). Facts and history behind it: `vulnerability_history.md`, "When .NET SDK has a CVE".

1. Fetch the release metadata and **confirm a release newer than the current `DOTNET_SDK_VERSION` names your CVE in its `cve-list`** — the cheapest proof the bump is the right fix. Bump to the latest release (`releases[0]`):
   ```bash
   CURRENT=$(sed -n 's/^ARG DOTNET_SDK_VERSION=//p' Dockerfile)
   curl -sL "https://builds.dotnet.microsoft.com/dotnet/release-metadata/8.0/releases.json" \
     | python3 -c "
   import json,sys
   for r in json.load(sys.stdin)['releases']:
       if r['sdk']['version'] == sys.argv[1]: break
       print(r['release-version'], 'sdk', r['sdk']['version'], 'aspnetcore', r['aspnetcore-runtime']['version'],
             'cves', [c['cve-id'] for c in r.get('cve-list', [])])
   " "$CURRENT"
   ```
   Empty output means the SDK is already the latest release, so a remaining SDK row is category 2 (manual). If it prints every release, `CURRENT` is empty or not a primary SDK version — check the `ARG` line. Take the SHA512 for the latest SDK's `linux-x64` `.tar.gz` from the same file (`releases[0].sdk.files[]`, `hash`).
   SDK feature-band numbers don't track runtime patch numbers; map SDK → runtime via the release's `aspnetcore-runtime.version`.
2. Edit the Dockerfile: `ARG DOTNET_SDK_VERSION` and `ARG DOTNET_ASPNET_MIN` (both before the first `FROM`), and `DOTNET_SHA512` in the `runtimes` stage. The install step fails the build if the SDK dir is missing or the ASP.NET Core runtime is below `DOTNET_ASPNET_MIN` (`sort -V`, never string compare).
   > ⚠️ Keep `DOTNET_SDK_VERSION` declared before the first `FROM` and re-declared bare in `runtimes` and `final`. A parent stage's default does not propagate; an empty value yields `/usr/share/dotnet/sdk//…` and every `.deps.json` patch step skips silently with a green build.
3. **Re-check every `.deps.json` `sed` against a fresh extraction of the NEW tarball** (Dockerfile "update dotnet metadata" block):
   - Delete a sed whose literal search string no longer occurs. They fail open (`|| true`, `xargs -r`), so a dead sed looks the same as a working one in the build log and the scan.
   - **A sed's target version must never be below the highest version the new SDK ships natively** — otherwise the bump *downgrades* metadata and brings rows back (8.0.426 nearly did this with `System.Security.Cryptography.Xml` 8.0.4 → 8.0.5). Grep the lowercase `"path"` fields first; no sed touches them.
   - Never run the Dockerfile's sed against your reference extraction to "test it" — it mutates the tree. Re-extract to a fresh dir (`stat -c %y` tells pristine from rewritten files).
4. A row the latest SDK still ships unpatched (e.g. `dotnet-format` Pkcs 8.0.1) stays as monitor — don't add a sed for it. Record its re-check condition in `vulnerability_history.md`.

---

#### OS packages (Dockerfile)

When a CVE is in a system package (path is `/var/lib/dpkg/status`, empty, or in `/usr/`, `/lib/`, `/bin/`):

0. **Run the category-4 (R) gate first — in this order, because (a) selects which evidence row (b) uses.** Only continue past this step if the finding is NOT R.

   **(a) Prove provenance — where is this package actually installed from?** Do NOT reason from the Dockerfile text alone. R requires the package to be "already covered by an unpinned line", and *absence from the `--only-upgrade` list does not mean absence of coverage*: a package is covered if it is installed unpinned by **any** of three sources: a Dockerfile `apt-get install`; **an automatic dependency of one, never named in the Dockerfile**; or **an `apt-get install` issued by a tool the Dockerfile runs** (e.g. `RUN bzt -install-tools` → `npx playwright install --with-deps`, whose package list exists nowhere in this repo — `libsoup-3.0-0` is installed this way). Only the build's apt output tells them apart - read it from the log of the `taurus-community-master` build that produced the scanned image (step 4 identifies it). That build runs `docker build --no-cache` with the classic builder, so every Dockerfile step prints its full apt output, and every stage ends up in `final` (the stages are one chain, with no `COPY --from`). Do not pull the taurus image for this:
   ```bash
   # Prisma's `Source Package` is a SOURCE name (see category 4's snippet (b)); one source builds several
   # binaries, which can come from different places (source systemd: binary systemd from a Dockerfile step,
   # libsystemd0/libudev1 only from the base image). List the binaries of the noble source:
   curl -s "https://api.launchpad.net/1.0/ubuntu/+archive/primary?ws.op=getPublishedSources&source_name=<source>&exact_match=true&distro_series=https://api.launchpad.net/1.0/ubuntu/noble&status=Published" \
     | python3 -c "import json,sys; print(next((e['self_link'] for e in json.load(sys.stdin)['entries'] if e['pocket']!='Proposed'), 'NONE: not in the Ubuntu archive'))"
   # the image never installs from -proposed; NONE (e.g. google-chrome-stable) -> the "no binary" bullet below.
   # Results come 300 per page (one entry per architecture), so follow every page or binaries are silently lost:
   python3 -c "
   import json,sys,urllib.request
   u=sys.argv[1]; n=set()
   while u:
       d=json.load(urllib.request.urlopen(u)); n|={e['binary_package_name'] for e in d['entries']}; u=d.get('next_collection_link')
   print(' '.join(sorted(x for x in n if not x.endswith('-dbgsym'))))" "<self_link above>?ws.op=getPublishedBinaries&ws.size=300"
   # <N> = the taurus-community-master build that produced the scanned image (step 4)
   # <pkg> = one BINARY name from that list (run both checks below for each), and it is a
   # regex: escape + as \+ (e.g. libstdc\+\+6), or a name like g++ silently matches nothing
   curl -sL -u "$JENKINS_USERNAME:$JENKINS_TOKEN" \
     "https://blazect-jenkins.blazemeter.com/job/taurus-community-master/<N>/consoleText" \
     | grep -E 'Step [0-9]+/[0-9]+ : |(Setting up|Removing) <pkg>[: ]| <pkg> is already the newest' | cut -c1-220
   # is it in the base image, and at WHICH version?  (also a mutable tag — reason about today's base only)
   docker run --rm --platform linux/amd64 ubuntu:24.04 \
     sh -c "dpkg-query -W -f='\${Package} \${Version}\n' <pkg>"
   ```
   The output lists every Dockerfile `Step` header; each matching line belongs to the nearest `Step` above it: `Setting up <pkg> (<version>)` = installed or upgraded; `<pkg> is already the newest version` = named in that step's `apt-get install` but already current (e.g. `--only-upgrade` list entries); `Removing <pkg>` = removed (the cleanup step). The last line is the final state: a trailing `Removing` means the binary is not in the image. Before reading an absence as meaningful, confirm the log is complete (it reaches the final `Step N/N` line and contains `Setting up` lines). If the log is gone or incomplete, provenance is **inconclusive: monitor, change nothing**.
   Classify each binary of the source that is in the image (the build log's final state, or `ubuntu:24.04` when the log never mentions it); binaries in neither are not in the image. The finding is covered only if **every** one of them is covered; if any one is not, the finding follows that binary's bullet.
   Provenance decides **which evidence row of category 4 applies**, and nothing more on its own:
   - a `Setting up` or `already the newest version` line under an unpinned `apt-get install` step — a Dockerfile one (incl. the `--only-upgrade` list), as an automatic dependency of one, or by a tool's own `apt-get` (e.g. `libsoup-3.0-0` appears under the `RUN bzt -install-tools` step: Playwright's `--with-deps` install) → **covered**; use the **"OS package (apt)"** row, i.e. Launchpad `date_published` vs **image build start**.
   - not in the build log, **and** `dpkg-query` finds it in `ubuntu:24.04` → shipped by the base image and never reinstalled → check the version `dpkg-query` printed. If today's `ubuntu:24.04` **still ships the flagged version**, no rebuild clears it and an unpinned `apt-get install <other-pkg>` won't upgrade it → **not R, genuinely fixable**; go to step 1 (scan #222: `coreutils`, `libattr1`, `libp11-kit0`). If it ships the fixed version → use the **"base image"** row.
   - no binary of the source in either the build log or `ubuntu:24.04`, or Launchpad printed `NONE` → re-check the binary list from Launchpad above. Still none → **inconclusive: monitor, change nothing.**
   - not covered by any unpinned line → the coverage condition fails, so it is **not R**; go to step 1.

   **(b) Then apply the date test** from category 4 with that row:
   - published **after** build start → **R**, no change at all.
   - published **before** build start and still flagged → **split on what (a) found.** If (a) said **not covered**, the fix genuinely is not landing → act, go to step 1. If (a) said **covered**, something other than staleness is holding the version back (a dependency pin, a version copied in from an earlier stage) → **inconclusive: investigate and report, but do NOT add an `--only-upgrade` entry** — for a covered package that entry is inert in the master build (see below), so it cannot be the fix. Investigate with the build log you already have, comparing three versions: the package's last `Setting up` or `already the newest version (<v>)` version in the log (logged), the fixed version, and the scanned version. Logged == scanned < fixed → name the hold-back (a dependency pin, a copied file, mirror lag); logged >= fixed > scanned → a second copy or a later overwrite, report it as such; logged == scanned >= fixed → a stale scanner record, a suppression candidate.
   - ambiguous, empty, or inside the build→push window → **inconclusive: monitor, change nothing.**

   When the package is covered by an unpinned line, an `--only-upgrade` entry is also **inert in the `--no-cache` master build** (`Jenkinsfile:46`) — `--only-upgrade` can only act on a package that is installed *and* stale, and an unpinned install always yields pocket-current. (It is **not** inert in a layer-cached `taurus-branch-builder` build, where the earlier install layer can be reused while the `--only-upgrade` layer re-resolves — see the npm cached-layer caveat in `vulnerability_history.md`. Never read "it cleared in the branch scan" as proof the entry was needed.)

   *Worked example (2026-08-27, scan #216):* openssl `3.0.13-0ubuntu3.12` flagged, fixed in `.15`. It is **not** in the `--only-upgrade` list, and `openssl` depends on `libssl3t64 (>= 3.0.9)` — loose — so `libssl-dev`'s strict `=` does not drag the CLI forward. That looked conclusively "not covered", and an entry was added. It was wrong: `ubuntu:24.04` ships **no** `openssl` package, and the image's own apt history shows `openssl:amd64 (3.0.13-0ubuntu3.12, automatic)` installed by the Dockerfile's early `apt-get install … ca-certificates …` step at 2026-08-21 11:12:28 — pocket-current that day. So the correct evidence row was "OS package (apt)", not "base image"; `.15` published 2026-08-25, four days after build start. Correct answer: **R, zero code changes.** The entry was reverted before it was pushed.

   ⚠️ **The step-14/15 gate cannot catch this mistake** — a branch build shows the package gone either way, so it "validates" an inert entry. Settle provenance here, before the build; never let a green gate stand in for this check.
1. Look up the fixed package version on NVD, and confirm it exists in a noble pocket. **If the only fixed version ends in `+esmN`/`~esmN` it is Ubuntu Pro ESM — `apt-get` cannot reach it. Stop: that is not fixable here (→ Z), not an `--only-upgrade` entry.**
2. **Default fix — add the binary package to the existing UNPINNED `--only-upgrade` list** in the `FROM system-deps` stage (the block whose comment includes `# These entries are unpinned and self-maintaining`). Append the package name only, **no `=<version>`**, and add its CVE to that block's comment. Whenever you edit the block, run the notes' dead-name sweep over the whole block and report any `DEAD:` name (archive packages only: a third-party-repo package reads DEAD in a plain `ubuntu:24.04`):
   ```dockerfile
   # ... existing comment block: document "<pkg>: <CVE-ID> (-> <fixed-version>)"
   RUN apt-get update && \
       apt-get install -y --no-install-recommends --only-upgrade \
           <existing packages> \
           <new-package> && \
       rm -rf /var/lib/apt/lists/*
   ```
   Unpinned is deliberate and self-maintaining: it always resolves to the pocket's current version, so it can't break when Ubuntu supersedes a version, and it keeps working for future CVEs in the same package. Editing this block also busts its layer cache, which is what makes the upgrade actually re-resolve.
3. **Exact pin — last resort only.** A pinned `--only-upgrade <package>=<fixed-version>` in its own `RUN` is acceptable *only* when you must guarantee one specific version and have accepted the cost: **the build breaks the moment Ubuntu supersedes that exact version and drops it from the pocket.** If you do it, add a `# remove when …` marker. Never use a pin to "force" something the unpinned list already covers — that's the R mistake.
   Use `--no-install-recommends` in either form (consistent with the rest of the Dockerfile — keeps upgrades from pulling extra recommended packages).

---

#### Ruby gems (Dockerfile)

When a CVE is in a Ruby gem (path contains `/usr/local/rbenv/`). Facts and history behind it (including bundled vs pure default gems): `vulnerability_history.md`, "When a Ruby gem has a CVE".

1. **Bump `ARG RUBY_VERSION` first** if a newer Ruby in the current minor line (today 3.4.x) already bundles the fixed gem. A newer minor or major that bundles it is reported as `major-jump`, never applied in a CVE run: it changes the runtime customers' Ruby scripts execute on. For a default gem this is the **only** real fix: it replaces the stale `specifications/default/<gem>-<old>.gemspec` that Prisma reads, which `gem install` never does. Check what a candidate Ruby bundles before writing any gem install — default gems at `raw.githubusercontent.com/ruby/ruby/<tag>/lib/<gem>/version.rb` (json: `ext/json/lib/json/version.rb`), bundled gems in `raw.githubusercontent.com/ruby/ruby/<tag>/gems/bundled_gems` (tag format: `v3_4_12` for Ruby 3.x, `v4.0.9` for 4.x) — and confirm ruby-build has the version: `api.github.com/repos/rbenv/ruby-build/contents/share/ruby-build/<version>`. Re-check every run; ruby-build availability changes within days.
2. **Otherwise, install the explicit fixed version** (if that default-gem install would be this run's only fix and an earlier unmerged `CVE-fixes_*` branch on origin already carries it, do not push another one: report "still awaiting a human: branch <X> from <date>" and continue as a no-fix run; on Jenkins set `no_pr_note` to "still awaiting a human: branch <X> from <date> (Ruby runtime patch)") in the existing gem `RUN` in the `runtimes` stage (`gem install json` builds a native extension; `final` has no compiler). Use `gem install <gem> -v <fixed-version> --no-document`, never `gem update` (jumps to latest, not reproducible).
3. **Add the gem to the runtime assertion's `want` list** in that same `RUN`. It checks `Gem.loaded_specs[<gem>].version` — what `require` actually loads — and aborts the build otherwise. Keep `want` exhaustive, including gems Ruby now bundles correctly, so a Ruby downgrade also fails the build. Don't add a `<Const>::VERSION` fallback arm; it can't tell activation from a stdlib fallback. (The existing `ERB.version` arm is kept deliberately — don't add more, and don't strip it in a CVE run.)
   ```dockerfile
   RUN eval "$(${RBENV_ROOT}/bin/rbenv init -)" && \
       gem install <gem> -v <fixed-version> --no-document && \
       rbenv rehash && \
       ruby -r<gem> ... -e '<abort unless Gem.loaded_specs matches every entry in want>'
   ```

> ⚠️ **Never delete `specifications/default/<gem>-<old>.gemspec` (no purge).** Keeping it is what lets RubyGems activate the patched gem. For a default gem whose code lives in Ruby's stdlib, deleting it makes `require` load the OLD stdlib copy: Prisma goes quiet while the vulnerable code runs (verified 2026-09-03 in the published image: `ERB.version` 4.0.4, `JSON::VERSION` 2.9.1 after the purge). The purge recipe was removed from the Dockerfile for this reason.
>
> **Accepted cost:** Prisma keeps reporting the old version from that gemspec (today `json 2.9.1`) although the loaded code is patched. That finding is honest — don't delete the gemspec to clear it. It clears when a Ruby bundling the fix is available in ruby-build (step 1); then delete that gem's install and keep its `want` entry, set to the version the new Ruby bundles (the assertion compares exact versions). For this gem, the branch-scan proof is the build's assertion output, not the scan (see step 15, check 1).

---

### 8. Branch and worktree setup

Print a status line before each step.

**[1/3] Determine branch name**

Check if the branch already exists, **on `origin` and locally**: a fresh Jenkins pod has no local branches, so only `ls-remote` sees a branch already on `origin`; a repeat local run can leave an unpushed local branch, which only `git branch --list` sees:
```bash
git ls-remote --heads origin "CVE-fixes_$(date +%Y-%m-%d)*" "CVE-notes_$(date +%Y-%m-%d)*"
git branch --list "CVE-fixes_$(date +%Y-%m-%d)*" "CVE-notes_$(date +%Y-%m-%d)*"
```
- If neither lists it → use `CVE-fixes_YYYY-MM-DD` (or `CVE-notes_YYYY-MM-DD` for a notes-only branch — step 15)
- Decide per exact name, with the same loop as the notes-only snippet in step 15 (`ls-remote --exit-code` on that name, or `show-ref refs/heads/<name>`), so an existing `CVE-notes_` branch never bumps a `CVE-fixes_` one. A local-only collision is usually a leftover from an earlier local run: take the suffix, do not delete that branch.
- If the exact name is taken → append index: `CVE-fixes_YYYY-MM-DD-2`, `-3`, etc. Same suffix rule for `CVE-notes_`.

**[2/3] Verify .worktrees/ is in .gitignore**

```bash
grep -q "^\.worktrees" .gitignore || echo ".worktrees" >> .gitignore
```

**[3/3] Create git worktree**

```bash
git fetch origin master && \
git worktree add .worktrees/<branch-name> -b <branch-name> origin/master
```

All subsequent steps (fixes, tests, commit, push) run from inside `.worktrees/<branch-name>/`.

### 9. Apply all auto-fixes inside the worktree

Repeat all the fix steps from step 7 — but now operating on files inside `.worktrees/<branch-name>/` instead of the main working directory.

### 10. Run unit tests

After applying all fixes inside the worktree, run the full unit test suite (live figures: `vulnerability_history.md`, "Measured job durations") — tell the user and that this is expected.

```bash
cd .worktrees/<branch-name> && python -m nose2 -s tests/unit -v
```

**If tests fail → stop. Do NOT commit.** (If the failure is attributable to a fix you applied — not a pre-existing flake — that is a durable lesson: record it per step 15's failed-fix route before stopping, on the notes-only branch (or the R-only branch if `R > 0`) off master. No fix branch was pushed, so name none and leave `fix_branch` unset, and say the unit tests, not the decision gate, rejected the fix.) `BUILD_URL` (a standard Jenkins env var, present for any Jenkins-triggered run and absent for a bare local run - the same signal used elsewhere in this skill) decides what happens to the worktree:

- **`BUILD_URL` unset (interactive/local run) — do NOT remove the worktree.** Report:
  - Which tests failed and the error output
  - The worktree path: `.worktrees/<branch-name>`
  - The branch name so the user can investigate

  Tell the user:
  > "Tests failed. The worktree has been left at `.worktrees/<branch-name>` on branch `<branch-name>` for you to investigate. Once you've resolved the failures, you can commit and push manually from that directory."

- **`BUILD_URL` set (Jenkins-triggered run) — do not try to preserve the worktree.** There is no persistent workspace to leave it in (the Jenkins job wipes the whole workspace after every build, success or failure) and no one present to use it if there were. Just report which tests failed and the error output, and state plainly that the worktree could not be preserved for investigation because this was a headless run - do not claim it was left anywhere.

**If tests pass → continue to the coverage gate below.**

#### Coverage gate (predict the `codecov/project` check before pushing)

The PR's `codecov/project` check uses codecov defaults (`target: auto, threshold: 0%`) — **any** net coverage decrease over `bzt/` (excluding `bzt/resources`, per `.codecov.yml`) fails it and blocks merge. Detect this locally **before** committing/pushing.

- **If no `bzt/**/*.py` file was modified** (only `Dockerfile`, `requirements.txt`) → coverage cannot change (CI measures `--source=bzt` only). Skip this gate.
- **If any `bzt/**/*.py` was modified** (e.g. the npm `PACKAGE_NAME` in `bzt/modules/javascript.py`) → measure base-vs-branch coverage in the same env and compare:
  ```bash
  # paths are anchored to the main checkout, so each line works from any cwd; a failed cd stops the line,
  # while test failures do not (coverage run exits non-zero on them, and the report is still needed)
  # branch
  cd "$(git rev-parse --git-common-dir)/../.worktrees/<branch-name>" && { coverage run --source=bzt -m nose2 -s tests/unit -v ; coverage report | tail -1; }
  # base - a clean origin/master checkout in its own directory, never the branch worktree (clears a leftover one first)
  cd "$(git rev-parse --git-common-dir)/.." && { git worktree remove --force .worktrees/coverage-base 2>/dev/null; rm -rf .worktrees/coverage-base; git worktree prune; } && \
    git worktree add --detach .worktrees/coverage-base origin/master && \
    cd .worktrees/coverage-base && { coverage run --source=bzt -m nose2 -s tests/unit -v ; coverage report | tail -1; }
  cd "$(git rev-parse --git-common-dir)/.." && git worktree remove --force .worktrees/coverage-base
  ```
  Compare the TOTAL %. First check each report's file paths (`coverage report | head -5`) are under the directory being measured; if they point at the main checkout or site-packages (an installed `bzt`), the gate is invalid - say so instead of reporting a delta. (Absolute numbers differ from CI if the local Python errors some tests — that's fine; the gate is the branch-vs-base **delta**, which reproduces locally as long as both runs use the same env.)

**If branch coverage < base coverage → the PR will be blocked.** Take action before pushing:
1. Prefer adding/extending a unit test that covers the lines/branches the change left uncovered.
2. If the drop comes from a change that collapses a previously-tested branch (e.g. making two constants equal), reconsider whether that change is even in scope — JMeter/Gatling version bumps are **not** (category 1), and that was the original cause.
3. Only push once branch coverage ≥ base coverage.

### 11. Commit the fixes (do NOT push yet)

Commit so the local review (step 12) has a concrete diff, but **do not push** — the review may amend this commit, and the branch should be reviewed **before** the expensive build + re-scan (step 14) runs on it.

**Stage and commit** (from inside the worktree). Stage only files that actually changed — the in-scope fix targets are `requirements.txt`, the `Dockerfile`, and `bzt/modules/javascript.py` (npm direct `PACKAGE_NAME`):
```bash
cd .worktrees/<branch-name> && \
git add requirements.txt Dockerfile bzt/modules/javascript.py
```
(Do **not** stage `bzt/modules/jmeter.py` or `bzt/modules/gatling.py` — bumping `JMeter.VERSION`/`Gatling.VERSION` is category 1, out of scope. `bzt/modules/java/tools.py` is a **permitted-but-discouraged** target: stage it only if you deliberately bumped a `JarTool` version constant (TestNG, JUnit, org.json, etc.) for a specific reason — recipe in `vulnerability_history.md` ("When a Java jar has a CVE"). `bzt/modules/services.py` holds `PipInstaller.pip_constraints`, which governs the scanner-visible `/root/.bzt/python-packages/` tree that `RUN bzt -install-tools` builds — stage it only when a Python case-6 finding is NOT R and a constraint is actually needed.)

Commit message:
```
Fix CVE vulnerabilities - <comma-separated list of packages bumped>

Auto-fixed by prisma-taurus skill.
CVEs fixed: <comma-separated CVE IDs>
```

Do **not** push yet — the push is step 13, after the local review.

### 12. Local code review — before the push (amend into the commit)

Review the committed-but-unpushed diff (`Dockerfile`, `requirements.txt`, and any `bzt/**/*.py`) with an independent reviewer **before pushing**, so any accepted fix is **amended into the commit** and the branch is pushed once, clean — and the build + re-scan (step 14) then validates the **already-reviewed** image (reviewing *after* the branch build + scan would invalidate it). It catches judgment mistakes a self-check misses (deleting a Ruby default gemspec to silence the scanner, an `apt` pin so exact it breaks on the next security-pocket bump, a fix that won't actually land, a `|| true` that masks a failure).

**Pick the reviewer by what's available — this step must never block or fail the run because a review tool is missing (a "not available"/"unknown skill" error is not a failure; fall through to the next option):**
1. If the **`superpowers:requesting-code-review`** skill is available, use it (preferred — an independent agent).
2. Else, if the **`/code-review`** skill is available, use it (diff-scoped review).
3. Else (neither installed), **skip the review and go straight to the push (step 13).** Note in the PR body that no automated review ran. Do **not** error out.

> **This order is MECHANICAL, not advisory. If `superpowers:requesting-code-review` is available, you MUST use it — always.** It is option 1 and it is mandatory whenever present; `/code-review` is a fallback used **only** when `superpowers:requesting-code-review` is genuinely absent or errors on invocation. Do **not** choose `/code-review` (or skip) while `superpowers:requesting-code-review` is available. There is **no exception for a "small" or "Dockerfile-only" diff, no "right-sized / lighter tool" judgment** — diff size is irrelevant to this choice and must never move you off `superpowers:requesting-code-review`. If you ever believe the fallback is better for the situation, do **not** silently substitute it: state out loud "the skill mandates `superpowers:requesting-code-review`; I'm considering `/code-review` because `<reason>`" and get confirmation before deviating. Substituting your own optimization for this explicit order is a process error even when the outcome would be the same.

Then, whichever ran (if any):
1. Invoke the chosen review skill on the committed fix diff. **The reviewer reads and reports; it must not change anything** — no edits, no `sed -i`, no re-running a Dockerfile step against a reference extraction to "test" it (build #6's review did that to the .NET SDK reference copy and made a live `sed` look dead; see the .NET SDK bump section, step 3). Tell the reviewer this in its prompt.
2. **Triage every comment yourself — do not auto-apply.** Decide **change** vs **keep as-is** with technical rigor (as in `superpowers:receiving-code-review`), and justify each call:
   - Accept when it improves correctness, robustness, or matches an in-repo convention (e.g. add a new gem to the Ruby assertion's `want` list instead of a separate check; keep an `apt --only-upgrade` unpinned so a security-pocket bump doesn't later break the build).
   - Reject/keep when the current change is already correct, or the comment conflicts with the skill's classification rules (e.g. a suggestion to fix a JMeter/Gatling-bundled, ESM, or scanner-appeasement finding — out of scope here; keep it as-is).
3. If you accept changes, apply them, **`git add` the changed files**, then **`git commit --amend --no-edit`** into the fix commit — safe, because nothing is pushed yet (**never force-push**). (Without the `git add`, `--amend` re-uses the previous tree and your accepted edit is silently dropped — never pushed, never in the PR.)
4. Record the outcome for the PR body: which comments were applied, which were consciously kept and why.

### 13. Push the branch (NO PR yet)

Only after the review-and-amend pass. The branch must exist on `origin` so `taurus-branch-builder` can build it. **Do not create a PR here** — the PR is created in step 15, only after the branch scan passes step 15's gate.
```bash
cd .worktrees/<branch-name> && git push -u origin <branch-name>
```

The worktree can be removed now (the branch is on `origin`). The push above left the shell inside the worktree, so `cd` back to the main checkout first - `git worktree remove` run from inside the worktree exits 0 and deletes the directory anyway, and every later Bash call then fails on a missing cwd:
```bash
cd "$(git rev-parse --git-common-dir)/.." && git worktree remove .worktrees/<branch-name>
```

### 14. Build the branch into an image and re-scan it

Trigger `taurus-branch-builder` to build the pushed branch into a Docker image, run integration tests, and run a Prisma scan on the resulting image. This is the verification gate before any PR.

```bash
curl -s -o /dev/null -D - -X POST -u "$JENKINS_USERNAME:$JENKINS_TOKEN" \
  "https://blazect-jenkins.blazemeter.com/job/taurus-branch-builder/buildWithParameters?branch_name=<branch-name>&run_integration=true&push_docker=true&public_docker=false&publish_internal_python=false&PERFORM_PRISMA_SCAN=true"
```

Parameter rationale:
- `run_integration=true` — catches breakage unit tests can't (the Dockerfile gem/npm/apt steps only run for real here).
- `push_docker=true` — pushes to the **internal** GCR registry (`us.gcr.io/verdant-bulwark-278/taurus:<branch, lowercased>-<build>`); `twistcli` scans that image. **Required** for the scan.
- `public_docker=false` — **never** publish a branch image to the public registry.
- `PERFORM_PRISMA_SCAN=true` — runs `twistcli images scan --details` and prints the full vulnerability table inline in the build console.

Capture the `Location:` header (queue item URL), poll the queue item for `executable.number` to get the build number, then poll the build until `building=false` (live figures: `vulnerability_history.md`, "Measured job durations"). Tell the user the build number and that you are waiting. **This is the longest wait in this skill — per the polling-safety section above, poll it via repeated separate Bash calls, never a sleep loop or a backgrounded wait.**

```bash
curl -sL -u "$JENKINS_USERNAME:$JENKINS_TOKEN" \
  "https://blazect-jenkins.blazemeter.com/job/taurus-branch-builder/<BUILD>/api/json?tree=building,result"
```

**If `result` is `FAILURE`** → integration or the build broke. Stop, do NOT create a PR, and give the console URL. **A Dockerfile change that does not build is the same durable lesson as one that builds and does not clear** — before stopping, apply step 15's failed-fix route (record why it broke, then the R-only or notes-only PR per `R`):
`https://blazect-jenkins.blazemeter.com/job/taurus-branch-builder/<BUILD>/console`

### 15. Compare scan results and decide whether to PR

Fetch the build console and parse the `twistcli` table (it starts at the line `Scan results for: image us.gcr.io/...:<branch, lowercased>-<build>`):
```bash
curl -sL -u "$JENKINS_USERNAME:$JENKINS_TOKEN" \
  "https://blazect-jenkins.blazemeter.com/job/taurus-branch-builder/<BUILD>/console"
```

Strip ANSI codes and count rows by severity (`critical`/`high`/`medium`/`low`). **Parse the whole table — it is large; do not truncate the byte range.**

> **Method-mismatch caveat (reconciles with the "compare CSV to CSV" rule in the republish section).** This step compares a twistcli **console-table parse** against the baseline **`taurus.csv`** — two different extraction methods, which can differ by a row or two on identical content. That does not invalidate this gate, but it does set which signal is authoritative:
> - **Check 1 (per-package verification) is authoritative** — "is `<pkg> <old-version>` still listed?" is a presence test, immune to counting differences. Never override it with an aggregate.
> - **The aggregate is reported, not gated on.** It moves with scanner drift and rebuild re-resolution as well as with the fixes. To settle a doubtful per-package result, re-run `prisma-cloud-ondemand-scan` on the branch image and compare CSV to CSV.
> - The strict "CSV to CSV" rule applies to **judging small deltas and to verifying a republish** — not to this step's pass/fail.

Then do two checks:

1. **Per-fix verification** — for every package you fixed, confirm its vulnerable version is **no longer flagged** in the branch scan. If a package is still flagged at the old version, that fix did NOT land — diagnose it before proceeding. **Exception:** a Ruby default gem installed by `gem install` stays flagged by design (its old default gemspec is kept); its proof is the build's `Ruby CVE check OK` line, and the finding is reported as accepted (see "Ruby gems").
2. **Aggregate comparison** — compare the branch counts (total + per severity) against the baseline scan from steps 4–5.

**Decision gate** (step 15's per-package test, not the all-severity total and not the X→Y reporting framing from step 5):
- **Passes when** (1) every fixed package's old version is gone from the branch scan (Ruby default-gem exception as in check 1) and at least one is gone, and (2) no CVE appears that was not flagged on that package (any version) at baseline, on a package this run edited, on any package in the tree the edit re-resolves (the npm `overrides` parent's tree, the wheel's `requirements.txt` tree), or on a newly installed package (absent from the baseline's full package inventory: the scan job's `taurus.json` artifact (`taurus%40sha256.json` after a digest re-baseline), `results[0].entityInfo.packages[].pkgs[]`; a package listed there at the same version is unchanged, only newly flagged). **Exceptions:** the advisory shows the baseline version was also affected (scanner drift: OSV for npm/PyPI/Maven/RubyGems/NuGet, the `noble` entry for an OS package); for a new package, a cause other than this run's edit is named. Packages that moved without an edit (rebuild re-resolution, or older versions from cached layers) and findings on unchanged (package, version) pairs are reported, never gate-failing. When a branch-scan CVE's package name exists at more than one path in the baseline inventory, whether or not the CVE looks new, the twistcli table (no `Path`) cannot say which copy it is on: settle it with an on-demand scan of the branch image (its CSV has `Path`), never from the name alone. A presence test cannot detect appeasement (gemspec deletion, `.deps.json` or dpkg `sed`); those stay governed by the existing rules and the step-12 review. Passes → proceed to create the PR (below). A run whose **only** fix is a Ruby default-gem install has no fixed package gone, so it does not pass — but it is **not** the failed-fix route either (nothing failed, no lesson to record): create no PR, report that the runtime assertion passed and the finding is accepted (`runtime-patched`), and name the pushed branch for a human to decide. Set `no_pr_note` for step 17 to "runtime patch verified for <gem> on branch `<branch>` (Ruby CVE check OK); no PR - Prisma keeps reporting the stale default gemspec, a human decides whether to merge".
- **The gate above did not pass** (a fix silently failed to land, or a fix brought in a new CVE) → do NOT create a PR. Report the comparison, the failed fixes and why, and stop. Tell the user the branch is pushed and the build number so they can decide.
  > **Record the lesson before stopping — this is the most valuable one the skill produces.** "This fix was applied and the finding did not clear, because X" is exactly what stops a future run repeating the same attempt, and it is only knowable here, after the branch scan. The fix branch cannot carry it (its code change is the thing that failed), so branch off **master**, write the lesson into `vulnerability_history.md` per the reconciliation below, push, and open a PR for it. Leave the failed fix branch pushed and unmerged for inspection, and name it in that PR's body. Losing this lesson to keep the run tidy is the worse outcome.
  >
  > **Which variant depends on `R`, exactly as at step 6 — check it before writing the body.**
  > - **`R = 0`** → `CVE-notes_YYYY-MM-DD` and the **notes-only PR**.
  > - **`R > 0`** → the **R-only PR** instead, carrying the lesson in the same commit. Merging it still republishes `unstable` and still clears the `<R>` findings, so the notes-only contract ("fixes nothing and clears nothing") would be false here. **One PR per run** — never a notes-only PR beside an R-only one.
  >
  > Either way the body must say a fix was attempted and the gate rejected it, and name the unmerged fix branch.

**Before the Jira ticket and the PR — re-check the classification (also on the R-only path).** The trigger is **publishing numbers, not creating a PR**. "Publishing" means an artifact that outlives the run — a PR body, the Slack post, or the step-19 final summary — **not** step 5's in-run table, which is working output you are free to correct later. Run this before the first such artifact — the PR body here, or, on a run that creates no PR at all, the Slack post (step 17) and the final summary (step 19). A run that stops at step 6 still publishes its counts, so it still owes this re-check. The PR body is written in this invocation; phase 3 (Slack + final summary) runs without a GitHub token and cannot edit it. Build #7 found in phase 3, while compiling the step-18 manual list, that 6 .NET SDK CVEs it had counted as "not actionable" were fixed by SDK 8.0.426, and the R-only PR #2036 merged with the wrong text. So, right after the decision gate **resolves — whichever way it went** — and on any path that reaches a PR body, a notes-only PR, or step 17 (on the R-only path, before anything else in this step):
1. **Build the step-18 lists now** (JMeter/Gatling and the manual-intervention items) **and the Z breakdown.**
2. **Repeat, per category, the lookup that could prove the classification wrong** — one scripted loop over the distinct CVE IDs of each category, not a manual review of all of Z (most of Z is JMeter/Gatling, which is policy). Use `vulnerability_history.md` to know what to look up (e.g. a recorded re-check condition); a note's verdict never replaces the lookup.
   - **.NET SDK rows** (`/usr/share/dotnet/sdk/`) → from the fix branch's checkout — or, when the run has no branch, from the workspace checkout of master, which has the same `Dockerfile` — run the `releases.json` snippet in the .NET SDK bump section. Fixable only if a newer release names the CVE in its `cve-list` **and** that release's tarball ships the fixed version in the flagged file (category 2). The `cve-list` alone is not enough: `dotnet-format`'s Pkcs 8.0.1 is named in 8.0.32's `cve-list` and still ships unpatched.
   - **No released patch** (`needed` / `open` / `deferred`) **and ESM-only OS rows** → `https://ubuntu.com/security/cves/<CVE>.json`, the `noble` entry for the package. **This feed rate-limits and the loop is ~200 requests: cap concurrency at ~4, retry with backoff, cache per CVE in a file outside the git tree (`${WORKSPACE:-/tmp}/ubuntu-feed-cache.json`, written as results arrive), and count any CVE you could not resolve as INCONCLUSIVE — never as "not fixable".** The loop's output is a count of newly-fixable rows, so timed-out lookups silently contribute zero and the run reports a passed re-check on a sample (measured: 12 workers lost 98 of 197; 4 with retry resolved 197 of 197 on one run, but only 24 of 220 on 2026-11-10, when the feed answered most requests with 503/504). Make one pass with these settings, and end it early if at least 15 of the first 20 CVEs fail after their retries (5xx or timeout), or after ~10 minutes (a slow feed that still answers never trips the failure test). If it leaves most CVEs unresolved (a feed outage or client throttling; a later run can resolve them), do not repeat the pass: count the rest as INCONCLUSIVE and state that count in the published numbers. "Do not repeat the pass" means do not run the whole list again. If that cache file already holds a pass from earlier in this session (before step 6, `vulnerability_history.md`, "Fix Status moves on its own"), run one pass over only the CVEs it does not hold as resolved (left INCONCLUSIVE, or not in its list), with the same settings, instead of starting over. Fixable only if `status` is `released` **and** `pocket` is `security` or `updates` **and** the fixed version in `description` has no `+esm`/`~esm`. A `released` entry in an `esm-*` pocket is still ESM; `not-affected` is a suppression candidate, not a fix.
     - **Not an Ubuntu-archive package → this feed says nothing about it.** `nodejs` at `<v>-1nodesourceN` comes from NodeSource, but Prisma matches it against Ubuntu's `nodejs` entry (`needed`), so the lookup above "confirms" Z for the wrong reason. Check the upstream fixed versions instead (the CVE's Node.js security release); if the installed version is already past the fix for its major line, the row is a false positive → still Z (`no-released-patch`), but list it as a Prisma suppression candidate in step 18 (scan #320: 7 such rows, e.g. `CVE-2024-27983` on `22.23.4`). If it is **not** past the fix: a fixed release in the same major on `deb.nodesource.com` → run the category-4 gate (the Dockerfile's `apt-get install -y nodejs` is unpinned); a fix only in a later major → manual (`ARG NODE_VERSION` bump), list it in step 18.
   - **No released patch, npm / PyPI** → get the fixed range from the advisory (`POST https://api.osv.dev/v1/query` with `{"package":{"name":"<pkg>","ecosystem":"npm"}, "version":"<installed>"}`, ecosystem `PyPI` for Python, `Maven` with name `group:artifact` from the JarTool `REMOTE_PATH` for a JarTool jar), then confirm in `registry.npmjs.org/<pkg>` / `pypi.org/pypi/<pkg>/json` that a version in that range is published. Request the npm document with `-H 'Accept: application/vnd.npm.install-v1+json'`: it lists every version, while the full document for a package like `npm` is large enough to time out (2026-11-10 run). It has no `time` field, so fetch the full document only when sub-step 3 needs a release date.
   - **JMeter/Gatling, k6 internals, JDK later-major, distro pip** → no lookup; these are policy.
3. **Run the category-4 gate on anything newly fixable.** Its build-start evidence needs the Jenkins-authenticated lookup from category 4, so this sub-step must run in an invocation that has `JENKINS_USERNAME`/`JENKINS_TOKEN` — phase 2, never phase 3. If you reach here without them, say so plainly and do not guess the date test. A fix published after build start, for a package an unpinned line covers, is **R**. What that means depends on the path:
   - **A PR exists** (fix, R-only or notes-only) → add it to R with its evidence; merging that PR clears it. Do not fix it here — the image was already verified at step 14.
   - **Nothing was pushed this run** (the step-6 stop) → step 14 never ran, so "already verified" does not apply, and there is no PR to clear it. A newly-found `R` **reopens the step-6 R-only path**: push the branch and open the R-only PR rather than reporting the finding and stopping. Dropping it costs a week of a zero-code win.
   Anything else newly fixable goes to X − Y with the reason `pre-pr-recheck`.
4. **Re-count X, Y, R and Z** and use the corrected numbers for the Jira ticket and the PR body. A misclassification found here is a durable lesson for the `vulnerability_history.md` reconciliation below.

Step 18 prints the same lists in phase 3; they must match the PR body.

**Before creating the PR — create a Jira Story for the fixes and reference its key in the PR.**

Do this **only after the decision gate passes** (never for a run whose gate did not pass — otherwise you leave an orphan ticket). Load the deferred Atlassian (Jira) MCP tools first, e.g. `ToolSearch` with `select:mcp__claude_ai_Atlassian_Rovo__atlassianUserInfo,mcp__claude_ai_Atlassian_Rovo__searchJiraIssuesUsingJql,mcp__claude_ai_Atlassian_Rovo__createJiraIssue,mcp__claude_ai_Atlassian_Rovo__editJiraIssue,mcp__claude_ai_Atlassian_Rovo__getTransitionsForJiraIssue,mcp__claude_ai_Atlassian_Rovo__transitionJiraIssue` (add `getAccessibleAtlassianResources` if you need the cloudId).

Site / cloudId: `perforce.atlassian.net` = `2accdbdb-9d65-4c22-b174-5d4a9d437c59`. Project `MOB` (name "R&D"), issue type `Story`.

| Field | Value |
|---|---|
| Project | `MOB` |
| Issue type | `Story` |
| Summary | short and imperative — the task, not the outcome. e.g. `Fix CVE vulnerabilities in blazemeter/taurus Docker image (YYYY-MM-DD)`. Never past tense (`Fixed …`), never a count in the title. |
| Description | **SHORT, and written as work to be done — never a report of work already finished.** A Jira Story states a task; the changelog belongs in the PR, not here. Use exactly three headings, a few lines each: **Problem** (what is wrong with the image, e.g. `<X>` fixable CVEs in `blazemeter/taurus:unstable`, worst severity, and — when `R > 0` — that `<R>` of them need only a republish); **To do** (imperative bullets: bump/upgrade `<package>` to `<version>`, one per package, not per CVE); **Acceptance criteria** (verifiable end states: the old version no longer appears in a Prisma scan of the image; unit tests and integration pass). Keep CVE IDs out of the body except where one identifies the work — the PR carries the full table. **No commit SHAs, no "fixed X → Y" past-tense summary, no per-CVE scoreboard.** |
| Assignee | **the developer running the skill** — `atlassianUserInfo` accountId; never hardcode a person |
| Labels | `["ai_assisted"]` |
| **Scrum Team** (`customfield_10067`) | **required on create** — hardcoded to **Sparta**, option id `21405` |
| **Product** (`customfield_10350`) | **required on create** — hardcoded to **Blazemeter**, option id `21409` |
| Sprint (`customfield_10020`) | the team's active sprint — resolve dynamically (step 2) and set it (step 4); it is **not** auto-assigned |
| Status | transition to **In Progress** after creation |

> ⚠️ **The MOB Story create screen rejects a create that omits `customfield_10067` (Scrum Team) or `customfield_10350` (Product)** — both are mandatory and have no default. For now they are **hardcoded** to this team's values (Scrum Team = Sparta `21405`, Product = Blazemeter `21409`). If another team starts running this skill, switch these to per-run values derived from the runner's own recent MOB issue instead.

1. `atlassianUserInfo` → the runner's `accountId` (assignee).
2. **Resolve the active sprint** — read it off the runner's most recent issue currently in an open sprint (the Atlassian MCP has **no board/sprint tool** and only `read/write:jira-work` scope, so the Agile API for "active sprint" is unavailable — reading an existing issue's Sprint field is the scope-free path):
   ```
   searchJiraIssuesUsingJql
     jql:    project = MOB AND assignee = currentUser() AND sprint IN openSprints() ORDER BY updated DESC
     fields: ["customfield_10020"]
   ```
   The **active sprint** = the entry in the top result's `customfield_10020` array whose `state == "active"` → its numeric `id` (e.g. `27845` = `26-Q2-S6`). (The "resolve dynamically / set it" pointers above are to sub-steps 2 and 4 of *this* numbered list, not to top-level skill steps 2/4.)
   - *Fallback:* if the runner has no open-sprint issue, resolve via `project = MOB AND "Scrum Team" = "Sparta" AND sprint IN openSprints() ORDER BY updated DESC`. If still none, create without a sprint and flag it for manual assignment.
3. `createJiraIssue` — `projectKey=MOB`, `issueTypeName=Story`, summary, description, `assignee_account_id=<accountId>`, `additional_fields: {"labels":["ai_assisted"], "customfield_10067":{"id":"21405"}, "customfield_10350":{"id":"21409"}}`. Capture the returned key, e.g. `MOB-XXXXX`. (The Sprint field is usually not on the *create* screen — set it in the next step.)
4. **Set the sprint:** `editJiraIssue` on the new key with `fields: {"customfield_10020": <activeSprintId>}` (numeric id). If the write is rejected (some boards restrict sprint assignment via API), flag the sprint for manual assignment — don't block the PR.
5. `getTransitionsForJiraIssue` → find the **In Progress** transition id → `transitionJiraIssue`.
6. **Read the ticket back** (`customfield_10020`, `status`) to confirm the sprint landed and status is *In Progress* before moving on.

**Reference the key in the PR, not the commit.** The fix commit was already made and pushed at step 13 (before this ticket exists), so the key can't be in it — and that's fine. Put the key in the **PR title and body** only (next step). Do **not** amend or force-push the fix commit to backfill the key: leaving the verified commit untouched keeps it matching exactly the image already built and scanned by `taurus-branch-builder`.

**Before creating the PR — reconcile `vulnerability_history.md` on the SAME fix branch (so it ships in this PR, no separate PR):**

> ⚠️ **This file lives at the repo root, not under `.claude/`, on purpose.** Headless/`dontAsk` runs are denied Edit, Write, *and* Bash-based writes (redirects, `sed -i`, etc.) against anything under `.claude/` — a hard, tool-agnostic guardrail, confirmed empirically, that no `--allowed-tools`/`--add-dir` combination changes. It used to live at `.claude/skills/prisma-taurus/vulnerability_history.md`.

`vulnerability_history.md` is a **problem-solving reference, not a log of what happened.** Its job is to help a future run (a) fix similar vulnerabilities faster and (b) know when a temporary fix can be removed because a newer upstream version resolved the original CVE. Update it **in place** — improve the matching recipe or pattern; do **not** append a blow-by-blow "what happened today" entry.

**The write test — apply it to every line before adding or editing it:**

> **Without this line, would the next run make a wrong decision?**

Only a yes earns a write. This skill already forces the next run to read the live sources for itself (registries, `releases.json`, the Ubuntu CVE JSON, the npm/cli lockfile, `apt`), and a note's verdict never replaces that lookup. So anything the next run re-derives on its own is not knowledge this file can supply — recording it only plants a sentence that goes stale and pulls a later run into refreshing it.

- **Passes the test** — the rule or trap that sends a run down a wrong path, and the condition that lifts a deferral: *don't bump to `npm@12` — 12.x has shipped older bundled deps than 11.x*; *never unpack a fixed dep into npm's own `node_modules`*; *this pin can't move past X because `setup.py` needs `pkg_resources`*. These stay true whatever the next scan says.
- **Fails the test** — today's version of anything, which packages this scan flagged, what a lookup returned today, "still not fixed as of scan N". That is status, and the next run gets it live and more accurately than this file ever could.

**Effort is not a reason to write.** A run that re-verified every standing deferral and found them all still correctly deferred has confirmed the file, not learned from it. Change nothing.

At the end of every run, reconcile it for two things:
- **A durable lesson** (must pass the write test) — a fix that silently didn't land and its root cause, a new not-buildable category, a corrected recipe, or a non-obvious decision worth preserving. The most valuable of these are only known *after* the branch scan in this step. Fold it into the matching "Patterns" recipe (or add a new recipe), not into a dated timeline.
- **A removal condition** — if this run **pruned** a now-unneeded fix (step 7) or added a new temporary fix, record *under that recipe* what the fix is for and the upstream condition that makes it removable, so a future run can prune it confidently.

**Prune when you write.** Every edit to the notes must also leave them no longer than they need to be:
- **Replace, don't stack.** If the new lesson corrects, updates or supersedes an existing entry, rewrite or delete that entry — never leave the old and new versions side by side (the notes take priority over this file, so a stale entry left next to the new one still steers the next run).
- **No duplication.** If a fact is already stated in this skill, it does not belong in the notes. Every lesson, including a new rule, goes in `vulnerability_history.md`.
- **Rule plus one-line reason.** No run narrative ("run #N found…"); at most one "as of build N" marker, and refresh it only when you are already rewriting the line it marks — never as an edit of its own (see the status rule below).
- **Rewrite status into rule — never refresh it.** When you find an existing entry stating something the next run re-derives live (a version snapshot, "current state as of scan N", which packages were flagged), do **not** update it to today's values. Cut it down to the durable rule underneath, or delete it if there is none. Refreshing status is how a line that fails the write test survives from run to run, and a stale one can talk a later run out of the lookup it owes. This is a restructuring, not the evidence-based deletion below: you are stripping status off a rule, not retiring a lesson, so it needs no proof that the old values were wrong. **Two exemptions, both narrow.** An entry whose own text declares itself volatile and says to overwrite it in place — "Measured job durations (volatile)" is the one that exists today, and this skill cites it six times — is maintained, not stale: refresh it or leave it, never delete it. And the current value attached to a standing re-check condition — **before it or after it** — is *part of the condition* (it is what the next run compares against to decide the deferral still holds), so it stays. Apply this rule only **within an entry you are already rewriting** for another reason — finding one lesson is not licence to sweep the file for status.
- **Delete only on positive evidence.** Re-check only the entries the new lesson touches; remove or correct one only when the current code or Jenkins shows it is false. If you cannot check it, keep it unchanged.
- **No fixed size limit.** Never delete a lesson that is still true and actionable just to save space.

If the run applied known recipes cleanly and there is no new lesson and nothing to prune, change nothing and go straight to the PR — don't pad the file. **This is the normal outcome, not a failure to notice something**, and it is near-certain on a run that fixed nothing: re-checking deferrals and finding them all still correctly deferred is status, not a lesson. When there *is* something to record, commit it **on the fix branch** alongside the code fixes and push, so the doc update is part of this same PR rather than a separate one. **If no branch has been pushed this run** — not the R-only case, which already has one, but the case where the run fixed nothing, or tried a fix and the gate rejected it — create `CVE-notes_YYYY-MM-DD` off current master, commit the notes edit alone, push it, and open the **notes-only PR** variant below.

*Reconciliation onto a branch this run already pushed (fix branch, or the R-only docs branch):*
```bash
cd .worktrees/<branch-name>   # or re-add the worktree on that branch if already removed
git add vulnerability_history.md
git commit -m "Document <lesson> in prisma-taurus history"
git push origin <branch-name>
```

*Notes-only branch (nothing pushed yet this run):*
```bash
cd "$(git rev-parse --git-common-dir)/.."   # the fix worktree may be the cwd; do not nest worktrees
git fetch origin master
# same-day collision check (step 8 [1/3]) - origin (ls-remote) and local branches
NOTES_BRANCH=CVE-notes_$(date +%Y-%m-%d)
n=2; while git ls-remote --exit-code --heads origin "$NOTES_BRANCH" >/dev/null 2>&1 || git show-ref --verify --quiet "refs/heads/$NOTES_BRANCH"; do
  NOTES_BRANCH="CVE-notes_$(date +%Y-%m-%d)-$n"; n=$((n+1)); done
git worktree add ".worktrees/$NOTES_BRANCH" -b "$NOTES_BRANCH" origin/master
cd ".worktrees/$NOTES_BRANCH"
# write the lesson into vulnerability_history.md here
git add vulnerability_history.md
git commit -m "Document <lesson> in prisma-taurus history"
git push -u origin HEAD
```
In both cases push in the same Bash call as the commit. A commit that is never pushed is lost when the Jenkins workspace is cleaned up (build #10 lost its notes this way: its push failed on an expired token). If the push fails, say so plainly and write the lesson text itself into your reply, so it survives in the Jenkins console. Printing the diff from a Bash call does not put it in the build log: the Jenkins console shows only the model's narration, not tool output.

**Create the PR.** The gate decides *which variant*, not *whether*: it passes → the normal fix PR below; it fails → the failed-fix route above (R-only or notes-only). Do this in **two independent steps** so creating the PR never depends on Copilot being available.

> **Docs-only / R-only PR (`Y = 0`, `R > 0`) — use this variant of the contract.** When the run made no code fix and the PR exists to carry the reconciliation *and* trigger the rebuild that clears R (see step 6), three items in the body list below cannot be satisfied honestly. Substitute, don't omit silently:
> - **The pre-PR re-check** ("Before the Jira ticket and the PR", above) — run it first; it applies to this variant too.
> - **Jira** — skip it (no fix work to track), and **omit the key from the PR title** rather than inventing one. Say in the body: "No Jira ticket — no code fix to track."
> - **The `taurus-branch-builder` verification line** — do **not** include it; asserting it would be a false verification claim. Replace with: "No branch-build verification — this PR contains no code change to verify. The `<R>` findings below are expected to clear when this PR is merged, because the merge rebuilds and republishes `unstable`."
> - **The decision gate** (step 15's per-package test) — not applicable; there is no branch scan. The gate guards *fix* claims, and this PR makes none. (Failed-fix route with `R > 0`: the gate did run — lead the body with it: say it rejected the fix, name the unmerged fix branch, and set `fix_branch` for step 17, as in the notes-only failed-fix sub-case. A step-10 unit-test rejection with `R > 0` lands here too: no gate ran and no fix branch exists, so say the unit tests rejected the fix and set `unit_test_reject = True` instead.)
> - **No worktree needed.** The branch is already on `origin`; pass `--head <branch-name>` to `gh pr create` (15a) and leave the cwd where it is.
> - **Set `pr_kind = "r-only"` for step 17** (and `r_count = <R>`). Slack branches on `pr_kind`, not on the PR number — without it the message announces "fixes ready for review · 0 CVEs fixed".
>
> Everything else is unchanged: lead with the `<X>` detected → `<Y>` fixed headline (`Y` will be 0 — that is an honest result, not a failure), list the R findings with their evidence, and give the `<Z>` count. Also state the non-monotonic caveat: a `--no-cache` rebuild re-resolves unpinned deps and can introduce newly-disclosed CVEs, so promise a post-merge scan rather than exactly `−R`.

> **Notes-only PR (`Y = 0`, `R = 0`, but the run learned a durable lesson) — use this variant.** The PR exists only to carry the `vulnerability_history.md` edit, so that a lesson — usually *an approach that was tried and does not work* — survives the session. Same substitutions as the R-only variant (pre-PR re-check applies, no Jira key, no branch-build verification line, no decision gate), plus:
> - **Claim nothing about the CVE count.** There is no fix and no R, so do not write that merging clears anything. Merging still rebuilds and republishes `unstable` as a side effect of any non-release merge, which is harmless but is **not** this PR's purpose — say so in one line rather than letting a reader infer a win.
> - **Lead with the lesson, not the scan.** Title: `CVE scan notes - YYYY-MM-DD: <the lesson in a few words>`. Body: what was attempted, why it does not work, what a future run should do instead, and the `<X>` / `<Z>` counts as context only.
> - **One lesson per run is normal; zero is more normal.** If nothing passes the write test, there is no notes-only PR — do not manufacture one to show activity.
> - **No worktree needed** for the PR itself: the branch is already on `origin`, so pass `--head <branch-name>` to `gh pr create` (15a).
> - **Set `pr_kind = "notes-only"` for step 17.** Slack branches on that, not on the PR number — otherwise it announces "fixes ready for review · 0 CVEs fixed".
> - **Failed-fix sub-case** (the gate ran and rejected a fix, `R = 0`): a decision gate *did* run, so do not write "no decision gate". Say the gate rejected the fix, name the unmerged fix branch, and set `fix_branch` for step 17.
> - **Unit-test sub-case** (step 10 rejected the fix): no gate ran and no fix branch exists. Say the step-10 unit tests rejected the fix, leave `fix_branch` unset, and set `unit_test_reject = True` for step 17.

**15a — create the PR (must succeed on its own; do NOT put `--reviewer` here):** include the Jira key in the title so Jira ↔ GitHub link automatically.
```bash
# gh if available; otherwise POST to the GitHub API with $GITHUB_TOKEN
gh pr create --repo Blazemeter/taurus --base master --head <branch-name> \
  --title "<MOB-XXXXX>: CVE fixes - $(date +%Y-%m-%d)" --body-file <body.md>
```
**`--head` is required, not optional.** Without it `gh` infers the branch from the current checkout, and this step runs in a later invocation (phase 2) that does **not** inherit phase 1's working directory — on the R-only and notes-only paths the cwd is the workspace on `master`, where the inference fails. With `--head` naming the branch already on `origin`, no worktree is needed here at all.
If `gh` is not on PATH, create via the GitHub API using `$GITHUB_TOKEN` (`POST /repos/Blazemeter/taurus/pulls`).

**15b — request GitHub Copilot's review (best-effort; must NEVER fail the run):**

**First check whether Copilot review is configured for this repo — skip 15b and step 16 if (and only if) it definitively is not.** Copilot has been removed from the org before without anyone updating this skill; don't assume it's there, and don't assume it's gone for good. Read-only check, capturing the exit code separately so a failed call is never read as "no rulesets":
```bash
gh api repos/Blazemeter/taurus/rulesets \
  --jq '[.[] | select(.target=="branch")] | .[].id' > /tmp/copilot-ruleset-ids.txt 2>/tmp/copilot-ruleset-err.txt
RULESET_LIST_STATUS=$?
if [ "$RULESET_LIST_STATUS" -eq 0 ]; then
  xargs -I{} gh api "repos/Blazemeter/taurus/rulesets/{}" \
    --jq 'select(.rules[]?.type=="copilot_code_review") | {id, enforcement}' \
    < /tmp/copilot-ruleset-ids.txt || RULESET_LIST_STATUS=$?   # a failed per-ruleset read is "can't tell", not "absent"
fi
echo "list_status=$RULESET_LIST_STATUS"
# second signal: a manual REST request works whenever Copilot is licensed, ruleset or not.
# Count Copilot reviews submitted in the LAST 14 DAYS on recent PRs (older ones prove nothing:
# the last one before Copilot was removed was 2026-09-23, PR #2030).
SINCE=$(python3 -c "import datetime as d; print((d.datetime.now(d.timezone.utc)-d.timedelta(days=14)).strftime('%Y-%m-%dT%H:%M:%SZ'))")
gh api "repos/Blazemeter/taurus/pulls?state=all&sort=updated&direction=desc&per_page=20" --jq '.[].number' \
  | xargs -I{} gh api "repos/Blazemeter/taurus/pulls/{}/reviews" \
      --jq "[.[] | select(.user.login==\"copilot-pull-request-reviewer[bot]\" and .submitted_at >= \"$SINCE\")] | length" 2>/dev/null \
  | awk '{s+=$1} END {print "recent_copilot_reviews=" s+0}'
```
- **`list_status=0` and a rule with `enforcement: "active"`, or `recent_copilot_reviews` > 0** → request the review below and run step 16. (A ruleset can read `active` while Copilot is unlicensed org-wide; step 16's bounded poll is the real test.)
- **`list_status=0`, no active `copilot_code_review` rule, AND `recent_copilot_reviews=0`** → Copilot is not configured: skip the request and step 16, and note "Copilot review skipped — not configured for this repo (ruleset absent/disabled)" in the summary. As of 2026-10-21 taurus has no rulesets at all, so this is the expected outcome today. If Copilot is reintroduced, either an active ruleset or a Copilot review on a recent PR (someone requested it by hand) turns the request back on — so a licence-only return is still picked up once Copilot reviews any PR.
- **`list_status` non-zero** (auth, rate limit, network, or a token without repo-administration read) → "can't tell", not "not configured": request the review and run step 16 anyway, and note "Copilot config check inconclusive (<status>) — requested anyway".

> ⚠️ **Call the REST endpoint directly — do not call `gh pr edit --add-reviewer @copilot` at all.** It routes through GraphQL, which is a confirmed, known no-op for bot logins (Copilot is a bot, not a user): it returns **exit 0 while silently attaching nothing** (verified directly on a real PR — twice). Since it never reports failure, there's no way to gate the REST call on its result — and keeping it as an earlier statement in the same script is actively worse than useless: if the shell has `set -e` (or any other exit-on-error behavior) active and that call happens to genuinely fail for an unrelated reason (auth blip, rate limit), it aborts the script before the REST call below ever runs. It buys nothing (REST is the confirmed-working path for bot reviewers) and risks everything. Skip it:
```bash
# so the maintainer doesn't have to click "Request review" on the site.
# Any failure here is fine — the PR from 15a already exists.
if ! command -v gh >/dev/null 2>&1; then
  echo "gh not installed — skipping Copilot reviewer request (PR already created; request it manually if wanted)"
else
  gh api repos/Blazemeter/taurus/pulls/<number>/requested_reviewers \
       -f 'reviewers[]=copilot-pull-request-reviewer[bot]' 2>/dev/null \
    || echo "Copilot reviewer request failed outright (needs gh >= 2.88.0) — PR created regardless; request it manually if wanted"
fi
```
Keeping 15b separate is deliberate: a bad `--reviewer` on `gh pr create` can fail the *whole* create call and leave no PR. By creating first and requesting Copilot after, the PR is guaranteed and the Copilot request is a harmless add-on. (This is GitHub Copilot's own PR review — separate from and in addition to the step-12 local pre-push review.) Never block or error the run because Copilot couldn't be added.

> ⚠️ **Do not verify attachment immediately either — that's a second, separate trap.** Even the REST call above can return `201 Created` while `requested_reviewers` still reads empty moments later (verified directly), because Copilot's actual review can take a long time to start (observed: ~2h from request to a submitted review, on a sibling repo's PR) — not the ~5 minutes step 16a budgets for. An empty `requested_reviewers`/no-review-yet check right after 15b proves nothing either way; step 16a's own bounded poll (and its cap-elapsed handling) is the only place that's allowed to conclude anything about whether Copilot reviewed.

PR body should include (apply the step-5 reporting rule — **lead with fixable-detected/fixed, not the raw total**):
- **Write the terms, never the letters — in every variant.** `X`, `Y`, `R` and `Z` are this skill's shorthand and a PR reader does not know them. Write the number with what it stands for: "fixable in taurus", "fixed", "rebuild-clearable", "not actionable in this repo" (and "fixable but did not land" for `X − Y`). Never `R = 26`, `X − Y`, or a table keyed by the letters; the `<X>`/`<Y>`/`<R>`/`<Z>` below are placeholders for the numbers.
- **Jira:** `<MOB-XXXXX>` (the ticket created above).
- **Headline first — Fixable in taurus, this run: `<X>` detected → `<Y>` fixed.** Distinct CVEs; count only this repo's own `Dockerfile` / `requirements.txt` / `bzt/**/*.py` fixes confirmed gone in the branch scan. This is the opening line — do **not** open with the raw total or any JMeter/Gatling count. If `Y < X`, list which didn't land, each with its reason label (step 5's vocabulary). Add `**Rebuild-clearable: <R>**` when `R > 0`, noting these need no code change and clear on the next master build (a labeled subset of the "fixable but did not land" findings, never an extra count).
- Table of the fixed CVEs: CVE ID, severity, package, old version → new version.
- Note: "Verified against the `taurus-branch-builder` image scan (build #<BUILD>) before opening — integration passed."
- Local code-review outcome (from step 12): which review comments were applied vs kept, and why.
- **Not actionable in this repo — one categorized COUNT only (never per-CVE):** `<Z>` = monitor-only JMeter/Gatling bundled jars (incl. criticals), k6 binary internals, JDK-later-major-only, distro pip, no-released-patch (open/needed/deferred), Ubuntu ESM, .NET SDK rows with no servicing fix (manual). State this run's criticals explicitly and computed (e.g. "all N criticals are monitor-only JMeter/Gatling" — verify each run, don't assume).
- If you show the raw baseline→branch totals at all, put them in a single parenthetical **with at least crit/high** — never as the headline. (X/Y are distinct CVEs; the raw total counts per-occurrence, so it won't sum arithmetically with X — context, not a checksum.)
- Note: "The following CVEs require manual intervention (see below)."

### 16. Wait for and triage Copilot's review (one round only)

Skip this step if 15b's config check found Copilot not configured. Otherwise, after 15b, **wait for Copilot to finish reviewing, then triage its comments** — but do this exactly **once**. This is best-effort: if Copilot never runs, don't block.

**[16a] Detect completion (bounded poll, max ~5 min).** If `gh` is not on PATH, **skip step 16 entirely** (note it in the summary) — don't burn the poll. Otherwise poll until Copilot posts its review — a review by `copilot-pull-request-reviewer[bot]` with a non-null `submitted_at` is the signal (Copilot also drops out of `requested_reviewers` when done, but the submitted review is sufficient). **Per the polling-safety section above: each check below is its own Bash tool call, not a shell loop** — run the check, and if not finished, make a fresh Bash call for `sleep 15` (or just re-check after the round-trip latency), then check again; repeat up to ~20 times before giving up:
```bash
PR=<number>
gh api repos/Blazemeter/taurus/pulls/$PR/reviews \
  --jq '[.[] | select(.user.login=="copilot-pull-request-reviewer[bot]" and .submitted_at!=null)] | length'
```
If the cap elapses with no Copilot review, note "Copilot review did not complete in time" and go to step 17 — do not block.

**[16b] Triage the comments.** Read Copilot's inline comments (`gh api repos/Blazemeter/taurus/pulls/$PR/comments`) and the review body. Triage each with the **same judgment as step 12** (accept if it improves correctness/robustness/convention; keep-as-is if it conflicts with the classification rules — e.g. never patch a JMeter/Gatling-bundled, ESM, or scanner-appeasement finding). Justify each call.

**[16c] Apply accepted changes — then STOP (do not re-request Copilot).** If you accept any comments, first **re-add the worktree on the fix branch if it was removed at step 13** (`git worktree add .worktrees/<branch-name> <branch-name>`), apply them to the `Dockerfile` / `requirements.txt` / `bzt/**/*.py`, **`git add` the changed files**, and **commit + push one follow-up commit** on the same branch. **This is a single round: after this push, do NOT request Copilot again and do NOT wait for another Copilot review** — even though the push may auto-trigger one. Leave any resulting new Copilot review for the human reviewer; record in the summary which comments were applied and which were kept.

> ⚠️ **Prisma-specific: re-verify a material Dockerfile change.** Copilot's comments are usually robustness nits (e.g. a `.gem*` glob vs an exact `.gem`, an exact-apt-pin brittleness, a `|| true` scope) that do **not** change which CVEs the image clears — a single push without re-scan is fine. But if an accepted Copilot fix **materially** changes the Dockerfile (a different package/version, a removed layer), the pushed image no longer matches the one verified at steps 14–15. In that case, re-trigger the branch build + re-scan (step 14) and re-confirm the decision gate (step 15) before considering the PR verified — the "verified before merge" guarantee is the whole point of this skill. **If that re-confirmed gate does NOT pass, do not leave the PR looking verified:** convert it to a draft (`gh pr ready <pr> --undo`) or post a blocking comment, stop, and report — restore it only once a passing re-scan exists, and update the PR body's build-number note to that new build. Record why the accepted change broke verification, per step 15's failed-fix route.

### Republishing to clear R findings (no code change) — RECOMMEND, never auto-run

> **Reference section, NOT a numbered step.** Despite sitting between steps 16 and 17, this is never "the next step" in the flow. Consult it whenever `R > 0` — which is reachable from **step 5** (the headline reports R), **step 6** (the no-auto-fixes branch), and **step 19** (the final summary). In a mixed run (some auto-fixable CVEs *and* `R > 0`) the numbered flow runs 7 → 16 and never lands here, so the R report itself is what must bring you back.

**The only job that publishes to Docker Hub is `taurus-community-master`.** Get this right — it cost a wasted 45-minute build once:

| Job | Pushes to | Can publish `blazemeter/taurus`? |
|---|---|---|
| `taurus-community-master` | Docker Hub, via the `dockerhub-access` credential — `docker image push --all-tags blazemeter/taurus`, tagging `unstable` + `master-<sha>-<date>` | **YES — the only one** |
| `taurus-branch-builder` | internal GCR only (`push_docker` = *"Push docker image to GCP?"*, `public_docker` = *"Push docker image to public **GCP**?"*) | **NO** — never touches Docker Hub |

There is **no promote/copy path**: no job takes an existing image and pushes it, and the master job hardcodes `docker build --no-cache`, so it always builds its own. A branch-builder image **cannot** be turned into a published one. Don't try.

**⚠️ Require explicit human approval before triggering it.** This is an outward-facing publish: it overwrites the public `unstable` tag, creates a new `master-<sha>-<date>` tag, notifies `#bm-taurus-dev` on Slack, and takes the length of a master build (live figures: `vulnerability_history.md`, "Measured job durations"). **State the side effects and wait for a clear yes** — do not infer approval from "I want the CVE gone" or "I want it published later". Triggering it unasked is a process violation, not a shortcut.

**Default recommendation: usually don't trigger the JOB.** Say *"this clears itself on the next merge to master"* and only advise forcing a republish via `taurus-community-master` when:
- a release or a taurus-cloud build is imminent and needs the fix now, or
- R contains something with real severity (a high/critical). A single CVSS-0 medium does **not** justify a public republish.

> **But "don't trigger the job" is NOT "do nothing" — open the PR, because the MERGE of that PR is the republish.** Every merge to master runs `taurus-community-master`, which rebuilds `--no-cache` and pushes `unstable`. So **any** PR that lands — including a docs-only `vulnerability_history.md` reconciliation PR with zero code changes — triggers the rebuild that clears every R finding, with no publish-job trigger, no approval gate and no Slack notification beyond the normal merge. That makes opening the PR the cheapest available route to the CVE reduction, not a side errand.
>
> **Your job ends at the PR — always a PR, never a direct push to `master`.** Do not merge it yourself and do not push to `master` under any circumstances (the branch is protected, and review is the point). A human reviews and merges; the rebuild follows from their merge. So the run's honest claim is *"merging this PR is expected to clear these `<R>` findings"* — never *"these are cleared"*.
>
> **The skill's purpose is to reduce the CVE count, not to produce diffs.** A run that classifies everything correctly and then stops at "no code changes needed" has *failed its purpose* while `R > 0`: the win was sitting there and went unclaimed. So when `R > 0`, **do not end the run at the report** — finish the `vulnerability_history.md` reconciliation, push, and open the PR as normal (step 15's create-PR step; skip the Jira ticket and the branch-build/decision gate, which only apply to code fixes there is something to verify). State plainly in the PR body that merging it republishes `unstable` and is expected to clear the `<R>` listed findings. Do not ask whether to open it — that is the run's deliverable.
>
> Two honest caveats to state, which do **not** change the action: a `--no-cache` rebuild re-resolves every unpinned dependency, so it is **not monotonic** — it can also pick up newly-disclosed CVEs (verify with a fresh `prisma-cloud-ondemand-scan` afterwards rather than asserting `-R`); and if a release commit lands on master before Jenkins checks out the merge, that build is of the tagged commit and does **not** rebuild `unstable`, so R clears only on the next non-release merge.
>
> **If there is nothing to commit at all** — no code fix, and the `vulnerability_history.md` reconciliation (step 15, "Before creating the PR") found no lesson or removal condition worth recording — the branch would otherwise be identical to `master`, and `gh pr create` has nothing to diff. Create an empty commit instead (`git commit --allow-empty -m "Republish to clear rebuild-clearable CVEs"`) so the PR can exist; its only purpose is to be merged, not to carry a real change. Put no count and no package list in that message: step 15's pre-PR re-check runs after this push and can change both, and a pushed commit is never amended, so the PR body carries the numbers (build #14's stale "22 findings" message reached master).

If approved:
```bash
curl -s -o /dev/null -D - -X POST -u "$JENKINS_USERNAME:$JENKINS_TOKEN" \
  "https://blazect-jenkins.blazemeter.com/job/taurus-community-master/buildWithParameters?PERFORM_PRISMA_SCAN=true"
```
`PERFORM_PRISMA_SCAN=true` is already the job's default; pass it explicitly anyway so the run is recorded in the Prisma Cloud console — but do **not** plan to verify from it (see below).

Then follow the same pattern as every other trigger in this skill: capture the `Location:` header → poll the queue item for `executable.number` → poll `.../taurus-community-master/<BUILD>/api/json?tree=building,result` every 30 s. Expect a full master build (live figures: `vulnerability_history.md`, "Measured job durations") (`--no-cache` rebuild + scan + integration). **If the build ends `FAILURE`, nothing was published** — say so plainly and do NOT claim R cleared; give the console URL.
**🚫 Never publish in a non-interactive run.** If the run is headless/cron (no human who can approve), do **not** trigger this job under any circumstance — report R and stop. The approval gate above assumes someone is present to say yes.

**Check for a release tag first — on a release commit a republish does NOT clear R.** `Jenkinsfile` sets:
```groovy
extraImageTag = isRelease ? "${imageName}:${tagName} -t ${imageTag} -t ${imageName}:latest"
                          : "${imageName}:unstable -t ${imageTag}"
```
So when `isRelease` is true, **`unstable` is never built or pushed** — the very tag the scan targets is untouched, R does not clear, *and* the job additionally uploads to PyPI, moves `:latest`, and deploys the website. If the tag is non-empty: **do not recommend a republish; wait for the next non-release merge.** Check against the remote, not a possibly-stale local checkout:
```bash
git fetch --tags && git tag --points-at origin/master   # empty => isRelease=false => safe
```

Safety property worth knowing: integration tests run **before** the push (stage 5 vs stage 7), so a broken build publishes nothing.

**A rebuild is NOT monotonic — verify, never assume.** `--no-cache` re-resolves every unpinned dependency, so it can also *add* findings (newly-disclosed CVEs, or a newer tool version carrying its own). R is a prediction; confirm it against the republished image.

**Verify with `prisma-cloud-ondemand-scan`, not the master job's own scan.** The master job's Prisma stage (`prismaCloudScanImage`) uploads to the Prisma Cloud console (`https://us-west1.cloud.twistlock.com/us-4-161024623` → Monitor → Vulnerabilities → Images → CI) but prints **no table** and **archives no JSON**, so its output can't be diffed. Re-run the on-demand scan on `unstable` to get a `taurus.csv` and diff it against the baseline.
- **Never compare counts across extraction methods.** The plugin's `Found N vulnerabilities` aggregate, a twistcli `--details` table parse, and `taurus.csv` rows do not count identically — a cross-method "+1" is an artifact, not a finding. Compare CSV to CSV.
- When diffing, **key on `(CVE ID, package, version)` and ignore `Path` for temp-extracted jars** — `jmeter-plugins-manager` unpacks to `/tmp/…jar<random>.jar`, so its path changes every build and a naive path-inclusive diff reports the same CVE as both "gone" and "new".
- *DevOps improvement worth requesting:* one line in the master job's Prisma stage — `archiveArtifacts artifacts: 'prisma-cloud-scan-results.json'` — would make every master build a diffable baseline and remove the need for a separate on-demand scan. (Caveat for consumers: twistcli's JSON has no `Path`; recover it by joining `(packageName, packageVersion)` to `results[0].entityInfo.packages[].pkgs[]`.)

### 17. Post the "ready for review" notification to Slack (best-effort; must NEVER fail the run)

> **Before posting: the step-15 re-check must already have run.** This is the first place `X`/`Y`/`R`/`Z` leave the session, and it is reached on every path including the ones that create no PR. The re-check belongs to the invocation that holds `JENKINS_USERNAME`/`JENKINS_TOKEN` (phase 2) — its category-4 gate cannot run without them. If you are here and it demonstrably has not run, and you have no Jenkins credentials, say so in this message and carry that caveat into steps 18 and 19 — those are where the per-category counts actually appear, so that is where an unverified count must be labelled. Never publish a count this run could not verify.

After step 16 — the PR exists (or the run confirmed there was nothing to fix), Copilot's single triage round is done (or timed out, or skipped because Copilot isn't configured), and any accepted follow-up is pushed — post **one** summary to the team Slack channel. **Best-effort, exactly like the Copilot request (15b): it must never fail, block, or error the run.**

**Jenkins build link.** `BUILD_URL`/`BUILD_NUMBER`/`JOB_NAME` are standard Jenkins env vars, present for any Jenkins-triggered run (the scheduled cron trigger or someone clicking "Build Now") and absent for a bare local/interactive run — this is the only signal used to tell the two apart. When `BUILD_URL` is set, prepend one line at the very top of the message: `:jenkins: <BUILD_URL|JOB_NAME #BUILD_NUMBER>`. Omit it entirely when unset.

- **No PR was created at all** (there was nothing to fix, no R, and no lesson — a gate failure normally *does* produce a PR now, see the failed-fix route at step 15). On a Jenkins-triggered run (`BUILD_URL` set), post anyway — just the build-link line plus a short one-line confirmation that nothing needed fixing this run (or `no_pr_note` when set: a hung or failed scan, a Ruby runtime patch awaiting a human), so a scheduled run is provably not silent. Outside Jenkins (`BUILD_URL` unset), skip the post entirely instead — a developer who ran this themselves doesn't need a "nothing to do" ping.
- **`SLACK_BOT_TOKEN` or `SLACK_SPARTA_CHANNEL_ID` is unset.** Do not fail, do not prompt for them. Build the message exactly as you would have sent it, then **print it instead of posting**, repeat it in your reply (tool output does not reach the Jenkins console) and say so in the summary — a human reading the run's own output can still see what would have been reported.
- **A PR exists but fixed nothing** (the **R-only** and **notes-only** variants, and the failed-fix route). Do **not** use the "ready for review" header — it would announce `0 CVEs fixed` as a result. Post the build line plus one line naming the PR and what it actually is: for R-only, that merging it republishes `unstable` and is expected to clear `<R>` findings; for notes-only, that it records a lesson and fixes nothing. When `unit_test_reject` is set, say a fix was attempted and failed the unit tests (either variant). The branch below keys on `pr_kind`, **not** on `pr_num`.
- **Content, when there is a fix PR** = only the CVEs that landed (the ✅ "Fixed" set, `Y`). No pendings, no not-landed, no out-of-scope, no notes — just the fixed list.

**Message format (locked).** Jenkins build line (if any) + header line + fixed CVEs grouped by package, each package's CVEs listed vertically. `unfurl_links:false`. The count is **computed** from the fixed list (`= Y`), never hand-typed. Build/send in Python (avoids shell-quoting pain), reading credentials and the Jenkins signal from the environment:

```python
import json, os, subprocess

token   = os.environ.get("SLACK_BOT_TOKEN")
channel = os.environ.get("SLACK_SPARTA_CHANNEL_ID")

def esc(s):  # escape Slack mrkdwn metachars in dynamic text — NOT the <url|text> links we build
    return str(s).replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")

# BUILD_URL/BUILD_NUMBER/JOB_NAME are standard Jenkins env vars, present for any
# Jenkins-triggered run and absent for a bare local run - the only signal used
# to tell the two apart.
build_url = os.environ.get("BUILD_URL")
job_name = os.environ.get("JOB_NAME", "job")
build_number = os.environ.get("BUILD_NUMBER", "?")
build_line = (f":jenkins: <{build_url}|{esc(job_name)} #{build_number}>") if build_url else None
build_text = f"{job_name} #{build_number} ({build_url})" if build_url else None

pr_num = <PR number>             # None if no PR was created
pr_kind = "fix"                  # "fix" | "r-only" | "notes-only" - which step-15 variant this PR is
r_count = 0                      # <R>, only used by the r-only message
fix_branch = None                # failed-fix route only: the pushed-but-UNMERGED fix branch
unit_test_reject = False         # notes-only PR recording a fix the step-10 unit tests rejected
no_pr_note = None                # no PR, for a reason other than "nothing to fix" (hung scan, Ruby-only runtime patch)
pr_url = f"https://github.com/Blazemeter/taurus/pull/{pr_num}" if pr_num else None
jira   = "<MOB-XXXXX>"            # None / "" if no Jira ticket was created (headless/cron)

# The CVEs fixed (Y); on a gate failure, the attempted fixes. (package, "old → new", [CVE, ...])
groups = [
    # ("perl", "5.38.2-3.2ubuntu0.2 → 5.38.2-3.2ubuntu0.3", ["CVE-2026-8376", "CVE-2026-42496"]),
]
total = sum(len(c) for _, _, c in groups)   # computed — must equal Y

# pr_num and pr_kind (not groups) decide which message this is. A run can have
# groups populated (fixes were attempted) and still have no PR, when the
# decision gate at step 15 did not pass - that is a "no PR" case, just worded
# differently from "nothing to fix at all". A run can equally have a PR that
# fixed nothing (r-only, notes-only), which is why the second branch keys on
# pr_kind: announcing those as "fixes ready for review" would be false.
if not pr_num:
    if not build_line:
        print("Slack notification skipped (no PR was created, not a Jenkins run)")
        raise SystemExit
    note = no_pr_note or ("Fixes were attempted but the branch scan did not confirm the fixes - no PR created."
            if groups else "No CVE fixes to report this run.")
    blocks = [{"type": "section", "text": {"type": "mrkdwn", "text": build_line + "\n" + note}}]
    fallback = f"Prisma CVE scan completed - {note} - {build_text}"
elif pr_kind != "fix":
    # A PR exists but landed no fix. Never the "ready for review" header - it would
    # read as a result. Say what the PR is for instead.
    if pr_kind == "r-only":
        note = (f"A fix was attempted and failed the unit tests; this PR records why, and clears {r_count} rebuild-clearable finding(s) on merge."
                if unit_test_reject else
                f"Republish PR to clear {r_count} rebuild-clearable finding(s) - no code fix in it.")
    else:
        note = ("A fix was attempted and failed the unit tests; this PR records why. No CVEs fixed."
                if unit_test_reject else
                "Notes-only PR - records a lesson in vulnerability_history.md. No CVEs fixed, nothing cleared.")
    # Failed-fix route: fixes WERE attempted and the branch scan rejected them. That is the
    # most important thing this message can say, and the unmerged branch must be named -
    # nothing else in the channel reveals it exists.
    if fix_branch:
        note = (f"Fixes were attempted and the branch scan did not confirm the fixes. "
                f"Branch `{esc(fix_branch)}` is pushed and UNMERGED; this PR carries the lesson only"
                + (f", and clears {r_count} rebuild-clearable finding(s) on merge." if r_count else "."))
    lines = [build_line] if build_line else []
    lines.append(f":memo: <{pr_url}|taurus #{pr_num}> - {note}")
    blocks = [{"type": "section", "text": {"type": "mrkdwn", "text": "\n".join(lines)}}]
    fallback = f"Prisma CVE scan - taurus #{pr_num} - {note}"
    if build_text:
        fallback += f" - {build_text}"
else:
    lines = [build_line] if build_line else []
    jira_seg = (f" · <https://perforce.atlassian.net/browse/{jira}|{jira}>"
                if jira and jira != "<MOB-XXXXX>" else "")
    lines.append(f":hammer_and_wrench: *Prisma CVE fixes ready for review* — "
                 f"<{pr_url}|taurus #{pr_num}> · {total} CVEs fixed{jira_seg}")
    for pkg, bump, cves in groups:
        lines.append(f"• *{esc(pkg)}* {esc(bump)}")   # esc() so pip constraints like <13.0.0 don't break mrkdwn
        for c in cves:
            lines.append(f"        ◦ {esc(c)}")
    blocks = [{"type": "section", "text": {"type": "mrkdwn", "text": "\n".join(lines)}}]
    fallback = f"Prisma CVE fixes ready for review — taurus #{pr_num} · {total} CVEs fixed"
    if build_text:
        fallback += f" - {build_text}"

payload = {"channel": channel, "unfurl_links": False, "text": fallback, "blocks": blocks}

if not (token and channel):
    print("Slack not configured (SLACK_BOT_TOKEN / SLACK_SPARTA_CHANNEL_ID not set) - message that would have been sent:")
    print(json.dumps(payload, indent=2))
else:
    try:
        r = subprocess.run(
            ["curl","-s","-X","POST","https://slack.com/api/chat.postMessage",
             "-H", f"Authorization: Bearer {token}",
             "-H", "Content-type: application/json; charset=utf-8",
             "--data", json.dumps(payload)],
            capture_output=True, text=True, timeout=30)
        resp = json.loads(r.stdout or "{}")
        print("Slack notification posted" if resp.get("ok")
              else f"Slack notification failed: {resp.get('error')} (continuing)")
    except Exception as e:
        print(f"Slack notification errored: {e} (continuing)")
```

Non-fatal errors to note but never block on: `not_in_channel` (invite the bot to the channel), `channel_not_found` (wrong id), `invalid_auth` (bad/rotated token). Record the outcome (posted / printed-not-configured / skipped / failed) in the final summary; the PR (if any) stands regardless.

> **Format is intentionally minimal and shared.** The same bot ("Sparta Scan") and the same format are reused by the taurus-cloud skills (`prisma-taurus-cloud` and `mend-taurus-cloud`, with a `Mend` tag instead of `Prisma`) and by `blazect-asset-catalog`'s `all-vulnerabilities` skill (link text `<repo> #<PR>` per repo). Keep the header/emoji/grouping identical so the channel reads consistently — only the scan-type tag and repo name differ.

### 18. Report manual intervention and out-of-scope items

> **Use the counts the step-15 re-check produced — do not recompute them here.** Build #7 found its miscount while compiling the list below (6 .NET SDK CVEs it had called "not actionable" were fixed by SDK 8.0.426) and could not fix the PR body from this phase. The re-check now runs earlier, in the invocation that still has credentials; this step consumes its output.

First, list the JMeter/Gatling findings that are intentionally **not** fixed:

```
═══════════════════════════════════════════════
ℹ  JMETER / GATLING — NOT FIXED (out of scope)
═══════════════════════════════════════════════
These live in the bundled JMeter/Gatling distributions and are not remediated by this skill
(no jar repinning, no JMeter/Gatling version bump). Listed for awareness only.

<count> findings — <N critical, M high, ...>
<one line per CVE: CVE-ID | severity | package version | path>
```

Then the manual section:

```
═══════════════════════════════════════════════
⚠  MANUAL INTERVENTION REQUIRED
═══════════════════════════════════════════════
The following CVEs cannot be auto-fixed and require manual changes to the Dockerfile.
They have NOT been included in the PR above.

<for each manual CVE>
CVE: <CVE-ID> | Severity: <severity> | CVSS: <score>
Package: <package> <version>
Path: <path>
Why manual: <Z label from step 5, e.g. dotnet-no-servicing> — <detail, e.g. "dotnet-format bundles Pkcs 8.0.1; no .NET 8.0 servicing release fixes it">
What to do: <specific instruction — see below>
```

**For `/usr/share/dotnet/sdk/` findings** (only those no servicing SDK fixes — the rest were bumped in this run, category 3):
> The flagged version is either one the SDK genuinely ships in a component Microsoft hasn't serviced (e.g. `dotnet-format`), or a string an existing `.deps.json` `sed` wrote. Fix options:
> 1. Bump the .NET SDK when a servicing release fixes it (re-check each run)
> 2. Add a Prisma Cloud suppression for this CVE ID — **preferred** whenever the binary is not actually vulnerable
> 3. **Last resort only:** a `sed` command in the Dockerfile patching the version string in that file. The existing `sed` pattern is a *cautionary* reference, not a model — it makes the scanner report something untrue about the image (`vulnerability_history.md`, "When the scanner flags something that looks like a version string issue").

**For `/var/lib/dpkg/` findings — only the rare true appeasement case:**
> First confirm this really is appeasement. **Almost every `/var/lib/dpkg/status` finding is an ordinary OS/apt package** and belongs in category 3 + the category-4 gate, not here (see category 2). Only route a finding to this section when the installed binary is genuinely not vulnerable and the scanner is misreading a version string.

> The scanner flags a package version string in dpkg's status database. Fix options, **in preference order**:
> 1. Update the actual package to the flagged version if it's available in the Ubuntu repositories (this is the real fix — and if it's available, the finding was never appeasement; send it back to category 3)
> 2. Add a Prisma Cloud suppression with documented justification — **preferred** whenever the installed binary is genuinely not vulnerable
> 3. **Last resort only:** a `sed` command in the Dockerfile patching `/var/lib/dpkg/status`. The existing Firefox patch (the Dockerfile's "replace firefox version to make security scanners happy" step) is a *cautionary* reference, not a model — `vulnerability_history.md`, "When the scanner flags something that looks like a version string issue" explains why it should not have been done, since it makes the scanner report something untrue about the image. Do not add a new one without a recorded reason.

### 19. Final summary

End with a complete status summary:

```
═══════════════════════════════════════════════
SUMMARY
═══════════════════════════════════════════════
Fixable in taurus (this run): <X> detected → <Y> fixed
  [distinct CVEs; this repo's own Dockerfile/requirements/bzt fixes, verified gone in branch scan #<BUILD>]
Rebuild-clearable: <R>  [omit when 0 — no code change; clears on the next master build.
  Labeled subset of X − Y, NOT an extra count. If a republish was approved and run, say so + the build #]
Branch image scan (taurus-branch-builder #<BUILD>): integration <pass/fail>
  [no-fix PR variants: "none — no code change to verify" instead of a build number]
Lesson recorded: <one line — the rule written into vulnerability_history.md, or "none this run">
Jira: <MOB-XXXXX> (Story, ai_assisted, In Progress, assigned to <runner>) <sprint set | sprint NEEDS manual assignment>  ·  PR #<number> <kind: fix | r-only | notes-only>
  [R-only and notes-only carry no Jira key — write "none — no code fix to track"]

✅ Fixed (in PR, old version gone in branch scan):
   - <CVE-ID>: <package> <old> → <new>
   - ...
   [changes made THIS run only. Findings that cleared with no change belong on the
    Rebuild-clearable line above, never here — the branch scan shows them gone either way.]

✗ Fixable but did NOT land (excluded from PR):
   - <CVE-ID>: <package> — <reason label from step 5's vocabulary, e.g. not-landed / major-jump /
     setuptools-pin / upstream-not-bundled / low-value / runtime-patched / pre-pr-recheck> — <one-line detail>
   - ...

⚠  Manual intervention required (NOT in PR):
   - <CVE-ID>: <package> — <Z label from step 5> — <one-line detail>
   - ...

ℹ  Not actionable in this repo — not auto-fixed this run (count only): <Z> — monitor-only
   JMeter/Gatling bundled jars (incl. criticals), k6 binary internals, JDK-later-major-only,
   distro pip, no-released-patch (open/needed/deferred), Ubuntu ESM,
   .NET SDK rows with no servicing fix (manual)
   (the ⚠ manual-intervention items above are the detail behind Z's manual
    portion — a subset of Z, NOT an additional count)
   criticals this run: <state it — e.g. "all N monitor-only JMeter/Gatling (Tika)"; do NOT assume>
   (raw scan, reconciliation only: baseline <a> → branch <b> [crit A→A', high B→B'])

Copilot review: <triaged N comments — M applied, K kept | did not complete in time | skipped (no gh) |
                 skipped — not configured for this repo | config check inconclusive — requested anyway>
Slack: <posted to #channel / printed - not configured / skipped (no fixes, not a Jenkins run) / failed: <error>>  (step 17; never blocks)

Next steps:
1. Review and merge PR #<number> (fixed versions verified gone in branch scan #<BUILD>; total change: <a> → <b>)
   [R-only: "merging republishes unstable, which is expected to clear the <R> findings above"]
   [notes-only: "merging records the lesson; it fixes nothing and clears nothing" — never a verification claim]
2. After merge, Jenkins builds a new blazemeter/taurus:unstable from master
3. Re-run /prisma-taurus to confirm the fixes are reflected in the unstable scan
4. Address manual-intervention items and any fixable ones that didn't land
```

If the decision gate in step 15 did NOT pass, end instead with: the comparison, which fixes failed to land and why, the pushed branch name and build number, and that **no fix PR was created** — hand it to the user to decide. If the run also recorded the failure as a lesson (step 15's failed-fix route), name the notes-only or R-only PR and say plainly that it carries the lesson (plus, for R-only, that merging clears the `<R>` findings) and fixes nothing, and does **not** supersede the unmerged fix branch.

## Researching a CVE

For each vulnerability, look up sources in this order:

1. **NVD** — `https://nvd.nist.gov/vuln/detail/<CVE-ID>`
2. **GitHub Advisory Database** — `https://github.com/advisories?query=<CVE-ID>`
3. **OSV** — `https://osv.dev/vulnerability/<CVE-ID>`
4. **Snyk** — `https://security.snyk.io/vuln/<CVE-ID>`
5. **Vendor advisory** — follow the reference link from NVD

## Reference

| What | URL |
|---|---|
| On-demand scan job (baseline scan of `unstable`) | `https://blazect-jenkins.blazemeter.com/job/prisma-cloud-ondemand-scan/` |
| All builds + params | `.../api/json?tree=builds[number,timestamp,result,building,actions[parameters[name,value]]]` |
| Taurus artifact (CSV) | `.../prisma-cloud-ondemand-scan/<BUILD>/artifact/taurus.csv` |
| Build console | `.../prisma-cloud-ondemand-scan/<BUILD>/console` |
| **Branch builder (build+integration+scan a branch)** | `https://blazect-jenkins.blazemeter.com/job/taurus-branch-builder/` |
| Branch builder trigger | `.../taurus-branch-builder/buildWithParameters?branch_name=<b>&run_integration=true&push_docker=true&public_docker=false&publish_internal_python=false&PERFORM_PRISMA_SCAN=true` |
| Branch builder console (twistcli scan table) | `.../taurus-branch-builder/<BUILD>/console` |
| Branch image (internal GCR) | `us.gcr.io/verdant-bulwark-278/taurus:<branch, lowercased>-<build>` |
| Queue item | `https://blazect-jenkins.blazemeter.com/queue/item/<ID>/api/json` |
| **Publish job (ONLY Docker Hub publisher)** | `https://blazect-jenkins.blazemeter.com/job/taurus-community-master/` |
| Publish trigger | **Not listed here on purpose** — publishing is gated. See "Republishing to clear R findings" for the trigger and its approval requirements |
| Prisma Cloud console (master job's scan lands here) | `https://us-west1.cloud.twistlock.com/us-4-161024623` → Monitor → Vulnerabilities → Images → CI |
| Docker Hub unstable tag | `https://hub.docker.com/v2/repositories/blazemeter/taurus/tags/unstable` |
| .NET 8.0 release metadata | `https://builds.dotnet.microsoft.com/dotnet/release-metadata/8.0/releases.json` |
| Vulnerability fix history | `vulnerability_history.md` (repo root, not `.claude/` — see the reconciliation step before the PR) — read before fixing any CVE; **takes priority over this file on conflict** |

## taurus-branch-builder parameters

| Param | Type | Use for CVE verification |
|---|---|---|
| `branch_name` | string | the pushed fix branch |
| `run_integration` | bool | `true` — verify the fixes don't break runtime |
| `push_docker` | bool | `true` — internal GCR; required so twistcli can scan the image |
| `public_docker` | bool | `false` — never publish a branch image publicly |
| `publish_internal_python` | bool | `false` |
| `PERFORM_PRISMA_SCAN` | bool | `true` — scan the built image, results printed in the console |
