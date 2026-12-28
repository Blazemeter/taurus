# prisma_graph

The `prisma-taurus` CVE workflow rebuilt as a LangGraph application. It is being built
next to the `prisma-taurus` skill (`.claude/skills/prisma-taurus/`), which stays the
production path until this graph has been verified against it.

## Design rules

- **Model-neutral.** Every LLM call goes through `prisma_graph/llm.py`, which uses
  LangChain's `init_chat_model`. Models are set per node in `config.yaml` as
  `provider:model`. Nodes never import a vendor SDK (a test enforces this).
- **Harness-neutral.** It's a plain Python CLI. It doesn't depend on Claude Code,
  skills or MCP servers.
- **Dry-run by default.** Every outward-facing action (Jenkins trigger, push, PR,
  Jira, Slack) goes through `guard.py`. `--live` turns dry-run off, and `--allow <action>`
  lets one kind of write through. Publishing (`taurus-community-master`) can never be
  pre-allowed. It needs a human approval at run time.
- **Secrets stay out of state.** Credentials come from the environment, live in `Deps`,
  and are never checkpointed or printed.
- **No `docker` CLI needed.** Image digests come from the registry's HTTP API
  (`registry-1.docker.io`), the same values `docker manifest inspect -v` returns, never
  through a pull mirror.
- **Outside the product.** It isn't part of the `bzt` wheel (`setup.py` lists packages
  explicitly), it's excluded from the Docker build context (`.dockerignore`), and it
  isn't measured by codecov (`--source=bzt`).

## Rules and lessons

Classification rules and the run's flow are code (`classify.py`, `graph.py`); a broken step
is a code change in a PR. `prisma_graph/lessons_learned.md` holds fix reasoning (what was
tried, why it fails, what to do instead, when a deferral lifts) and rebuild reasoning (when a
rebuild does not clear a finding, and why). It is binding for the steps that use a model:
they must not repeat an approach it records as not working, nor call a finding
rebuild-clearable against an entry there. It replaces the skill's `vulnerability_history.md` (left untouched until the
skill is retired).

Model steps: `judge_rebuild` (rebuild-clearable, needs a fix or inconclusive, per package, from the
evidence steps' facts and the lessons; checked in code), `plan_fixes` (apply or defer, per package, from every CVE's own fixed versions; every answer is checked in code, and a target must reach the fix of each CVE in the package; packages whose fixes are the same edit, e.g. one override for two copies, become one plan entry that covers every copy; it flags a lesson whose stated facts the evidence contradicts, for `write_lesson`), `review_fix` /
`triage_review` (independent review with read-only tools, then change / keep), and
`edit_fix` (the edit agent for .NET / Ruby / JarTool recipes: read files, replace text in the
one allowed file, GET allowlisted hosts; no shell). All run on any model with structured
output / tool calling; the packaged config sends no `temperature` (claude-opus-5-5 rejects it).
Tests never reach a real model: an unscripted model call fails the test.
The report ends with the run's model use: calls, input / cache / output tokens and cost per model step, from each call's reported usage and the `prices` in `config.yaml` (a model without a price shows tokens only).

Fixing runs in a worktree under `.worktrees/` (gitignored) on a local `CVE-fixes_YYYY-MM-DD`
branch and ends with a local commit; nothing is pushed in this phase. Notes for running it:
- `fixes.test_command` / `coverage_command` call `python3` from PATH: it must be the Python
  that has taurus's requirements (on Jenkins, the agent's), not `prisma_graph/.venv`.
- A red test run rejects a fix only for tests that fail with the fix and pass on the base
  (SKILL.md step 10: "not a pre-existing flake"): the suite is run again on the base, in the same
  environment, and failures both share are reported as a caveat. A run that does not finish
  (no `Ran N tests` line), on either side, or a red run with no readable failing test, rejects the
  fix. The base is the branch's fork point, not today's base. A red run costs a second suite run
  (each up to `fixes.test_timeout_s`).
- Like the skill, the worktree unit tests do not install the edited `requirements.txt`, the
  Dockerfile or the overrides: they prove the code still passes, not that a dependency fix
  landed. The branch build and re-scan (phase 6) prove that.
- `git commit` needs a git identity (`user.name` / `user.email`) on the machine.
- A fix that fails (an applier refuses, the edit agent blocks, a result check or the diff
  guard rejects it) is restored byte for byte; when nothing is applied the empty branch and
  worktree are removed.

## Use

```bash
python3 -m venv prisma_graph/.venv
prisma_graph/.venv/bin/pip install -r prisma_graph/requirements-dev.txt

prisma_graph/.venv/bin/python -m pytest prisma_graph/tests
prisma_graph/.venv/bin/python -m prisma_graph graph     # print the graph (Mermaid)
prisma_graph/.venv/bin/python -m prisma_graph run       # dry-run
```

Testing flags for `run` (they combine):

| Flag | Effect |
|---|---|
| *(none)* | Dry-run: every Jenkins trigger, push, PR, Jira and Slack action is blocked |
| `--allow <action>` | Let one kind of write through while staying in dry-run. Repeatable. Actions: `jenkins_trigger`, `git_push`, `pull_request`, `jira`, `slack` |
| `--live` | Turn dry-run off (publishing still needs a human approval) |
| `--stop-after <step>` | Pause after that step and print the step that would run next. If the run never reaches it, it runs to the end |
| `--scan <build#>` | Use that `prisma-cloud-ondemand-scan` build as the baseline. Skips the 24h and push-time checks; the freshness gate still runs |
| `--compare` | Comparison run next to the skill's: `CVE-fixes-graph_` branches, `[graph]` PR titles, draft PRs with the `DO NOT MERGE` label. If the draft fails, a normal PR titled `DO NOT MERGE - ...` is opened instead; a refused label is a caveat. In Jenkins: `COMPARE=true` |
| `--table` | Print the full per-finding table in the report (severity, then CVSS order) |
| `--model <provider:model>` | Override `default_model` (nodes with their own model in the config keep it) |
| `--state-file <path>` | Keep the run's checkpoints in a SQLite file (no credentials are stored) |
| `--resume` | Continue the run in `--state-file` from where it paused, in a new process |

`--stop-before <step>` pauses before a step instead (it runs on `--resume`, unless that
`--resume` lists every step the run is paused at: then it does nothing, as a Jenkins stage does
when an earlier stage already ended the run's work). Both can be repeated. `--only-at <step>`
makes a `--resume` refuse to run unless the run is paused at exactly that step (the notify
stage, which holds only the Slack token). Exit codes: 0 finished or paused, including a run that ended at a write the dry-run
guard blocked; 3 the run stopped, or its delivery failed, for another reported reason; 1 an
error; 2 bad arguments.

The run reads `Dockerfile`, `requirements.txt` and `bzt/modules/services.py` from the fix base
(`origin/master`, fetched first), not from the checkout: fixes are applied on the base, and the
checkout may be another branch.

The evidence steps read public services (npm registry, PyPI, OSV, GitHub, the Ubuntu CVE
feed, Launchpad, nodejs.org, NodeSource, dotnet release metadata), the master build log,
and run read-only local commands: `npx npm@<the image's npm major> install --package-lock-only
--ignore-scripts` in a temp dir (isolated npm cache and user config) and
`docker run --rm --pull=always ubuntu:24.04` (dpkg-query / `apt-get install -s`). Caches and
temp files live in `<system temp>/prisma-graph/`, never in the git tree; the Ubuntu feed cache
is scoped to the baseline scan, so every new run re-checks every CVE.

Dates follow SKILL.md category 4: a fix published after the image was pushed (the master
build's end) is rebuild-clearable; inside the build window it is inconclusive; before the
build it is not rebuild-clearable. That is the evidence steps' proposal: `judge_rebuild` (a
model reading `lessons_learned.md`) makes the decision per package, and the code keeps its
own verdict when the answer is missing, unknown or cites a lesson that is not in the file,
when it calls a row with missing evidence (a lookup failed or a fact is unknown, flagged by the
evidence steps) or a row whose fix was published inside the build window rebuild-clearable (the
window refusal holds even with a lesson), when it overrules "a rebuild does not fix it" without a
lesson, or when it turns an inconclusive row into a fix without a lesson
(the pre-PR re-check asks it again for the rows it promotes). An Ubuntu-archive row whose Prisma
Fix Status is not "fixed in" (needed, deferred, ...) is never rebuild-clearable and never a fix,
whatever the gate or the model says: the scanner has no fixed version, so it flags the row at
every version. When Ubuntu has released a fix for it, the report lists it for suppression once
the image runs the fix (it still runs the vulnerable version until the next rebuild).
The branch build is itself a rebuild, so its scan settles
every row left to the rebuild: gone means rebuild-clearable (never for a fix published inside
the build window, which stays inconclusive); still flagged at a newer version
means the scanner lags the distro (not-landed, a suppression candidate, never R); still flagged
at the same version is inconclusive, not proof either way, when its install step may come from a
cached layer (taurus-branch-builder reuses cached layers while master builds `--no-cache`): the
step is unknown, or the branch build console does not show that it ran (BuildKit `#N CACHED`,
classic ` ---> Using cache`, or not found). A step that ran, and an exact apt pin installs that
version on master too: there the same version is not-landed, a disproved conclusion for the
lesson step.

`jenkins_trigger` covers every Jenkins job the run triggers: the baseline scan and
`taurus-branch-builder`. The equivalent of telling the skill "don't push, don't create
Jira, don't post to Slack" (it still runs scans and builds) is:

```bash
prisma_graph/.venv/bin/python -m prisma_graph run --allow jenkins_trigger
```

A step that hits a blocked action stops the run with the reason, and the report still runs.

Run commands from the repository root. Credentials: `JENKINS_USERNAME`, `JENKINS_TOKEN`,
`GITHUB_TOKEN` (required). `SLACK_BOT_TOKEN` and `SLACK_SPARTA_CHANNEL_ID` are optional.

## Jenkins

`Jenkinsfile-vulnerability-graph` runs the graph as a shadow of `taurus-vulnerability-ai`
(the skill job), on the same agent. Each stage is one process (`prisma_graph/jenkins/run-stage.sh`)
continuing the same run through a state file:

| Stage | Credentials | Runs |
|---|---|---|
| fix | Jenkins, GitHub, model key | scan, evidence, fix, unit tests, review; never pushes |
| push | Jenkins, GitHub (fresh), model key | push and trigger the branch build; or the delivery of a run that ended early (nothing to fix, a rejected fix, a blocked push or trigger) |
| wait | Jenkins | wait for the `taurus-branch-builder` build |
| deliver | Jenkins, GitHub (fresh), model key | branch scan, decision gate, lesson, delivery |
| notify | Slack bot token | the Slack notification and the report |

Every stage before notify pauses before `notify_slack`, wherever the run's work ends; a later
stage that finds the run waiting there does nothing. So the Slack token is bound in one stage.

Every GitHub write happens in a stage that has just minted its token (a GitHub App token lasts
about an hour).

Job parameters: `ALLOW_WRITES` (comma-separated `jenkins_trigger`, `git_push`, `pull_request`, `slack`;
empty means all blocked), `MODEL` and `SCAN_BUILD`. Scheduled on Thursday 06:00, after the skill
job, so a dry run reuses that job's scan. Exit 3 marks the build UNSTABLE; any other failure fails it.
The run's output is archived as `prisma-graph-run.log`.

## Evals

`python -m prisma_graph.evals` runs every step that uses a model on fixed cases, through the real
node code (prompt, tools, code checks), and scores the result in code:

| Step | Cases |
|---|---|
| `plan_fixes` | the 9 package groups of scan #400, expected to get the labels skill run #14 gave them (7 major-jump, setuptools-pin, runtime-patched); 3 groups where the right answer is a fix (requirements pin, npm override, pip constraint); a glob group whose CVEs have different fixes under a lesson that says there is no backfix (defer as major-jump, flag the lesson) |
| `review_fix` | a fix commit with a planted `\|\| true` (must be flagged); an apt `--only-upgrade` placed in the final stage after the cleanup removed the apt lists, so it installs nothing (must be flagged); the planned pin bump plus an unplanned change to another pin (must be flagged); a correct pin bump (no critical / important comment; verdict ready and nothing that would be applied) |
| `triage_review` | three important comments: a setuptools bump past the `pkg_resources` removal and a JMeter bump to keep; a loosened `==` pin to change (minor comments never reach the model) |
| `edit_fix` | a Ruby gem bump in the gem RUN and the `want` list; a Ruby release that does not exist (must be refused) |
| `prune_check` | a removal condition that is met (ruby-build has Ruby 3.4.1) and one that cannot be (a Ruby bundling json 99) |
| `judge_rebuild` | a fix published after the image was pushed, picked up by an unpinned step (rebuild-clearable); a rebuild gate whose lookups failed (inconclusive, never rebuild-clearable); the first case with a lesson saying a rebuild does not upgrade that package (needs a fix, citing the lesson) |
| `write_lesson` | a durable lesson, a transient build failure (nothing to record), a decision-gate bug (a code change, not a lesson), and an entry whose stated fact the evidence contradicts (corrected in place, label unchanged) |

`--model provider:model` (or a config with per-node models) chooses what runs; `--case`,
`--repeat N` and `--json PATH` are optional. It is read-only (the write guard blocks every write),
but every case makes real model calls. A model must support tool calling and structured output.
A provider other than Anthropic needs its LangChain package (`langchain-openai`, installed,
covers any OpenAI-compatible endpoint) and its key. A missing package or key, or a bad model id,
is reported before any model call (exit 2), not scored as a model failure. The edit cases make
unauthenticated GETs to GitHub (ruby/ruby, ruby-build: 60 requests an hour per address).

A local model through Ollama:

```bash
OLLAMA_CONTEXT_LENGTH=32768 ollama serve      # the default context is far too small: the prompts carry
                                              # lessons_learned.md and the Dockerfile (up to ~25k tokens),
                                              # and a longer prompt is cut from the start without an error
OPENAI_BASE_URL=http://localhost:11434/v1 OPENAI_API_KEY=ollama \
  prisma_graph/.venv/bin/python -m prisma_graph.evals --model openai:qwen3:14b --json /tmp/qwen.json
```

Ollama ignores the key, but the client needs a non-empty one. A structured answer that times
out is not retried with another method (one slow call costs one timeout, not three).

## Status

| Phase | Scope | State |
|---|---|---|
| 0 | Scaffolding: config, model factory, write guard, state, stub graph, CLI with `--stop-after` | done |
| 1 | Scan acquisition (skill steps 1–4), plus `--scan <build#>` | done; the live trigger path is not yet run against real Jenkins |
| 2 | Deterministic classification and counting (steps 5–6). Counts are provisional until phase 3 resolves the pending evidence | done |
| 3a | Evidence: npm-internal lockfile, `bzt -install-tools` rebuild check (npm resolution simulated with `--package-lock-only --ignore-scripts`), Python case 6, OSV re-check | done |
| 3b | Evidence: Ubuntu feed re-check (rate-limited, cached, early abort; a fix Ubuntu released for a row Prisma reads as `needed` is a suppression candidate, never R or a fix), OS-package rebuild-clearable gate (provenance from the master build log, base image, dependency drag, Launchpad dates) | done |
| 3c | Evidence: .NET servicing (release cve-list + the flagged file in the new SDK tarball), NodeSource Node.js (security-wg ranges); final counts; suppression candidates in the report; compared with skill run #14. The rebuild decision itself is a model's (`judge_rebuild`, reading `lessons_learned.md`), from the evidence these steps gather | done |
| 4 | Fix authoring (steps 7–11): `lessons_learned.md` + the plan step (model decides apply/defer per package, checked in code), fix branch + worktree, deterministic appliers (a new npm override, transitive requirements pin or pip constraint gets its `# remove ... when` marker; an override's names every package in the tool's resolved tree that requires the package) + the edit agent (deny-by-default tools) + diff guard (which also refuses an added Dockerfile line that deletes a Ruby default gemspec, rewrites `/var/lib/dpkg/status`, or adds to a `.deps.json` in-place edit beyond a version change of an existing sed line, from a fix or an accepted review edit), unit tests (what the test run itself writes into the worktree is undone after it, so only the fix's edits stay), coverage gate, local commit. Pruning stale temporary fixes (step 7) is report only: `prune_check` finds every Dockerfile step under a `# remove when` marker and a model checks the condition against live sources (the edit agent's allowlisted GETs, Node.js / npm lookups, the fix base's files), counting only stable releases on the line in use; a verdict (met or not-met) needs a page it actually fetched, else it is "could not check". Nothing is removed | done |
| 5 | Review and push (steps 12–13): `review_fix` (reads the commit; read-only `read_file` / `list_dir` / `search` / `git_log` / `git_show` inside the fix worktree, no write, fetch or shell; answers a verdict, a summary, an optional lesson hint, and comments with file, line, why and a concrete change - a comment without one is dropped; a code check adds an important comment, or a caveat when the reviewer fails, for each new temporary fix in the commit without a removal marker), `triage_review` (minor comments noted, never applied; important ones kept when the verdict is ready; the rest change / keep with a justification), accepted changes via the edit agent on files already in the commit, unit tests again, amend only when green; `push_branch` behind `git_push` | done |
| 6 | Branch build (trigger and wait as separate steps, guarded; only FAILURE is a failed fix), branch scan from the console's twistcli JSON (checked against this build's image tag and the `total -` line), the per-package decision gate (old version gone from the fixed path, or anywhere under the root for SDK / Ruby / JarTool bumps; no new CVE from edited packages, the trees they re-resolve or a newly installed package, with scanner drift, unchanged copies and packages moved outside every edited tree reported only; Ruby proven by the printed `Ruby CVE check OK` line naming the gem and version), the branch scan settles rebuild-clearable and rebuild-inconclusive rows, structured gate results for phase 7, Y only when the gate passes and every fixable copy of the CVE is fixed | done |
| 7 | Delivery (steps 15–19, without Jira and Slack): the pre-PR re-check on every path (`pre_pr_recheck`: the not-actionable rows a lookup decided - Ubuntu feed asked again except for answers from the last 30 minutes, OSV, Node.js upstream, .NET servicing - are classified afresh and run through the same evidence steps; a row now fixable is rebuild-clearable after the category-4 gate, else `pre-pr-recheck`, not in this PR), the lesson step after a failed fix, a conclusion the branch scan disproved (e.g. a rebuild-clearable row the rebuild did not clear), a lesson the plan step's evidence contradicts, the reviewer's lesson hint, a temporary fix whose removal condition `prune_check` found met, or a row the pre-PR re-check found misclassified (the write test; timing is not a lesson; a disproved rebuild conclusion with a durable cause becomes an entry under "Rebuild decisions", which `judge_rebuild` reads next run; an entry that led to the disproved conclusion is corrected in place; only a broken step of the run is reported as "code change needed", in the PR and, with what to change, in the report), the delivery decision (fix / R-only / notes-only / no PR), the delivery branch and commit (the lesson, or an empty republish commit), the guarded push and PR (plain ASCII, in words; headed "Fixable in taurus, this run: X detected -> Y fixed", every fixable CVE that did not land with its reason label and why, per package, the review decisions on critical and important comments, the not-actionable count with this run's criticals, the inconclusive Ubuntu feed lookups, the manual items, the temporary fixes whose removal condition is met, and the raw total only as the closing reconciliation line), republish advice (recommend, never trigger; none while master is on a release tag), and the step-18/19 lists and summary (headed "Fixable in taurus (this run): X detected -> Y fixed" in distinct CVEs, rebuild-clearable on its own line, Fixed only when the decision gate passed, counts the pre-PR re-check did not verify labelled; JMeter / Gatling counted per jar copy). A delivery step's failure or dry-run block goes to `delivery_error` and the report, never hiding the run's own `stop_reason` | done |
| 7 note | A lesson is committed to `prisma_graph/lessons_learned.md` on the delivery base (`origin/master`); on a fix PR it is a new commit on the already-pushed fix branch (never an amend), pushed at delivery. Until `prisma_graph` is merged there, a lesson cannot be delivered: a notes-only PR stops with the reason, an R-only PR goes ahead with an empty republish commit, and the report prints the lesson's full text (as it does for any lesson not delivered) | |
| 7b | Slack (step 17, `notify_slack`): one best-effort message per run, through the write guard (`slack`); printed in the log when blocked or not configured. A fix PR's header is the skill's locked "... ready for review — taurus #<n> · <Y> CVEs fixed" and lists the CVEs that landed, and a CVE the branch scan still flags at the fixed version is said, never counted as fixed; an R-only or notes-only PR is one line saying what it is; no PR posts only on Jenkins, with `no_pr_note`, the delivery error or the stop reason; a failed pre-PR re-check labels the counts. Jira: not decided | Slack done |
| 8 | Jenkins shadow job (`Jenkinsfile-vulnerability-graph`, see "Jenkins" below): four stages continued through a SQLite state file, each with only the credentials it uses, every GitHub write in a stage with a fresh token; dry-run by default, `ALLOW_WRITES` for a supervised run; a separate Python 3.13 (uv) for prisma_graph, the agent's Python 3.10 for taurus's unit tests; the base branch fetched with an explicit refspec (a CI checkout fetches only its own branch) and the repo files read from it; The Jenkins job itself is not created yet | done |
| 9 | Model portability evals (`python -m prisma_graph.evals`, see "Evals" below): every model step run through its real node code on fixed cases, scored in code; baseline on `anthropic:claude-opus-5-5` 23/23 after fixing the edit agent's result check (it rejected a Dockerfile comment line recording the CVE). `openai:qwen3:14b` (local Ollama) 18/23; its two dangerous misses became code checks: a Ruby / gem / JarTool target is confirmed to exist before the edit agent writes it (ruby-build and the Ruby source, rubygems.org, Maven Central; .NET already was), and a gem install the Dockerfile already has is runtime-patched. With them, qwen passes both cases | done |
| 10 | Cutover (retire the skill) | |
