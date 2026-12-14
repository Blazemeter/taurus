#!/usr/bin/env bash
# One stage of the prisma_graph Jenkins job (Jenkinsfile-vulnerability-graph).
#
#   run-stage.sh fix      new run: scan, evidence, fix, unit tests, review; pauses before the push,
#                         or before pre_pr_recheck when the run ends without a fix to push
#   run-stage.sh push     resume: push and trigger the branch build; pauses before the wait. A run
#                         that ended early (or whose push / trigger stopped) is delivered here
#   run-stage.sh wait     resume: wait for the branch build (no GitHub token needed)
#   run-stage.sh deliver  resume: branch scan, decision gate, lesson, delivery
#   run-stage.sh notify   resume: the Slack notification and the report (Slack token only)
#
# Every stage but notify pauses before notify_slack, wherever the run's work ends; a resumed
# stage already paused there does nothing, so the Slack token is bound in one stage only.
#
# Every write that needs GitHub happens in a stage that has just minted its token: the fix
# stage, the longest, never pushes.
#
# Each stage is its own process with the credentials its Jenkins stage binds; the run
# continues through the SQLite state file (checkpoints only, never credentials).
#
# Inputs (environment, set by the Jenkinsfile from job parameters - never interpolated
# into shell source):
#   ALLOW_WRITES  comma-separated write actions let through dry-run:
#                 jenkins_trigger, git_push, pull_request, slack (empty: everything blocked)
#   MODEL         optional provider:model overriding the config's default_model
#   SCAN_BUILD    optional prisma-cloud-ondemand-scan build number as the baseline (fix stage only)
#   COMPARE       "true": a comparison run next to the skill's (fix stage only; the run keeps it):
#                 CVE-fixes-graph_ branches, "[graph]" draft PRs with the DO NOT MERGE label
#   STATE_FILE    where the run's checkpoints live
#   LOG_FILE      optional: the output is also appended here (the job archives it)
#
# Exit codes are prisma_graph's: 0 finished or paused, 3 stopped with a reported reason,
# anything else an error.
set -euo pipefail

stage="${1:?usage: run-stage.sh fix|push|wait|deliver|notify}"
root="$(cd "$(dirname "$0")/../.." && pwd)"
python="$root/prisma_graph/.venv/bin/python"
state="${STATE_FILE:?STATE_FILE is not set}"

args=(run --state-file "$state")
IFS=',' read -r -a actions <<< "${ALLOW_WRITES:-}"
for action in ${actions[@]+"${actions[@]}"}; do
    action="${action// /}"
    [ -n "$action" ] || continue
    case "$action" in
        jenkins_trigger|git_push|pull_request|slack) args+=(--allow "$action") ;;
        *) echo "ALLOW_WRITES: '$action' is not one of jenkins_trigger, git_push, pull_request, slack" >&2; exit 2 ;;
    esac
done
if [ -n "${MODEL:-}" ]; then
    args+=(--model "$MODEL")
fi

case "$stage" in
    fix)
        mkdir -p "$(dirname "$state")"
        rm -f "$state"
        if [ -n "${SCAN_BUILD:-}" ]; then
            case "$SCAN_BUILD" in
                *[!0-9]*) echo "SCAN_BUILD must be a build number, got '$SCAN_BUILD'" >&2; exit 2 ;;
            esac
            args+=(--scan "$SCAN_BUILD")
        fi
        case "${COMPARE:-}" in
            true) args+=(--compare) ;;
            ""|false) ;;
            *) echo "COMPARE must be true or false, got '$COMPARE'" >&2; exit 2 ;;
        esac
        args+=(--stop-before push_branch --stop-before pre_pr_recheck --stop-before notify_slack)
        ;;
    push)
        args+=(--resume --stop-before wait_branch_build --stop-before notify_slack)
        ;;
    wait)
        args+=(--resume --stop-after wait_branch_build --stop-before notify_slack)
        ;;
    deliver)
        args+=(--resume --stop-before notify_slack)
        ;;
    notify)
        args+=(--resume --only-at notify_slack)
        ;;
    *)
        echo "unknown stage '$stage' (fix, push, wait, deliver or notify)" >&2
        exit 2
        ;;
esac

cd "$root"
if [ -n "${LOG_FILE:-}" ]; then
    mkdir -p "$(dirname "$LOG_FILE")"
    echo "=== prisma_graph stage: $stage ===" >> "$LOG_FILE"
    "$python" -m prisma_graph "${args[@]}" 2>&1 | tee -a "$LOG_FILE"   # pipefail keeps python's exit code
    exit "${PIPESTATUS[0]}"
fi
exec "$python" -m prisma_graph "${args[@]}"
