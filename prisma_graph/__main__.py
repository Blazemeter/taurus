"""Command line: python -m prisma_graph {run,graph}

Dry-run is the default. --live turns it off; --allow lets one kind of write
through while staying in dry-run (e.g. --allow jenkins_trigger). --stop-after
pauses the run after the named step (e.g. --stop-after fetch_scan); repeat it to
pause at several steps. --scan uses a specific prisma-cloud-ondemand-scan build as
the baseline. --compare makes a comparison run next to the skill's: its own branch
prefix, "[graph]" PR titles, and draft PRs with the DO NOT MERGE label.

--state-file keeps the run's checkpoints in a SQLite file, so a later process can
continue it with --resume (the Jenkins job runs one stage per process, each with
fresh credentials). Credentials are read from the environment by every process
and are never stored in the file.

Exit codes: 0 the run finished (or paused), including a run that ended at a write the
dry-run guard blocked; 3 the run stopped, or its delivery failed, for another (reported)
reason; 1 an error outside the graph; 2 bad arguments.
"""
from __future__ import annotations

import argparse
import sqlite3
import sys
import uuid
from contextlib import closing
from dataclasses import replace
from pathlib import Path

from prisma_graph.config import Credentials, load_config
from prisma_graph.deps import Deps, build_deps
from prisma_graph.graph import NODES, build_graph, serializer
from prisma_graph.nodes.report import render_table
from prisma_graph.guard import Action, WriteGuard, is_dry_run_block
from prisma_graph.state import RunState

ALLOWABLE = [a.value for a in Action if a is not Action.PUBLISH]
THREAD_KEY = "thread_id"
EXIT_STOPPED = 3


def main(argv=None, deps_factory=build_deps) -> int:
    parser = argparse.ArgumentParser(prog="prisma_graph")
    parser.add_argument("--config", help="path to config.yaml (default: the packaged one)")
    sub = parser.add_subparsers(dest="command", required=True)

    run = sub.add_parser("run", help="run the graph")
    run.add_argument("--live", action="store_true", help="disable dry-run (writes allowed)")
    run.add_argument("--allow", action="append", default=[], choices=ALLOWABLE,
                     help="allow one write action while in dry-run; repeatable")
    run.add_argument("--scan", type=int, metavar="BUILD",
                     help="use this prisma-cloud-ondemand-scan build as the baseline (skips the age checks)")
    run.add_argument("--compare", action="store_true",
                     help="comparison run next to the skill's: own branch prefix (CVE-fixes-graph_...), "
                          "\"[graph]\" PR titles, draft PRs with the DO NOT MERGE label")
    run.add_argument("--table", action="store_true",
                     help="print the full per-finding table (severity order) in the report")
    run.add_argument("--stop-after", action="append", default=[], choices=list(NODES), metavar="STEP",
                     help="pause the run after this step; repeatable; one of: " + ", ".join(NODES))
    run.add_argument("--stop-before", action="append", default=[], choices=list(NODES), metavar="STEP",
                     help="pause the run before this step; repeatable. It runs on a --resume that does not "
                          "list it: a --resume listing every step the run is paused at does nothing")
    run.add_argument("--model", metavar="PROVIDER:MODEL",
                     help="override default_model (nodes with their own model in the config keep it)")
    run.add_argument("--state-file", type=Path, metavar="PATH",
                     help="keep the run's checkpoints in this SQLite file (needed for --resume)")
    run.add_argument("--resume", action="store_true",
                     help="continue the run kept in --state-file from where it paused")
    run.add_argument("--only-at", choices=list(NODES), metavar="STEP",
                     help="with --resume: refuse to resume unless the run is paused at exactly this step")

    sub.add_parser("graph", help="print the graph as Mermaid")

    args = parser.parse_args(argv)
    config = load_config(args.config)

    if args.command == "graph":
        deps = Deps(config=config, credentials=Credentials(), guard=WriteGuard())
        print(build_graph(deps).get_graph().draw_mermaid())
        return 0

    if args.resume and not args.state_file:
        parser.error("--resume needs --state-file")
    if args.only_at and not args.resume:
        parser.error("--only-at only applies to --resume")
    if args.resume and args.scan is not None:
        parser.error("--scan only applies to a new run, not to --resume")
    if args.resume and args.compare:
        parser.error("--compare only applies to a new run: a resumed run keeps the mode it started with")
    if args.state_file and not args.resume and args.state_file.exists():
        parser.error(f"{args.state_file} already holds a run: use --resume, or remove the file to start over")
    if args.resume and not args.state_file.exists():
        parser.error(f"{args.state_file} does not exist: nothing to resume")
    if args.model:
        config = replace(config, default_model=args.model)

    deps = deps_factory(config, Credentials.from_env(), WriteGuard(dry_run=not args.live, allow=args.allow))
    if args.state_file is None:
        return _run(args, deps, checkpointer=None)
    from langgraph.checkpoint.sqlite import SqliteSaver
    with closing(sqlite3.connect(str(args.state_file), check_same_thread=False)) as conn:
        return _run(args, deps, checkpointer=SqliteSaver(conn, serde=serializer()))


def _run(args, deps: Deps, checkpointer) -> int:
    app = build_graph(deps, checkpointer=checkpointer, stop_after=args.stop_after, stop_before=args.stop_before)
    thread = {"configurable": {THREAD_KEY: _thread_id(args)}}
    if args.resume:
        before = app.get_state(thread)
        if not before.values:
            print(f"{args.state_file} holds no run: nothing to resume", file=sys.stderr)
            return 1
        if not before.next:
            print("the run in the state file already finished in an earlier stage: nothing left to run")
            return 0
        if args.only_at and tuple(before.next) != (args.only_at,):
            # the stage runs with its own credentials only; another step would fail without its own
            print(f"the run is paused at {', '.join(before.next)}, not at {args.only_at}: refusing to resume it here",
                  file=sys.stderr)
            return 1
        if set(before.next) <= set(args.stop_before or []):
            # an earlier stage ended the run's work: the step it paused at belongs to a later stage
            print(f"paused before {', '.join(before.next)}, which this stage does not run: nothing to do")
            return 0
        print(f"resuming at: {', '.join(before.next)}", flush=True)
        start = None
    else:
        start = RunState(dry_run=deps.guard.dry_run, requested_scan=args.scan, compare=args.compare)

    for update in app.stream(start, thread, stream_mode="updates"):
        for _node, changes in update.items():
            if isinstance(changes, dict):
                for line in changes.get("log", []):
                    print(line, flush=True)
    snapshot = app.get_state(thread)
    final = RunState(**snapshot.values)
    if args.table and final.findings and not snapshot.next:
        print("\n".join(render_table(final.findings)))
    if snapshot.next:
        print(f"paused; next step would be: {', '.join(snapshot.next)}")
        return 0
    return _exit_code(final)


def _thread_id(args) -> str:
    """One run per state file, under a fixed thread id; an in-memory run gets a fresh one."""
    return "prisma-graph-run" if args.state_file else str(uuid.uuid4())


def _exit_code(final: RunState) -> int:
    """3 when the run stopped, or its delivery failed, for a real reason. A write the dry-run
    guard blocked is how a shadow run is meant to end, not a problem: 0."""
    problems = [p for p in (final.stop_reason, final.delivery_error) if p and not is_dry_run_block(p)]
    return EXIT_STOPPED if problems else 0


if __name__ == "__main__":
    sys.exit(main())
