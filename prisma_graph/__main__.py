"""Command line: python -m prisma_graph {run,graph}

Dry-run is the default. --live turns it off; --allow lets one kind of write
through while staying in dry-run (e.g. --allow jenkins_trigger). --stop-after
pauses the run after the named step (e.g. --stop-after fetch_scan). --scan uses a
specific prisma-cloud-ondemand-scan build as the baseline.
"""
from __future__ import annotations

import argparse
import sys
import uuid

from prisma_graph.config import Credentials, load_config
from prisma_graph.deps import Deps, build_deps
from prisma_graph.graph import NODES, build_graph
from prisma_graph.nodes.report import render_table
from prisma_graph.guard import Action, WriteGuard
from prisma_graph.state import RunState

ALLOWABLE = [a.value for a in Action if a is not Action.PUBLISH]


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(prog="prisma_graph")
    parser.add_argument("--config", help="path to config.yaml (default: the packaged one)")
    sub = parser.add_subparsers(dest="command", required=True)

    run = sub.add_parser("run", help="run the graph")
    run.add_argument("--live", action="store_true", help="disable dry-run (writes allowed)")
    run.add_argument("--allow", action="append", default=[], choices=ALLOWABLE,
                     help="allow one write action while in dry-run; repeatable")
    run.add_argument("--scan", type=int, metavar="BUILD",
                     help="use this prisma-cloud-ondemand-scan build as the baseline (skips the age checks)")
    run.add_argument("--table", action="store_true",
                     help="print the full per-finding table (severity order) in the report")
    run.add_argument("--stop-after", choices=list(NODES), metavar="STEP",
                     help="pause the run after this step; one of: " + ", ".join(NODES))

    sub.add_parser("graph", help="print the graph as Mermaid")

    args = parser.parse_args(argv)
    config = load_config(args.config)

    if args.command == "graph":
        deps = Deps(config=config, credentials=Credentials(), guard=WriteGuard())
        print(build_graph(deps).get_graph().draw_mermaid())
        return 0

    deps = build_deps(config, Credentials.from_env(), WriteGuard(dry_run=not args.live, allow=args.allow))
    app = build_graph(deps, stop_after=args.stop_after)
    thread = {"configurable": {"thread_id": str(uuid.uuid4())}}

    for update in app.stream(RunState(dry_run=deps.guard.dry_run, requested_scan=args.scan), thread, stream_mode="updates"):
        for node, changes in update.items():
            if isinstance(changes, dict):
                for line in changes.get("log", []):
                    print(line, flush=True)
    snapshot = app.get_state(thread)
    final = RunState(**snapshot.values)
    if args.table and final.findings:
        print("\n".join(render_table(final.findings)))
    if snapshot.next:
        print(f"paused after {args.stop_after} (--stop-after); next step would be: {', '.join(snapshot.next)}")
    return 1 if final.stop_reason else 0


if __name__ == "__main__":
    sys.exit(main())
