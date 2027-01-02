"""Model portability evals: python -m prisma_graph.evals [--model provider:model] [--case NAME]...

Runs every model step of the graph (plan, review, triage, edit agent, lesson) on fixed cases
and scores the answers in code. Use the packaged config (or --config) to choose the models
per node; --model overrides default_model. Read-only: no Jenkins, no push, no PR (the write
guard stays in dry-run with nothing allowed); the edit agent's GETs go to its allowlisted
hosts. Every case costs real model calls.

Exit code: 0 when every check passed, 1 when a check failed, 2 for a setup error (a missing
provider package or key, a bad model id) found before any model call.
"""
from __future__ import annotations

import argparse
import json
import sys
import time
from dataclasses import asdict, replace

from prisma_graph.config import Credentials, load_config
from prisma_graph.deps import build_deps
from prisma_graph.evals.cases import CASES, run_case
from prisma_graph.guard import WriteGuard
from prisma_graph.llm import get_chat_model


def main(argv=None, deps_factory=None) -> int:
    names = [c.name for c in CASES]
    parser = argparse.ArgumentParser(prog="prisma_graph.evals")
    parser.add_argument("--config", help="path to config.yaml (default: the packaged one)")
    parser.add_argument("--model", metavar="PROVIDER:MODEL", help="override default_model")
    parser.add_argument("--case", action="append", choices=names, metavar="NAME",
                        help="run only these cases (repeatable); one of: " + ", ".join(names))
    parser.add_argument("--repeat", type=int, default=1, help="run each case N times (answers vary between runs)")
    parser.add_argument("--json", metavar="PATH", help="also write the results as JSON")
    args = parser.parse_args(argv)
    if args.repeat < 1:
        parser.error("--repeat must be at least 1")
    if args.json:
        try:
            open(args.json, "w", encoding="utf-8").close()     # fail now, not after the paid calls
        except OSError as exc:
            parser.error(f"--json: {exc}")

    config = load_config(args.config)
    if args.model:
        config = replace(config, default_model=args.model)
    factory = deps_factory or (lambda: build_deps(config, Credentials.from_env(), WriteGuard(dry_run=True)))
    selected = [c for c in CASES if not args.case or c.name in args.case]
    if deps_factory is None:
        # a missing provider package, key or bad model id is a setup error, not a model failure
        for step in sorted({c.step for c in selected}):
            try:
                get_chat_model(config, step)
            except Exception as exc:  # noqa: BLE001
                print(f"setup error for {step} ({config.model_for(step).model}): {type(exc).__name__}: {exc}",
                      file=sys.stderr)
                return 2

    results = []
    for case in selected:
        for attempt in range(1, args.repeat + 1):
            started = time.monotonic()
            checks = run_case(case, factory())
            seconds = round(time.monotonic() - started, 1)
            model = config.model_for(case.step).model
            for c in checks:
                results.append({**asdict(c), "attempt": attempt, "model": model, "seconds": seconds})
                mark = "PASS" if c.passed else "FAIL"
                print(f"{mark}  {c.case} #{attempt}  {c.item}" + ("" if c.passed else f"  -- {c.detail}"), flush=True)

    passed = sum(r["passed"] for r in results)
    print(f"\n{passed}/{len(results)} checks passed")
    by_step = {}
    for case in selected:
        rows = [r for r in results if r["case"] == case.name]
        s = by_step.setdefault(case.step, [0, 0, config.model_for(case.step).model])
        s[0] += sum(r["passed"] for r in rows)
        s[1] += len(rows)
    for step, (ok, total, model) in by_step.items():
        print(f"  {step:15} {ok}/{total}  ({model})")
    if args.json:
        with open(args.json, "w", encoding="utf-8") as fh:
            json.dump(results, fh, indent=1)
    return 0 if passed == len(results) else 1


if __name__ == "__main__":
    sys.exit(main())
