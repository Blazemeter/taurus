"""Model token use and cost per run (the skill printed one cost line per phase; the graph had none).

A LangChain callback on every chat model records the usage each call reports (provider-neutral:
LangChain's `usage_metadata`). The graph wraps every node and adds what the node used to the
run state, so the totals survive the Jenkins stages (separate processes) and a resumed run.
Cost comes from config.yaml `prices` (USD per million tokens); a model without a price shows
tokens only. Input tokens include cache reads and writes; those are priced at their own rates.
"""
from __future__ import annotations

from collections import defaultdict
from typing import Dict, List, Optional

from langchain_core.callbacks import BaseCallbackHandler

FIELDS = ("calls", "unreported", "input", "output", "cache_read", "cache_write", "cache_write_1h")


class UsageMeter:
    """Running totals per (node, model) in this process."""

    def __init__(self):
        self.totals: Dict[tuple, Dict[str, int]] = defaultdict(lambda: dict.fromkeys(FIELDS, 0))

    def add(self, node: str, model: str, usage: dict) -> None:
        t = self.totals[(node, model)]
        details = usage.get("input_token_details") or {}
        t["calls"] += 1
        t["input"] += int(usage.get("input_tokens") or 0)
        t["output"] += int(usage.get("output_tokens") or 0)
        t["cache_read"] += int(details.get("cache_read") or 0)
        # langchain-anthropic moves cache writes to the TTL keys when the API reports the split
        t["cache_write"] += int(details.get("cache_creation") or 0) + int(details.get("ephemeral_5m_input_tokens") or 0)
        t["cache_write_1h"] += int(details.get("ephemeral_1h_input_tokens") or 0)

    def add_unreported(self, node: str, model: str) -> None:
        """A call whose provider reported no usage (some OpenAI-compatible or local servers)."""
        t = self.totals[(node, model)]
        t["calls"] += 1
        t["unreported"] += 1

    def snapshot(self) -> Dict[tuple, Dict[str, int]]:
        return {k: dict(v) for k, v in self.totals.items()}

    def since(self, before: Dict[tuple, Dict[str, int]]) -> List[dict]:
        """What was used after `before`, as state entries {node, model, calls, input, ...}."""
        out = []
        for (node, model), t in self.totals.items():
            prev = before.get((node, model), dict.fromkeys(FIELDS, 0))
            delta = {f: t[f] - prev[f] for f in FIELDS}
            if delta["calls"]:
                out.append({"node": node, "model": model, **delta})
        return out


class UsageCallback(BaseCallbackHandler):
    """Feeds one model's reported usage into the meter, under the node that asked for the model."""

    def __init__(self, meter: UsageMeter, node: str, model: str):
        self.meter, self.node, self.model = meter, node, model

    def on_llm_end(self, response, **kwargs) -> None:
        for gens in response.generations or []:
            for g in gens:
                usage = getattr(getattr(g, "message", None), "usage_metadata", None)
                if usage:
                    self.meter.add(self.node, self.model, dict(usage))
                else:
                    self.meter.add_unreported(self.node, self.model)


def cost(entry: dict, prices: Dict[str, Dict[str, float]]) -> Optional[float]:
    """USD for one entry, or None when its model has no price."""
    p = prices.get(entry["model"])
    if not p:
        return None
    w1h = entry.get("cache_write_1h", 0)
    plain = max(entry["input"] - entry["cache_read"] - entry["cache_write"] - w1h, 0)
    return (plain * p.get("input", 0) + entry["cache_read"] * p.get("cache_read", p.get("input", 0))
            + entry["cache_write"] * p.get("cache_write", p.get("input", 0))
            + w1h * p.get("cache_write_1h", 2 * p.get("input", 0))
            + entry["output"] * p.get("output", 0)) / 1_000_000


def _n(count: int, word: str) -> str:
    return f"{count:,} {word}" + ("" if count == 1 else "s")


def report_lines(entries: List[dict], prices: Dict[str, Dict[str, float]]) -> List[str]:
    """Per model role (the node name a model was asked for: apply_review's edits count under
    edit_fix), with the run's total first."""
    if not entries:
        return ["model use: no model calls"]
    by_node: Dict[tuple, Dict[str, int]] = defaultdict(lambda: dict.fromkeys(FIELDS, 0))
    for e in entries:
        t = by_node[(e["node"], e["model"])]
        for f in FIELDS:
            t[f] += e.get(f, 0)
    rows = [{"node": n, "model": m, **t} for (n, m), t in by_node.items()]
    costs = [cost(r, prices) for r in rows]
    total = {f: sum(r[f] for r in rows) for f in FIELDS}
    priced = [c for c in costs if c is not None]
    unpriced = sorted({r["model"] for r, c in zip(rows, costs) if c is None})
    if not priced:
        money = f"unknown (no price for {', '.join(unpriced)})"
    else:
        money = f"${sum(priced):.2f}" + (f" + unpriced ({', '.join(unpriced)})" if unpriced else "")
    cached = total["cache_read"] + total["cache_write"] + total["cache_write_1h"]
    lines = [f"model use: {_n(total['calls'], 'call')}"
             + (f" ({total['unreported']:,} without reported usage)" if total["unreported"] else "")
             + f", {_n(total['input'], 'input token')} (cache read {total['cache_read']:,}, cache write "
               f"{total['cache_write'] + total['cache_write_1h']:,}), {_n(total['output'], 'output token')}; "
               f"cost {money}"]
    for r, c in sorted(zip(rows, costs), key=lambda rc: -(rc[1] or 0)):
        rc = r["cache_read"] + r["cache_write"] + r["cache_write_1h"]
        lines.append(f"  {r['node']} ({r['model']}): {_n(r['calls'], 'call')}, in {r['input']:,}"
                     + (f" (cached {rc:,})" if rc else "") + f", out {r['output']:,}"
                     + (f", ${c:.2f}" if c is not None else ""))
    return lines
