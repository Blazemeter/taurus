"""Runtime dependencies handed to every node: config, credentials, write guard, clock.

Kept out of RunState on purpose: state is checkpointed, and secrets must never be.
Tests build a Deps with fakes (no network, no sleeping).
"""
from __future__ import annotations

import time
from dataclasses import dataclass, field
from datetime import datetime, timezone
from typing import Callable

from prisma_graph.config import Config, Credentials
from prisma_graph.guard import WriteGuard


def _utcnow() -> datetime:
    return datetime.now(timezone.utc)


@dataclass
class Deps:
    config: Config
    credentials: Credentials
    guard: WriteGuard
    sleep: Callable[[float], None] = field(default=time.sleep)
    now: Callable[[], datetime] = field(default=_utcnow)
