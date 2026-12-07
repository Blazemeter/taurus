"""Runtime dependencies handed to every node: config, credentials, write guard, clients, clock.

Kept out of RunState on purpose: state is checkpointed, and secrets must never be.
Tests build a Deps with a fake HTTP transport and a fake clock (no network, no sleeping).
"""
from __future__ import annotations

import time
from dataclasses import dataclass, field
from datetime import datetime, timezone
from typing import Callable, Optional

from prisma_graph.clients import JenkinsClient, RegistryClient
from prisma_graph.config import Config, Credentials
from prisma_graph.guard import WriteGuard


def _utcnow() -> datetime:
    return datetime.now(timezone.utc)


@dataclass
class Deps:
    config: Config
    credentials: Credentials
    guard: WriteGuard
    jenkins: Optional[JenkinsClient] = None
    registry: Optional[RegistryClient] = None
    sleep: Callable[[float], None] = field(default=time.sleep)
    now: Callable[[], datetime] = field(default=_utcnow)


def build_deps(config: Config, credentials: Credentials, guard: WriteGuard, http=None,
               sleep: Callable[[float], None] = time.sleep, now: Callable[[], datetime] = _utcnow) -> Deps:
    """Deps with real clients. `http` defaults to a requests.Session."""
    if http is None:
        import requests
        http = requests.Session()
    return Deps(
        config=config,
        credentials=credentials,
        guard=guard,
        jenkins=JenkinsClient(http, config.jenkins.url, lambda: credentials.jenkins_auth, guard, sleep),
        registry=RegistryClient(http, sleep),
        sleep=sleep,
        now=now,
    )
