"""Runtime dependencies handed to every node: config, credentials, write guard, clients, clock.

Kept out of RunState on purpose: state is checkpointed, and secrets must never be.
Tests build a Deps with a fake HTTP transport and a fake clock (no network, no sleeping).
"""
from __future__ import annotations

import subprocess
import time
from dataclasses import dataclass, field
from datetime import datetime, timezone
from pathlib import Path
from typing import Callable, Optional

from prisma_graph.clients import GithubClient, SlackClient, JenkinsClient, RegistryClient, WebClient
from prisma_graph.config import Config, Credentials
from prisma_graph.guard import WriteGuard
from prisma_graph.llm import get_chat_model
from prisma_graph.usage import UsageCallback, UsageMeter


def _utcnow() -> datetime:
    return datetime.now(timezone.utc)


def _scratch() -> Path:
    """Caches and temp files: the system temp dir, never $WORKSPACE (on Jenkins that is the git
    checkout, where a later `git add` could pick them up)."""
    import tempfile
    return Path(tempfile.gettempdir()) / "prisma-graph"


def _repo_root() -> Path:
    """The taurus checkout this package lives in, whatever the current directory is."""
    return Path(__file__).resolve().parents[1]


@dataclass
class Deps:
    config: Config
    credentials: Credentials
    guard: WriteGuard
    jenkins: Optional[JenkinsClient] = None
    registry: Optional[RegistryClient] = None
    web: Optional[WebClient] = None
    github: Optional[GithubClient] = None
    slack: Optional[SlackClient] = None
    repo_root: Path = field(default_factory=_repo_root)   # the taurus checkout the run reads files from
    scratch_dir: Path = field(default_factory=lambda: _scratch())   # caches; outside the git tree
    run: Callable[..., subprocess.CompletedProcess] = field(default=subprocess.run)
    # the chat model for a node name (prisma_graph.llm, per config.yaml); tests inject a fake
    llm: Optional[Callable[[str], object]] = None
    usage: UsageMeter = field(default_factory=UsageMeter)     # model tokens per node, this process
    sleep: Callable[[float], None] = field(default=time.sleep)
    now: Callable[[], datetime] = field(default=_utcnow)
    # read the taurus files the plan and evidence use from the fix base (origin/master) rather
    # than the checkout: fixes are applied on the base, and the checkout can be another branch
    # (on Jenkins, the job's own). Off in tests, which read a fixture directory.
    read_from_base: bool = False
    _base_fetched: bool = field(default=False, repr=False)

    def read_repo_file(self, relative: str) -> str:
        if not self.read_from_base:
            return (self.repo_root / relative).read_text()
        from prisma_graph.fixes import gitops
        remote, branch = self.config.fixes.base.split("/", 1)
        if not self._base_fetched:
            gitops.git(self.run, self.repo_root, "fetch", "-q", remote,
                       f"+refs/heads/{branch}:refs/remotes/{remote}/{branch}")
            self._base_fetched = True
        return gitops.git(self.run, self.repo_root, "show", f"{self.config.fixes.base}:{relative}")


def build_deps(config: Config, credentials: Credentials, guard: WriteGuard, http=None,
               sleep: Callable[[float], None] = time.sleep, now: Callable[[], datetime] = _utcnow,
               repo_root: Optional[Path] = None, run: Callable[..., subprocess.CompletedProcess] = subprocess.run,
               scratch_dir: Optional[Path] = None, llm: Optional[Callable[[str], object]] = None,
               read_from_base: Optional[bool] = None) -> Deps:
    """Deps with real clients. `http` defaults to a requests.Session. Repo files are read from
    the fix base unless a `repo_root` is given (tests) or `read_from_base` says otherwise."""
    if http is None:
        import requests
        http = requests.Session()
    meter = UsageMeter()

    def model(node: str):
        return get_chat_model(config, node, callbacks=[UsageCallback(meter, node, config.model_for(node).model)])
    return Deps(
        config=config,
        credentials=credentials,
        guard=guard,
        jenkins=JenkinsClient(http, config.jenkins.url, lambda: credentials.jenkins_auth, guard, sleep),
        registry=RegistryClient(http, sleep),
        web=WebClient(http, sleep, lambda: credentials.github_token),
        github=GithubClient(http, config.github.repo, lambda: credentials.github_token, guard, sleep),
        slack=SlackClient(http, lambda: credentials.slack_bot_token, lambda: credentials.slack_channel_id, guard, sleep),
        repo_root=repo_root or _repo_root(),
        scratch_dir=scratch_dir or _scratch(),
        run=run,
        llm=llm or model,
        usage=meter,
        sleep=sleep,
        now=now,
        read_from_base=(repo_root is None) if read_from_base is None else read_from_base,
    )
