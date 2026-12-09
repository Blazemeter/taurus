"""Write guard: every outward-facing action goes through here.

Dry-run is the default. A node that would trigger a Jenkins job, push, open a PR,
create a Jira ticket, post to Slack or publish an image must call
`guard.require(action)` first; in dry-run that raises unless the action was
explicitly allowed for this run. Read-only calls never need the guard.
"""
from __future__ import annotations

from enum import Enum
from typing import Iterable


class Action(str, Enum):
    JENKINS_TRIGGER = "jenkins_trigger"   # prisma-cloud-ondemand-scan, taurus-branch-builder
    GIT_PUSH = "git_push"
    PULL_REQUEST = "pull_request"         # create/edit a PR, request reviewers
    JIRA = "jira"
    SLACK = "slack"
    PUBLISH = "publish"                   # taurus-community-master; also needs a human approval interrupt


DRY_RUN_PREFIX = "dry-run: blocked "


def is_dry_run_block(message: str) -> bool:
    """A stop or delivery error that is a write the dry-run guard blocked."""
    return message.startswith(DRY_RUN_PREFIX)


class DryRunBlocked(RuntimeError):
    def __init__(self, action: Action, detail: str = ""):
        self.action = action
        super().__init__(f"{DRY_RUN_PREFIX}{action.value}" + (f" ({detail})" if detail else ""))


class WriteGuard:
    def __init__(self, dry_run: bool = True, allow: Iterable = ()):
        self.dry_run = dry_run
        self.allowed = frozenset(Action(a) for a in allow)
        if Action.PUBLISH in self.allowed:
            raise ValueError("publish can never be pre-allowed; it requires a human approval at run time")

    def is_allowed(self, action: Action) -> bool:
        if action is Action.PUBLISH:
            return False
        return not self.dry_run or action in self.allowed

    def require(self, action: Action, detail: str = "") -> None:
        if not self.is_allowed(action):
            raise DryRunBlocked(action, detail)
