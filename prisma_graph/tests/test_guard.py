import pytest

from prisma_graph.guard import Action, DryRunBlocked, WriteGuard


def test_dry_run_blocks_every_write_by_default():
    guard = WriteGuard()
    for action in Action:
        with pytest.raises(DryRunBlocked):
            guard.require(action)


def test_allow_lets_one_action_through_in_dry_run():
    guard = WriteGuard(dry_run=True, allow=["jenkins_trigger"])
    guard.require(Action.JENKINS_TRIGGER)
    with pytest.raises(DryRunBlocked):
        guard.require(Action.GIT_PUSH)


def test_live_allows_writes_but_never_publish():
    guard = WriteGuard(dry_run=False)
    guard.require(Action.GIT_PUSH)
    with pytest.raises(DryRunBlocked):
        guard.require(Action.PUBLISH)


def test_publish_cannot_be_pre_allowed():
    with pytest.raises(ValueError):
        WriteGuard(allow=["publish"])
