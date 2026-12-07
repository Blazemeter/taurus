from prisma_graph.config import Credentials, load_config
from prisma_graph.deps import build_deps
from prisma_graph.graph import build_graph
from prisma_graph.guard import WriteGuard
from prisma_graph.state import RunState
from prisma_graph.tests.fakes import FakeClock, FakeHttp

FULL_ENV = {"JENKINS_USERNAME": "u", "JENKINS_TOKEN": "t", "GITHUB_TOKEN": "g"}
NOW = "2026-12-04T08:00:00Z"   # the day after master #14948 published unstable


def make_deps(env=None, dry_run=True, allow=(), http=None, clock=None):
    clock = clock or FakeClock(NOW)
    return build_deps(load_config(), Credentials.from_env(FULL_ENV if env is None else env),
                      WriteGuard(dry_run=dry_run, allow=allow), http=http or FakeHttp(),
                      sleep=clock.sleep, now=clock.now)


def run_graph(deps, stop_after=None, **initial):
    """Run to the end (or the pause) and return (final state, next steps)."""
    app = build_graph(deps, stop_after=stop_after)
    thread = {"configurable": {"thread_id": "test"}}
    app.invoke(RunState(**initial), thread)
    snapshot = app.get_state(thread)
    return RunState(**snapshot.values), snapshot.next
