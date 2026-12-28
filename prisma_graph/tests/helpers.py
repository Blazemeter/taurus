import atexit
import shutil
import tempfile
from pathlib import Path

from prisma_graph.config import Credentials, load_config
from prisma_graph.deps import build_deps
from prisma_graph.graph import build_graph
from prisma_graph.guard import WriteGuard
from prisma_graph.state import RunState
from prisma_graph.tests.fakes import FIXTURES, FakeClock, FakeHttp, FakeLLM, FakeRun

_SESSION_DIR = Path(tempfile.mkdtemp(prefix="prisma-graph-tests-"))
atexit.register(shutil.rmtree, _SESSION_DIR, ignore_errors=True)

FULL_ENV = {"JENKINS_USERNAME": "u", "JENKINS_TOKEN": "t", "GITHUB_TOKEN": "g"}
NOW = "2026-12-04T08:00:00Z"   # the day after master #14948 published unstable


def make_deps(env=None, dry_run=True, allow=(), http=None, clock=None, run=None, llm=None):
    """Hermetic deps: fake HTTP, fake clock, a fixture repo, and a subprocess runner that
    refuses anything not scripted."""
    clock = clock or FakeClock(NOW)
    return build_deps(load_config(), Credentials.from_env(FULL_ENV if env is None else env),
                      WriteGuard(dry_run=dry_run, allow=allow), http=http or FakeHttp(),
                      sleep=clock.sleep, now=clock.now, repo_root=FIXTURES / "repo", run=run or FakeRun(),
                      scratch_dir=Path(tempfile.mkdtemp(dir=_SESSION_DIR)), llm=llm or FakeLLM())


def run_graph(deps, stop_after=None, **initial):
    """Run to the end (or the pause) and return (final state, next steps)."""
    app = build_graph(deps, stop_after=stop_after)
    thread = {"configurable": {"thread_id": "test"}}
    app.invoke(RunState(**initial), thread)
    snapshot = app.get_state(thread)
    return RunState(**snapshot.values), snapshot.next


def judged_as(findings, verdict, build=None):
    """judge_rebuild on `findings` with a model that answers `verdict` (no lesson) for every package
    group: (the findings, the log)."""
    from prisma_graph.nodes import judge
    ans = {"judgments": [{"group": f"g{i + 1}", "verdict": verdict, "reason": "the model says so"}
                         for i in range(len(findings))]}
    out, log, _ = judge.judge(findings, make_deps(llm=FakeLLM({"judge_rebuild": ans})), build)
    return out, log
