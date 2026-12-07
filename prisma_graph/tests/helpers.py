from prisma_graph.config import Credentials, load_config
from prisma_graph.deps import Deps
from prisma_graph.guard import WriteGuard

FULL_ENV = {"JENKINS_USERNAME": "u", "JENKINS_TOKEN": "t", "GITHUB_TOKEN": "g"}


def make_deps(env=None, dry_run=True, allow=()):
    return Deps(
        config=load_config(),
        credentials=Credentials.from_env(FULL_ENV if env is None else env),
        guard=WriteGuard(dry_run=dry_run, allow=allow),
        sleep=lambda s: None,
    )
