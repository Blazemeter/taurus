"""Configuration and credentials for prisma_graph.

Configuration (models, job names, polling) comes from a YAML file with no secrets.
Credentials come only from environment variables and are never printed.
"""
from __future__ import annotations

import os
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, Dict, List, Optional

import yaml

DEFAULT_CONFIG_PATH = Path(__file__).with_name("config.yaml")


@dataclass(frozen=True)
class ModelSpec:
    """One node's model: "provider:model" plus extra init_chat_model kwargs."""

    model: str
    kwargs: Dict[str, Any] = field(default_factory=dict)
    api_key_env: Optional[str] = None


@dataclass(frozen=True)
class JenkinsConfig:
    url: str
    scan_job: str
    branch_builder_job: str
    master_job: str


@dataclass(frozen=True)
class GithubConfig:
    repo: str            # owner/name of the repository fix branches and PRs live in
    notes_prefix: str    # branch prefix for a notes-only PR (CVE-notes -> CVE-notes_YYYY-MM-DD)


@dataclass(frozen=True)
class ImageConfig:
    repository: str
    tag: str

    @property
    def ref(self) -> str:
        return f"{self.repository}:{self.tag}"


@dataclass(frozen=True)
class PollingConfig:
    queue_interval_s: int
    scan_interval_s: int
    scan_hung_after_s: int    # a scan still building this long after it started is hung
    queue_timeout_s: int      # stop waiting for a queued build to start


@dataclass(frozen=True)
class EvidenceConfig:
    # tool dir in the image -> the npm packages `bzt -install-tools` installs there
    # (bzt/modules/javascript.py; a test cross-checks these against the PACKAGE_NAME constants)
    npm_tool_dirs: Dict[str, List[str]]
    npm_simulation_timeout_s: int
    ubuntu_feed_workers: int            # concurrent feed lookups (the feed rate-limits; SKILL.md says ~4)
    ubuntu_feed_budget_s: int           # end the feed pass after this long; the rest is INCONCLUSIVE
    # the pre-PR re-check reuses a first-pass answer younger than this and asks again only older
    # and unresolved CVEs (a run with a branch build is past it, so every CVE is asked again)
    ubuntu_feed_recheck_max_age_s: int = 1800


@dataclass(frozen=True)
class FixesConfig:
    branch_prefix: str                 # CVE-fixes -> CVE-fixes_YYYY-MM-DD
    base: str                          # the ref fix branches start from
    test_command: List[str]            # the unit test suite, run in the worktree
    coverage_command: List[str]        # coverage run over bzt (only when bzt/**/*.py changed)
    coverage_report: List[str]
    test_timeout_s: int
    edit_agent_max_turns: int
    diff_budget_lines: int
    review_diff_budget_lines: int      # an accepted review change may touch at most this many lines


@dataclass(frozen=True)
class VerifyConfig:
    build_params: Dict[str, str]       # taurus-branch-builder parameters besides branch_name
    image_repo: str                    # where the branch builder pushes: <repo>:<branch lower>-<build>
    build_poll_s: int
    build_timeout_s: int               # give up waiting (the build is never aborted)


@dataclass(frozen=True)
class BaselineConfig:
    max_age_hours: int        # a baseline scan older than this is re-run (CVE feeds update daily)


@dataclass(frozen=True)
class Config:
    default_model: str
    temperature: Optional[float]   # None: never sent, the provider's default applies
    nodes: Dict[str, ModelSpec]
    jenkins: JenkinsConfig
    github: GithubConfig
    image: ImageConfig
    polling: PollingConfig
    baseline: BaselineConfig
    evidence: EvidenceConfig
    fixes: FixesConfig
    verify: VerifyConfig
    # USD per million tokens, per "provider:model": input, output, cache_read, cache_write
    prices: Dict[str, Dict[str, float]] = field(default_factory=dict)

    def model_for(self, node: str) -> ModelSpec:
        """The model configured for a node, falling back to default_model."""
        spec = self.nodes.get(node)
        if spec is not None:
            return spec
        return ModelSpec(model=self.default_model, kwargs=_with_temperature({}, self.temperature))


def _with_temperature(kwargs: Dict[str, Any], temperature: Optional[float]) -> Dict[str, Any]:
    """Add the global temperature unless the node set its own; never send a None value
    (some providers and reasoning modes reject a temperature, so `null` means "omit")."""
    if "temperature" not in kwargs and temperature is not None:
        kwargs["temperature"] = temperature
    return {k: v for k, v in kwargs.items() if v is not None}


def _parse_node(name: str, raw: Any, temperature: Optional[float]) -> ModelSpec:
    if isinstance(raw, str):
        return ModelSpec(model=raw, kwargs=_with_temperature({}, temperature))
    if isinstance(raw, dict) and isinstance(raw.get("model"), str):
        extra = {k: v for k, v in raw.items() if k not in ("model", "api_key_env")}
        return ModelSpec(model=raw["model"], kwargs=_with_temperature(extra, temperature),
                         api_key_env=raw.get("api_key_env"))
    raise ValueError(f"config: node '{name}' must be a 'provider:model' string or a mapping with 'model'")


def load_config(path: Optional[Path] = None) -> Config:
    path = Path(path) if path else DEFAULT_CONFIG_PATH
    with open(path, encoding="utf-8") as fh:
        raw = yaml.safe_load(fh) or {}

    temperature = raw.get("temperature")
    temperature = None if temperature is None else float(temperature)
    nodes = {name: _parse_node(name, spec, temperature) for name, spec in (raw.get("nodes") or {}).items()}
    return Config(
        default_model=raw["default_model"],
        temperature=temperature,
        nodes=nodes,
        jenkins=JenkinsConfig(**raw["jenkins"]),
        github=GithubConfig(**raw["github"]),
        image=ImageConfig(**raw["image"]),
        polling=PollingConfig(**raw["polling"]),
        baseline=BaselineConfig(**raw["baseline"]),
        evidence=EvidenceConfig(**raw["evidence"]),
        fixes=FixesConfig(**raw["fixes"]),
        verify=VerifyConfig(**raw["verify"]),
        prices={m: {k: float(v) for k, v in p.items()} for m, p in (raw.get("prices") or {}).items()},
    )


class MissingCredential(RuntimeError):
    pass


@dataclass(frozen=True)
class Credentials:
    """Secrets read from the environment. repr() never shows the values."""

    jenkins_username: Optional[str] = field(default=None, repr=False)
    jenkins_token: Optional[str] = field(default=None, repr=False)
    github_token: Optional[str] = field(default=None, repr=False)
    slack_bot_token: Optional[str] = field(default=None, repr=False)
    slack_channel_id: Optional[str] = field(default=None, repr=False)

    ENV_NAMES = {
        "jenkins_username": "JENKINS_USERNAME",
        "jenkins_token": "JENKINS_TOKEN",
        "github_token": "GITHUB_TOKEN",
        "slack_bot_token": "SLACK_BOT_TOKEN",
        "slack_channel_id": "SLACK_SPARTA_CHANNEL_ID",
    }

    @classmethod
    def from_env(cls, env: Optional[Dict[str, str]] = None) -> "Credentials":
        env = os.environ if env is None else env
        return cls(**{attr: (env.get(var) or None) for attr, var in cls.ENV_NAMES.items()})

    def missing(self, *attrs: str) -> list:
        """Env var names of the given credentials that are not set."""
        return [self.ENV_NAMES[a] for a in attrs if not getattr(self, a)]

    def require(self, *attrs: str) -> None:
        missing = self.missing(*attrs)
        if missing:
            raise MissingCredential("missing environment variable(s): " + ", ".join(missing))

    @property
    def jenkins_auth(self):
        self.require("jenkins_username", "jenkins_token")
        return (self.jenkins_username, self.jenkins_token)
