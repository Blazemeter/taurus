import pytest

from prisma_graph.config import Credentials, MissingCredential, load_config


def test_packaged_config_loads():
    cfg = load_config()
    assert cfg.default_model.count(":") >= 1
    assert cfg.image.ref == "blazemeter/taurus:unstable"
    assert cfg.jenkins.scan_job == "prisma-cloud-ondemand-scan"


def test_node_falls_back_to_default_model():
    cfg = load_config()
    spec = cfg.model_for("some_node_not_configured")
    assert spec.model == cfg.default_model
    assert spec.kwargs == {}          # the packaged config sends no temperature (claude-opus-5-5 rejects it)


def test_node_overrides(tmp_path):
    path = tmp_path / "c.yaml"
    path.write_text(
        "default_model: anthropic:m\n"
        "nodes:\n"
        "  a: openai:x\n"
        "  b: {model: 'openai:y', base_url: 'http://h/v1', api_key_env: K}\n"
        "jenkins: {url: u, scan_job: s, branch_builder_job: b, master_job: m}\n"
        "github: {repo: o/r, notes_prefix: n}\n"
        "image: {repository: r, tag: t}\n"
        "polling: {queue_interval_s: 1, scan_interval_s: 1, scan_hung_after_s: 1, queue_timeout_s: 1}\n"
        "baseline: {max_age_hours: 24}\n"
        "evidence: {npm_tool_dirs: {}, npm_simulation_timeout_s: 1, ubuntu_feed_workers: 1, ubuntu_feed_budget_s: 1}\n"
        "fixes: {branch_prefix: b, base: origin/master, test_command: [t], coverage_command: [c], coverage_report: [r],"
        " test_timeout_s: 1, edit_agent_max_turns: 1, diff_budget_lines: 1, review_diff_budget_lines: 1}\n"
        "verify: {build_params: {}, image_repo: r, build_poll_s: 1, build_timeout_s: 1}\n"
    )
    cfg = load_config(path)
    assert cfg.model_for("a").model == "openai:x"
    b = cfg.model_for("b")
    assert b.model == "openai:y"
    assert b.kwargs == {"base_url": "http://h/v1"}   # no temperature configured: none sent
    assert b.api_key_env == "K"


def test_credentials_never_in_repr():
    creds = Credentials.from_env({"JENKINS_USERNAME": "user1", "JENKINS_TOKEN": "s3cret", "GITHUB_TOKEN": "ghp_x"})
    text = repr(creds)
    assert "s3cret" not in text and "ghp_x" not in text and "user1" not in text


def test_missing_credentials_named():
    creds = Credentials.from_env({"JENKINS_USERNAME": "u", "JENKINS_TOKEN": ""})
    assert creds.missing("jenkins_username", "jenkins_token", "github_token") == ["JENKINS_TOKEN", "GITHUB_TOKEN"]
    with pytest.raises(MissingCredential):
        creds.jenkins_auth


def _write_config(tmp_path, head):
    path = tmp_path / "c.yaml"
    path.write_text(
        head +
        "jenkins: {url: u, scan_job: s, branch_builder_job: b, master_job: m}\n"
        "github: {repo: o/r, notes_prefix: n}\n"
        "image: {repository: r, tag: t}\n"
        "polling: {queue_interval_s: 1, scan_interval_s: 1, scan_hung_after_s: 1, queue_timeout_s: 1}\n"
        "baseline: {max_age_hours: 24}\n"
        "evidence: {npm_tool_dirs: {}, npm_simulation_timeout_s: 1, ubuntu_feed_workers: 1, ubuntu_feed_budget_s: 1}\n"
        "fixes: {branch_prefix: b, base: origin/master, test_command: [t], coverage_command: [c], coverage_report: [r],"
        " test_timeout_s: 1, edit_agent_max_turns: 1, diff_budget_lines: 1, review_diff_budget_lines: 1}\n"
        "verify: {build_params: {}, image_repo: r, build_poll_s: 1, build_timeout_s: 1}\n"
    )
    return load_config(path)


def test_temperature_is_omitted_when_not_configured(tmp_path):
    cfg = _write_config(tmp_path, "default_model: anthropic:m\nnodes: {a: 'openai:x'}\n")
    assert cfg.model_for("unlisted").kwargs == {}
    assert cfg.model_for("a").kwargs == {}


def test_node_can_drop_the_global_temperature(tmp_path):
    cfg = _write_config(tmp_path, "default_model: anthropic:m\ntemperature: 0\n"
                                  "nodes: {r: {model: 'openai:o', temperature: null}}\n")
    assert cfg.model_for("r").kwargs == {}
    assert cfg.model_for("other").kwargs == {"temperature": 0.0}


def test_parse_time_keeps_the_offset_with_nanoseconds():
    from prisma_graph.clients import parse_time
    assert parse_time("2026-12-03T12:49:23.492301091Z").isoformat() == "2026-12-03T12:49:23.492301+00:00"
    assert parse_time("2026-12-03T12:58:39.236411Z").isoformat() == "2026-12-03T12:58:39.236411+00:00"
    assert parse_time("2026-12-03T12:58:39+02:00").isoformat() == "2026-12-03T12:58:39+02:00"
    assert parse_time("2026-12-03T12:58:39").tzinfo is not None
