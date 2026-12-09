import ast
import pathlib

import pytest

from prisma_graph.config import ModelSpec, load_config
from prisma_graph.llm import build_kwargs, get_chat_model, split_model


def test_split_model():
    assert split_model("anthropic:claude-opus-5-5") == ("anthropic", "claude-opus-5-5")
    assert split_model("openai:org/model:tag") == ("openai", "org/model:tag")


@pytest.mark.parametrize("bad", ["claude-opus", ":x", "openai:"])
def test_split_model_rejects_missing_provider(bad):
    with pytest.raises(ValueError):
        split_model(bad)


def test_api_key_resolved_from_named_env_var():
    spec = ModelSpec(model="openai:m", kwargs={"base_url": "http://h/v1"}, api_key_env="LOCAL_KEY")
    assert build_kwargs(spec, env={"LOCAL_KEY": "k"}) == {"base_url": "http://h/v1", "api_key": "k"}
    with pytest.raises(RuntimeError):
        build_kwargs(spec, env={})


VENDOR_MODULES = ("anthropic", "openai", "claude_agent_sdk", "langchain_anthropic", "langchain_openai")


def _imported_modules(path):
    tree = ast.parse(path.read_text())
    for node in ast.walk(tree):
        if isinstance(node, ast.Import):
            yield from (alias.name for alias in node.names)
        elif isinstance(node, ast.ImportFrom) and node.module:
            yield node.module


def test_no_vendor_sdk_imported_outside_llm_module():
    """Only prisma_graph/llm.py may reach a model provider (model/harness neutrality)."""
    package = pathlib.Path(__file__).resolve().parents[1]
    for f in package.rglob("*.py"):
        if ".venv" in f.parts or f.name == "llm.py" or "tests" in f.parts:
            continue
        for module in _imported_modules(f):
            assert module.split(".")[0] not in VENDOR_MODULES, f"{f.relative_to(package)} imports {module}"


def test_get_chat_model_builds_the_configured_model_offline(monkeypatch):
    monkeypatch.setenv("TEST_ANTHROPIC_KEY", "not-a-real-key")
    config = load_config()
    config.nodes["reviewer"] = ModelSpec(model="anthropic:claude-test-model",
                                         kwargs={"temperature": 0}, api_key_env="TEST_ANTHROPIC_KEY")
    model = get_chat_model(config, "reviewer")
    assert type(model).__name__ == "ChatAnthropic"
    assert model.model == "claude-test-model"


def test_structured_stops_at_a_timeout_instead_of_trying_every_method():
    import pytest
    from pydantic import BaseModel
    from prisma_graph.llm import structured

    class Answer(BaseModel):
        x: int

    class APITimeoutError(Exception):
        pass

    calls = []

    class Slow:
        def with_structured_output(self, schema, **kwargs):
            outer = self
            class R:
                def invoke(self, messages):
                    calls.append(kwargs)
                    raise APITimeoutError("Request timed out.")
            return R()

        def invoke(self, messages):
            calls.append("text")
            raise AssertionError("not reached")

    with pytest.raises(APITimeoutError):
        structured(Slow(), Answer, [("human", "q")])
    assert calls == [{"method": "json_schema"}]
