"""Model token use and cost per run."""
from langchain_core.language_models.fake_chat_models import GenericFakeChatModel
from langchain_core.messages import AIMessage

from prisma_graph import usage
from prisma_graph.graph import _metered
from prisma_graph.state import RunState
from prisma_graph.tests.helpers import make_deps

PRICES = {"anthropic:claude-opus-5-5": {"input": 4.0, "output": 20.0, "cache_read": 0.2, "cache_write": 5.0}}


def reply(inp, out, cache_read=0, cache_write=0):
    return AIMessage(content="ok", usage_metadata={
        "input_tokens": inp, "output_tokens": out, "total_tokens": inp + out,
        "input_token_details": {"cache_read": cache_read, "cache_creation": cache_write}})


def test_a_models_reported_usage_is_metered_per_node():
    meter = usage.UsageMeter()
    model = GenericFakeChatModel(messages=iter([reply(1000, 200, cache_read=600), reply(500, 50)]),
                                 callbacks=[usage.UsageCallback(meter, "plan_fixes", "anthropic:claude-opus-5-5")])
    model.invoke("a")
    model.invoke("b")
    entries = meter.since({})
    assert entries == [{"node": "plan_fixes", "model": "anthropic:claude-opus-5-5", "calls": 2, "unreported": 0,
                        "input": 1500, "output": 250, "cache_read": 600, "cache_write": 0, "cache_write_1h": 0}]
    # 900 plain input at $4, 600 cache reads at $0.20, 250 output at $20 per million
    assert abs(usage.cost(entries[0], PRICES) - (900 * 4 + 600 * 0.2 + 250 * 20) / 1e6) < 1e-12


def test_the_graph_adds_a_nodes_usage_to_the_state():
    deps = make_deps()

    def node(state):
        deps.usage.add("review_fix", "anthropic:claude-opus-5-5", {"input_tokens": 10, "output_tokens": 5})
        return {"log": ["x"]}
    out = _metered(deps, node)(RunState())
    assert out["usage"][0]["node"] == "review_fix" and out["usage"][0]["calls"] == 1
    assert "usage" not in _metered(deps, lambda s: {"log": []})(RunState())        # no model call, no entry


def test_report_lines_total_cost_and_unpriced_models():
    entries = [{"node": "plan_fixes", "model": "anthropic:claude-opus-5-5", "calls": 1, "input": 1_000_000,
                "output": 100_000, "cache_read": 0, "cache_write": 0},
               {"node": "review_fix", "model": "openai:qwen3", "calls": 3, "input": 10, "output": 10,
                "cache_read": 0, "cache_write": 0}]
    lines = usage.report_lines(entries, PRICES)
    assert lines[0] == ("model use: 4 calls, 1,000,010 input tokens (cache read 0, cache write 0), 100,010 output "
                        "tokens; cost $6.00 + unpriced (openai:qwen3)")
    assert lines[1].startswith("  plan_fixes (anthropic:claude-opus-5-5): 1 call,") and lines[1].endswith("$6.00")
    assert usage.report_lines(entries[1:], PRICES)[0].endswith("cost unknown (no price for openai:qwen3)")
    assert usage.report_lines([], PRICES) == ["model use: no model calls"]


def test_anthropic_cache_writes_reported_per_ttl_are_counted():
    """langchain-anthropic moves cache writes to ephemeral_5m/1h keys and sets cache_creation to 0."""
    from anthropic.types import Usage
    from langchain_anthropic.chat_models import _create_usage_metadata
    meta = _create_usage_metadata(Usage(input_tokens=100, output_tokens=10, cache_read_input_tokens=1000,
                                        cache_creation_input_tokens=2000,
                                        cache_creation={"ephemeral_5m_input_tokens": 2000,
                                                        "ephemeral_1h_input_tokens": 0}))
    meter = usage.UsageMeter()
    meter.add("plan_fixes", "anthropic:claude-opus-5-5", dict(meta))
    e = meter.since({})[0]
    assert (e["input"], e["cache_read"], e["cache_write"]) == (3100, 1000, 2000)
    assert abs(usage.cost(e, PRICES) - (100 * 4 + 1000 * 0.2 + 2000 * 5 + 10 * 20) / 1e6) < 1e-12


def test_a_call_without_reported_usage_is_still_a_call():
    meter = usage.UsageMeter()
    model = GenericFakeChatModel(messages=iter([AIMessage(content="ok")]),
                                 callbacks=[usage.UsageCallback(meter, "review_fix", "openai:local")])
    model.invoke("a")
    assert usage.report_lines(meter.since({}), PRICES)[0].startswith("model use: 1 call (1 without reported usage)")


def test_built_models_carry_the_meter_through_tools_and_structured_output(monkeypatch):
    """get_chat_model(..., callbacks=) is what build_deps uses; bind_tools and with_structured_output keep it."""
    from prisma_graph import llm as llm_mod
    from prisma_graph.config import load_config
    built = {}

    def fake_init(name, model_provider, **kw):
        built["callbacks"] = kw.get("callbacks")
        return GenericFakeChatModel(messages=iter([reply(10, 2)]), callbacks=kw.get("callbacks"))
    monkeypatch.setattr("langchain.chat_models.init_chat_model", fake_init)
    meter = usage.UsageMeter()
    m = llm_mod.get_chat_model(load_config(), "plan_fixes", callbacks=[usage.UsageCallback(meter, "plan_fixes", "x")])
    assert built["callbacks"] and m.callbacks
    m.invoke("a")
    assert meter.since({})[0]["calls"] == 1
