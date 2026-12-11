"""Model factory: the only place prisma_graph touches an LLM provider.

Nodes ask for a model by node name; the provider and model come from config.yaml
and are resolved through LangChain's provider-neutral init_chat_model. No node
imports a vendor SDK, so swapping Claude for another model is a config change.
"""
from __future__ import annotations

import os
from typing import Optional

from langchain_core.language_models import BaseChatModel

from prisma_graph.config import Config, ModelSpec


def split_model(model: str) -> tuple:
    """'provider:model' -> ('provider', 'model'). The provider part is required."""
    provider, sep, name = model.partition(":")
    if not sep or not provider or not name:
        raise ValueError(f"model '{model}' must be written 'provider:model'")
    return provider, name


def build_kwargs(spec: ModelSpec, env: Optional[dict] = None) -> dict:
    """init_chat_model keyword arguments for a spec, with the API key resolved from env."""
    env = os.environ if env is None else env
    kwargs = dict(spec.kwargs)
    if spec.api_key_env:
        key = env.get(spec.api_key_env)
        if not key:
            raise RuntimeError(f"model {spec.model}: environment variable {spec.api_key_env} is not set")
        kwargs["api_key"] = key
    return kwargs


def get_chat_model(config: Config, node: str, callbacks: Optional[list] = None) -> BaseChatModel:
    """The chat model configured for `node`; `callbacks` (e.g. the usage meter) ride on every call,
    including through bind_tools and with_structured_output."""
    from langchain.chat_models import init_chat_model

    spec = config.model_for(node)
    provider, name = split_model(spec.model)
    extra = {"callbacks": callbacks} if callbacks else {}
    return init_chat_model(name, model_provider=provider, **build_kwargs(spec), **extra)


def _json_from_text(text: str) -> dict:
    """The JSON object in a model's text answer: a ```json fence if there is one, otherwise the
    longest JSON object found anywhere in the text. Prose around it may contain braces of its
    own (`${RBENV_ROOT}`, `{a}`), so every `{` is tried, not just the first."""
    import json
    import re
    fenced = re.search(r"```(?:json)?\s*(\{.*?\})\s*```", text, re.DOTALL)
    if fenced:
        try:
            return json.loads(fenced.group(1))
        except ValueError:
            pass
    decoder, best = json.JSONDecoder(), None
    for at in (m.start() for m in re.finditer(r"\{", text)):
        try:
            obj, end = decoder.raw_decode(text, at)
        except ValueError:
            continue
        if isinstance(obj, dict) and (best is None or end - at > best[0]):
            best = (end - at, obj)
    if best is None:
        raise ValueError("no JSON object in the answer")
    return best[1]


def _unreachable(exc: BaseException) -> bool:
    """A timeout or a connection failure (any provider's client), not an answer the model gave."""
    seen = set()
    while exc is not None and id(exc) not in seen:
        seen.add(id(exc))
        if isinstance(exc, (TimeoutError, ConnectionError)) or any(
                word in type(exc).__name__ for word in ("Timeout", "Connection", "ConnectError")):
            return True
        exc = exc.__cause__ or exc.__context__
    return False


def structured(model, schema, messages):
    """Ask `model` for an answer matching the pydantic `schema`.

    Uses the provider's native structured output when it has one; otherwise (or if that
    fails) asks for plain JSON and validates it. Either way the result is validated against
    `schema`, so a model that answers badly raises instead of being trusted.
    """
    errors = []
    for kwargs in ({"method": "json_schema"}, {}):     # provider-native JSON schema first, then tool calling
        try:
            result = model.with_structured_output(schema, **kwargs).invoke(messages)
            return result if isinstance(result, schema) else schema.model_validate(result)
        except Exception as exc:  # noqa: BLE001 - e.g. a provider 400 for this method: try the next one
            if _unreachable(exc):
                raise          # another method would wait just as long: a slow model costs one timeout, not three
            errors.append(f"{kwargs or 'default'}: {type(exc).__name__}: {exc}"[:200])
    import json
    try:
        reply = model.invoke(list(messages) + [(
            "human", "Answer with one JSON object only, matching this JSON schema:\n"
                     + json.dumps(schema.model_json_schema()))])
        content = reply.content if isinstance(reply.content, str) else "".join(
            part.get("text", "") for part in reply.content if isinstance(part, dict))
        return schema.model_validate(_json_from_text(content))
    except Exception as exc:  # noqa: BLE001 - report every attempt, not only the last one
        raise ValueError(f"no valid structured answer ({'; '.join(errors)}; text: {type(exc).__name__}: {exc})") from exc
