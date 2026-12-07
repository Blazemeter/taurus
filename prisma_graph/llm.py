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


def get_chat_model(config: Config, node: str) -> BaseChatModel:
    """The chat model configured for `node`."""
    from langchain.chat_models import init_chat_model

    spec = config.model_for(node)
    provider, name = split_model(spec.model)
    return init_chat_model(name, model_provider=provider, **build_kwargs(spec))
