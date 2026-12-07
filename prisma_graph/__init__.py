"""prisma_graph: the prisma-taurus CVE workflow as a LangGraph application.

Built alongside the prisma-taurus skill, which stays the production path until
this graph is verified. Model- and harness-neutral: no node depends on Claude
Code, and every LLM call goes through prisma_graph.llm.
"""
