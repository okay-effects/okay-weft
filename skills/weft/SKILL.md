---
name: weft
description: Run, inspect, develop and safely change language models with the Weft language (okay-weft). Use when the task is to choose or serve a model, read or write a model script, type-check, trace, compare, version or roll back a model, or to run a model without Python.
---

# Weft

Weft is a small language for running language models. Models, kernels and backends are effects and
handlers; everything is reached through the `weft` command or the MCP server `weft serve`.

## Use

Build once with `sbt app/compile`; then the launcher `bin/weft` (it caches the classpath).

- `weft models` lists the runnable models of the local HuggingFace cache (4-bit Qwen3, Qwen2, Qwen3.5, Qwen3.6 MoE).
- `weft run <model> <prompt> [--max N] [--no-think]` answers one prompt.
- `weft serve <model> [--port N]` starts an OpenAI-compatible server (`/v1/models`, `/v1/chat/completions`,
  streaming, tool calls, `temperature`/`top_p`/`top_k`/`seed`). Do not start a second one if it already runs.
- `weft chat <model>` is the interactive shell: `/models`, `/use`, `/clear`, `/think`, `/temp`, `/tokens`, `/help`.
- `weft bench` compares speed with mlx-scala.

Planned, not implemented yet: `/fork`, `/check`, `/run`, `/trace`, `/compare`, `/promote`, `/rollback`, `/history`
(the Workshop below) and the MCP door.

## Change a model safely

1. `fork` the model into a draft. Never edit the alias the agent itself runs on.
2. `edit`, then `check` (types, shapes, laws) and `run` in the sandbox; use `trace` to debug.
3. `compare` against the reference or the current version.
4. `propose` makes an immutable version; `promote` switches the alias only after the gate passes.
   Ask the user before promoting anything that adds native code.
5. `rollback` returns an alias to an earlier version.

## Rules

- Draft work stays in the sandbox; never promote to fix a failing check.
- A remote script may only use effects; do not add `extern` declarations on its behalf.
