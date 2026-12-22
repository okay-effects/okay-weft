---
name: weft
description: Run, inspect and use language models with the Weft language (okay-weft) - choose or serve a local model, run one prompt, or hand a hard problem to the inference graph (a planner model, small models and exact tools, over a command or an MCP door). Use when the task is to run a model without Python, to serve a local model through an OpenAI-compatible API, to solve a problem with small local models and exact arithmetic, or to read a model script.
---

# Weft

Weft is a small language for running language models. Models, kernels and backends are effects and handlers; everything
is reached through the `weft` command (and, for the inference graph, an MCP server).

Build once with `sbt app/compile`; then the launcher `bin/weft` (it caches the classpath). Work inside the okay-weft
checkout, or set `WEFT_ROOT` to it.

## What works today

### Run and serve a model

- `weft models` lists the runnable models of the local HuggingFace cache (4-bit Qwen3, Qwen2, Qwen3.5, Qwen3.6 MoE, Qwen4).
- `weft run <model> <prompt> [--max N] [--no-think]` answers one prompt.
- `weft serve <model> [--port N]` starts an OpenAI-compatible server (`/v1/models`, `/v1/chat/completions`, streaming, tool
  calls, `temperature`/`top_p`/`top_k`/`seed`). It is plain HTTP: there is NO MCP on this port. Do not start a second one if it
  already runs. Behind the okay-mlx gateway the same models are named `weft/<repo>`.
- `weft chat <model>` is the interactive shell: `/models`, `/use`, `/clear`, `/think`, `/temp`, `/tokens`, `/help`.
- `weft bench` compares speed with mlx-scala. `weft families` lists the model families.
- `weft skill install [dir]` links this skill into an agent's skills directory (default `~/.agents/skills`);
  `weft skill status` says whether it is in place.

### The inference graph: hand over a problem (command or MCP)

A problem is split into small steps (nodes) that small local models and exact tools carry out, level by level, with bounded
contexts. Only short structured results come back; the whole reasoning of every node stays on disk
(`~/.cache/weft/graphs/<run>/`) until you ask for it. Use it when a problem needs exact arithmetic, counting or a
simulation that a model would slip on, or when you want small local models to do the reading and a machine to do the sums.
It needs a running model endpoint (an okay-mlx gateway or `weft serve`); `ORCH_*` environment variables tune it (see SPEC §17).

Command line: `weft graph solve "<problem>"`, `weft graph plan "<problem>"` (the plan only, JSON), `weft graph run <plan.json>`,
`weft graph show <run>`, `weft graph runs`; `--planner <endpoint> <model>` and `--exec <endpoint> <model>` choose the models,
`--tokens N` the budget.

MCP (stdio): register `bin/weft graph mcp` as an MCP server, for example
`{"command": "/path/to/okay-weft/bin/weft", "args": ["graph", "mcp"]}`. It lists `loop_solve` and `loop_status`
alone (call `loop_solve` first for any task with a number or a choice); the orchestrator's `graph_*` tools below are
listed only with `WEFT_DOOR_GRAPH=1` in the server's environment (offered both, an agent polled `graph_status` for
30 minutes on a puzzle the loop solves in one call). Tools:

- `graph_info` - how the graph works, the plan's JSON format, the rules the engine keeps. Read it once before writing a plan.
- `graph_solve {problem, tokens?, wait_seconds?}` - the local planner model writes a plan, the engine runs it. Returns the
  answer, tokens, each node's result - or a run id when it takes longer than `wait_seconds` (then `graph_status`).
- `graph_plan {problem}` - only the plan the planner would write; read it, change it, run it with `graph_run`.
- `graph_run {plan, problem, tokens?, wait_seconds?}` - run a plan YOU wrote (you are the orchestrator). Node kinds: derive,
  check, merge, assume, answer (exactly one answer node, last). `how`: `model` (a small model does the goal), `calc` (the goal
  is an exact arithmetic expression over the deps, written `$id`), `vote` (majority or median of the deps), `pick`. A plan of
  only `calc` and `pick` nodes needs no model at all and is exact (rational arithmetic).
- `graph_status {run}`, `graph_recall {run, node}` (the whole reasoning of one node, when a result is doubtful),
  `graph_runs`.
- `loop_solve {problem, wait_seconds?}` - the loop of specs/loop.md: the task as typed data, validated,
  hypotheses checked, an analysis; returns the answer with its reasons and the trace's directory, or a run id
  (then `loop_status {run}`). Prefer it for word problems with numbers, tables and named rules.

How to use it well: let the model read the problem and choose the formula, let `calc` do ALL the arithmetic; a node that is
`Refuted` or `Failed` is looked into with `graph_recall` before the answer is trusted.

## The Workshop (`bin/weft workshop mcp`, stdio)

Change a model without being able to break the live one. A draft is the recipe of a model as JSON (derive / patch / program); tools:
`workshop_info` (read first), `workshop_check`, `workshop_commit` (a version = its content's hash), `workshop_run` (one question, in a child
process with a time and heap budget), `workshop_compare` (draft vs a reference model on a suite; numbers are logged),
`workshop_promote` (an alias moves only if the owner's gate allows: `live` needs a no-worse compare, a `program` also the owner's
approval), `workshop_rollback`, `workshop_aliases`, `workshop_log`. You cannot approve and cannot choose the policy: the owner does,
with `weft workshop approve <version>` and `WEFT_WORKSHOP_OWNERS`. Keep drafts under free aliases such as `try-1`. A promoted alias is a model name on the okay-mlx gateway: `weft/@try-1` (a session keeps the version it began with; a new session gets the new target).

## Not built yet (do not promise these to the user)

- An MCP door on `weft serve`. Models are listed and run through the okay-mlx gateway's `/mcp` (`models`, `model_run`,
  beside `status`, `lessons_*`, `workshop_create`, `workshop_jobs`); the graph door above is Weft's own.
- The typed "loop" (a model of the task as data, hypotheses, checks, analysis; `specs/loop.md`) is in development in
  `graph/.../loop/`; it is not on the MCP door yet.

## Rules

- Draft work stays in the sandbox; never promote to fix a failing check (when the Workshop exists).
- A remote script may only use effects; do not add `extern` declarations on its behalf.
- Never start a model server beside a running one for the same model: ask the gateway (`/admin/status`) first.
