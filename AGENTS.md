# okay-weft: guide for coding agents

Weft is a language for running language models: effects and handlers down to a thin line of native
`extern` functions. Read [README.md](README.md) (the picture) and [SPEC.md](SPEC.md) (the contract) first;
the vocabulary is the okay-effects family's (`../okay-effects/CONCEPT.md`).

## Rules

- SPEC.md is the contract. Code that differs from it is a bug, or the spec is changed in the same commit.
- The core has no tensor operation, no backend, no model. Those are libraries. Never add one to the core.
- Real resources only in handlers; programs ask operations. A remote script or an agent's draft never
  declares an `extern`.
- Multi-shot is never replay.
- Implementation language: Scala 3 (scala-cli or sbt). No Python in this repository; scripts are
  scala-cli reusing our libraries.
- Wrap code lines longer than 120 characters. Everything here is written in English.
- Commit and push each change without asking (once a remote exists).
- Reuse our libraries first: okay-simple, okay-scala, okay-datalog, mlx-scala, okay-mlx, okay-llm.

## Build and test

- `sbt test` runs everything; modules: `core` (no native code), `mlxBackend`, `models`, `organs`, `organsEngines`, `organsModel`, `organsBench` (specs/organs.md),
  `app` (real models; needs the
  MLX native libs, `MLX_SCALA_LIB`, and the 4-bit Qwen models in the HuggingFace cache), `inlay`, `llmBridge`.
- One suite, whatever its module: `sbt "jvm/testOnly weft.steps.StepsSuite"`; `jvm` is every module without Native.
  okay-mlx's `code_check` works by it: compiles, runs the tests that reach your edits, and names those it does not run
  because they load a model. Call it before you commit.
- A change to an operation: the reference first, then MLX, and an agreement test in `MlxSuite`.
- MLX streams belong to the thread that made them: load and run a model on one thread (see `WeftBackend`).

## symdex (2026-12-28)

- Who calls, implements or uses a symbol, and which tests to run after a change: ask symdex, not grep: it
  knows unqualified calls, overloads and dispatch. Text, comments, JSON, scripts: grep. MCP `symdex`, or
  `~/.symdex/current/symdex/bin/symdex` with `references query=GrammarMode.next callers=true`,
  `query 'goal=tests_for(@GrammarMode.next, T)'`.
- The index follows the last JVM compile of THIS checkout: `sbt Test/compile`; a worktree needs its own.
  The MCP entry is each machine's own: `claude mcp add -s local symdex -- <symdex> serve --root <checkout> --lean`.
