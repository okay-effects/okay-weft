# okay-weft

**Weft** is a small language for running language models. A model is a script; the runtime, the
kernels and the standard library are all written in the language itself, down to a thin line of
external native functions.

In weaving, the *warp* is the fixed thread (the weights) and the *weft* is the thread that passes
through it (the activations).

## The core: three things

1. **Effects**: declared operations with typed signatures (`Tensor`, `Device`, `Load`, ...).
2. **Handlers**: programs in Weft that give an effect its meaning.
3. **`extern`**: a typed declaration of a native function (C ABI). The only place where code outside
   Weft is reached.

Plus types (scalars, tensors with dtype, symbolic shape and layout) and graphs as data. The core has
no `matmul`, no `attention`, no VM. Everything else is an effect or a handler in a library.

## Everything is an effect, and every effect has a handler

A model script uses a high-level effect. A handler gives it meaning by using lower effects, until a
handler calls an `extern`:

```
effect Tensor:                                   -- what a model asks for
  matmul[T](a: Tensor[T, M, K], b: Tensor[T, K, N]): Tensor[T, M, N]
  softmax[T](x: Tensor[T, ..S], axis: Int): Tensor[T, ..S]

effect Device:                                   -- the "virtual machine"
  alloc(dtype, shape): Buf
  launch(kernel: Kernel, args: List[Buf]): Unit
  copy(src: Buf, dst: Buf): Unit
  sync(): Unit

handler matmulRef: Tensor.matmul = sum(k)(a(m, k) * b(k, n))        -- reference, pure Weft
handler matmulMetal: Tensor.matmul[f16] =                           -- kernel, via Device
  launch(metal_matmul_f16, a, b, out = alloc(f16, (M, N)))
handler deviceMetal: Device = ...extern metal_launch(...)           -- the only native call
```

- The **VM** is the `Device` effect and its handler. A new backend is a new `Device` handler.
- A **kernel** is a handler for a `Tensor` operation that uses `Device`, or an `extern` directly.
- The **reference** is a handler written in pure Weft. It is the oracle: every kernel handler is
  tested against it, and it is the fallback when no kernel is installed.
- **Fusion** and other optimizations are handlers over a graph of `Tensor` operations: they collect
  the operations, rewrite the graph, then forward it to the next handler.
- **Selection** of a handler by backend, dtype or shape is handler composition with a guard; the
  first handler whose guard holds wins.

Handlers stack: `model | trace | fuse | matmulMetal | deviceMetal`. Tracing, auditing, caching and
recording are handlers too, with no change to the model or the kernels.

## What is a library, not the core

| Direction | How it is added |
|---|---|
| New operation | an effect operation + a reference handler |
| New fast kernel | a handler, in a separate package |
| New backend | a `Device` handler (and kernels over it) |
| New dtype or quantization | a type declaration + conversion handlers |
| New optimization | a handler over graphs |
| New model | a script over `Tensor` and friends, in the library or a remote repository |
| Weights format, tokenizer, sampler | effects with handlers |

## Staging: handlers run on graphs, not on elements

A handler for `matmul` is called once per operation, not once per number. A model script builds a
graph of effect calls; handlers rewrite and run that graph. The per-element work is inside the
`extern` kernels. This is what keeps the language high-level without paying interpretation cost per
scalar.

## Layers

1. **Core**: effects, handlers, `extern` with a C ABI over tensor descriptors (pointer, dtype,
   shape, strides), types, graphs.
2. **`weft-std`**: the `Tensor`, `Device`, `Load` effects and reference handlers; ~30 operations.
3. **Backend packages**: `Device` handlers and kernel handlers over native libraries.
4. **DSL** (Scala 3): blocks, repeated layers, parametrized architectures, compiled to graphs.
5. **Model library**: Llama, Qwen, Mistral, Gemma, DeepSeek-MoE, Mamba, each in tens of lines.
6. **Remote scripts**: a script plus weights (safetensors/GGUF) fetched by hash.
7. **Agent layer**: `Model`, `Workshop`, `Check` effects, versions and aliases (the Workshop is built as `weft workshop mcp`: versions, aliases, a log, drafts in a sandbox, compare, a gate; `Model`/`Check` as language effects are still design; see `specs/agent-door.md`), `weft serve` (OpenAI API) and the MCP door of the inference graph (`weft graph mcp`, built).
8. **`weft` shell**: the minimal reference agent, an interactive shell whose commands are effects.
9. **Resources and symbolic part**: `Store`, `Cache`, `Budget`, placement policy; `Logic`, `Solve`, `Constrain`.

## Agents are part of the language

Weft defines, in the same way (effects and handlers), everything an agent needs, so any agent can run
on any model and can build models in Weft itself.

**Weft as a model server.** `weft serve` exposes the installed models through standard doors: an
OpenAI-compatible HTTP API (MCP: the inference graph's door `weft graph mcp` and the Workshop's `weft workshop mcp`; model tools live in the okay-mlx gateway). Any agent (okay-agent, opencode, Claude Code, your own) connects
to it, lists the models, picks one, and works. An agent written in Weft uses the same effects
directly:

```
effect Model:                              -- using models
  list(): List[ModelRef]
  load(ref: ModelRef): Session
  generate(s: Session, prompt: Prompt, sampler: Sampler): Stream[Token]

effect Workshop:                           -- developing models, from inside the agent
  fork(ref: ModelRef): Draft               -- a private copy of a model's source
  edit(d: Draft, change: Patch): Draft     -- source is data, so a patch is data
  check(d: Draft): Report                  -- types, shapes, laws
  run(d: Draft, input: Prompt): Trace      -- in a sandbox, with traces of every operation
  compare(d: Draft, against: ModelRef, suite: Suite): Diff   -- numbers vs the reference or another version
  propose(d: Draft): Version               -- becomes an immutable version, not yet in use
  promote(v: Version, alias: Alias): Unit  -- the only call that changes what runs
  rollback(alias: Alias, to: Version): Unit
```

**Versions.** A model is a content-addressed bundle: the graph, its handlers, references to the
weights (by hash). A version never changes. What an agent uses is an **alias** (`main`, `fast`)
pointing to a version, like a git branch. `promote` swaps the alias atomically, `rollback` swaps it
back, and the whole history of aliases and diffs is an append-only log.

**Safe development.** An agent developing a model never touches the model it runs on:

- A `Draft` runs in its own **sandbox**: a separate handler stack with a memory and time budget, so a
  broken draft cannot crash or slow the live model.
- Debugging uses handlers: trace every operation, capture activations, compare each op with the
  reference handler, replay a failing run. None of this changes the model.
- `promote` passes a **gate** chosen by the one who runs the server, not by the agent: a suite of
  checks that must pass (numeric equality with the reference, an eval set, a speed bound), and
  optionally a human or a policy approval (okay-guard). A new `extern`, that is native code, always
  needs approval; a draft written in pure Weft handlers can be promoted by a passing gate alone.
- Running sessions keep the version they started with; new sessions get the new alias target.

**The language is readable by agents.** Programs, graphs, effects and handlers are data, so an agent
can read the standard library, type-check an edit, ask for the shape of a tensor, or explain a
failing law without a separate toolchain. The compiler, the checker and the test runner are
themselves effects (`Check`, `Run`), served over the same MCP door (design, not built).

## `weft`: the standard minimal agent and shell

The distribution includes one small reference agent, written in Weft, that is an interactive
command shell for the language. It is the default way to use everything above, and the smallest
example of an agent on Weft.

```
$ weft
weft> /models                      list models and aliases
weft> /use qwen3-0.6b              choose the model this shell talks to
weft> explain what RMSNorm does   a plain line goes to the chosen model
weft> /fork main                   start a draft of the model
weft> /edit                        the model (or you) changes the draft source
weft> /check   /run   /trace       type-check, run in the sandbox, see every operation
weft> /compare main                numbers against another version or the reference
weft> /promote main                pass the gate, switch the alias
weft> /rollback main               back to the previous version
weft> /history                     the log of versions and aliases
```

- **Commands are effects.** Each built-in command is a call of an effect from `Model`, `Workshop`
  or `Check`; the shell only parses the line and forwards it. Adding a command to the shell means
  declaring an effect and a handler, never changing the shell.
- **The agent loop is a Weft program.** It reads a line, runs a command, or sends text to the
  chosen model with the same effects offered as **tools**. So the model can call `/check` or
  `/compare` itself while helping with a draft, and the user can type the same commands by hand.
- **Any model.** `/use` takes any model the server has: a local Weft model, or a model reached
  through the `Model` effect with another handler (a remote API, another Weft server). The shell
  never depends on which one.
- **Modes.** The shell starts read-only: it can list, run and compare. `Workshop` writes act on
  drafts only. `/promote` and anything native need the gate and approval described above; the mode
  and the gate are set by whoever runs the shell.
- **Other agents are equal.** The shell is one client of `weft serve`; a different agent uses the
  same doors and effects and gets the same commands as tools.
- **Exit** is end of input (Ctrl-D); there is no quit command.

## Independent of okay-mlx, integrated with it

Weft and okay-mlx are separate projects. Neither contains the other, and neither needs the other to
work.

- **Weft alone** runs on any platform. The reference handlers are pure Weft, so a model runs with no
  native code at all (slowly); a portable CPU backend (plain C or Rust, SIMD where present) is the
  first real `Device` handler; WebGPU, CUDA and others are further packages. The language
  implementation is Scala 3 and targets the JVM, Scala Native and Scala.js.
- **okay-mlx** keeps serving its own models and gateway without Weft.
- **The integration is two small packages, owned by neither core:**
  - `okay-weft-mlx`: a `Device` handler and kernel handlers over MLX (via mlx-scala), so a Weft
    model runs at MLX speed on Apple silicon;
  - a `Model` handler either way: Weft can use an okay-mlx gateway as a model (`/use` a model served
    by okay-mlx), and okay-mlx can list and serve a Weft model through the OpenAI door.
- A model script is the same everywhere. Which backend runs it is chosen by the handler stack of the
  one who runs it, so moving from a laptop's CPU to MLX to a GPU server changes the stack, not the
  script.

## A skill for any agent

Weft is offered to agents as a skill in the Agent Skills format (`skills/weft/SKILL.md`, tied to no
agent), plus the MCP door:

- The skill lives in this repository, versioned together with the language, so its instructions always
  match the commands and effects of the same release. `weft skill install` links it for the agent.
- Installing the skill is linking one folder into the agent's skills directory
  (`~/.agents/skills/weft`); the skill tells the agent how to use the `weft` command and the MCP
  tools, and how to change a model safely.
- An agent that supports MCP but not skills points at `weft graph mcp` for the inference graph (built); MCP tools for
  running models and the Workshop are not built (`specs/agent-door.md`), and `weft serve` speaks only the OpenAI API.
- An agent that supports neither can still use the OpenAI-compatible door as a plain model.
- The `weft` command works without any agent at all; the skill is only instructions, not code.

## Persistent caches, context policies, RAG

Caches persist by default: KV pages are stored on disk, content-addressed by model version and token
prefix, shared between sessions of one namespace, and rebuilt from the session log if lost. Persistence
is a policy value (`on`, `off`, `ttl`), not another code path; a private or sandbox session turns it
off. What enters the context window is a policy too: sliding window, pinned parts, summarization,
named contexts, merging retrieved chunks, any of them written in Weft and aware of the cache (a policy
that keeps a stable prefix keeps the hits). Retrieval (RAG) is the `Retrieve` effect: indexes are
versioned data, handlers cover brute force, native approximate search, remote stores and symbolic
fact bases, and any hybrid, rerank or multi-hop strategy is a stack of handlers. See SPEC.md §10.5–10.7.

## Neural and symbolic, the same way

The symbolic half of a neuro-symbolic system (Datalog, SAT/SMT, provers, planners, grammars, fact
bases) is a set of effects (`Logic`, `Solve`, `Constrain`) with handlers, under the same rules as the
tensor half: reference handlers in pure Weft, fast ones over native solvers via `extern`, selection by
guard, interception and audit, budgets, versioned rules. The model reads words into terms and is held
to a grammar or a rule set while it generates; the engine answers exactly, with a proof; search,
beam and backtracking are one `Choose` with copy-on-write caches and fact bases. Relations may also be
tensors over a semiring, so exact and soft logic run on the same backends. See SPEC.md §11.

Every engine attached to a model this way is an **organ**: an exact core, plus a small socket per model, and the only
learned part is the socket. How to use it in an application, and what it lets you promise users:
[docs/organs-guide.md](docs/organs-guide.md). The design and its measurements: [specs/organs.md](specs/organs.md).

## Policies, including over thoughts

Weft reuses the family's policy language, okay-policy (the one okay-guard runs: `allow`, `ask`, `deny`,
typed, tested, every decision a theorem with a certificate), through a `Decide` effect that the
interceptors call. The same policy files govern effect operations, external tools, promotions, budgets,
and the model's own output: its reasoning and answer are cut into segments, read into declared
categories (with confidence, by readers and by probes of the model's activations, which Weft exposes),
and decided by rules, so whole categories can be forbidden (deceiving the user, claiming an action
that the journal does not show, hidden goals). A denied segment is backed up and resampled with the
verdict as feedback, or goes to a person. What is guaranteed is stated honestly: the rules are exact
and tested, each reader has a measured error, doubt goes to a person, and a category no check can see
is reported as not covered. A model cannot change a policy that governs it. See SPEC.md §12.

## Trust

A native library behind an `extern` is native code. A remote script may only *use* effects; it
cannot declare an `extern` or bring a binary; an agent's draft cannot either without approval.
Backend packages are installed by the user and pinned
by hash. The handler stack is chosen by the one who runs the script, never by the script. Scripts get
no file or network access except through effects the runner provides.

## Status

Draft 0 of [SPEC.md](SPEC.md) is implemented as far as a real model on real hardware:

- `core/`: symbolic shapes, the lazy `Tensor` effect with shape checks at build time, the reference handler (the
  exact oracle), the `Backend` seam, a functional KV cache.
- `mlx/`: the MLX backend, checked op by op against the reference. `models/`: Qwen3 and Qwen2 (and Llama, Mistral
  configs) as programs over the effect, 4-bit quantized.
- Measured on an M4 Max: logits bit-identical to mlx-scala on Qwen3-0.6B; decode 78% of mlx-scala on 0.6B and 92% on
  4B; reference vs MLX agree to 1e-6 on whole synthetic models of both families.
- `run/`: `weft run`, `weft models`, `weft serve` (OpenAI-compatible, streaming, tool calls, seeded sampling), `weft
  chat` (the shell, v0), prefix reuse across turns, `weft bench`.
- The Qwen family (SPEC §15.3): Qwen3/2, Qwen3.5 (hybrid Gated DeltaNet) and Qwen3.6-35B-A3B (MoE) run on one `Lm`
  interface; logits identical to mlx-scala on Qwen3, Qwen3.5 and the 35B MoE. Qwen4-35B-A3B runs too (hyper-connections, n-gram PLE from disk, sparse indexer attention), 1.3× of mlx-scala's
  decode. Of okay-mlx's optimizations Weft has hot experts, MTP drafts and lookup guesses, several conversations'
  prefix states in memory, and batching (§16); the disk prefix cache and LoRA adapters (`<repo>+<adapter>`, also on fused projections and MoE experts) too.
- Any architecture (SPEC §15): a model is a program, state lives behind effects. `models/Paged.scala`: a KV cache
  of pages behind a `Pages` effect (memory or disk tier, prefetch), sparse attention over the chosen pages; `Concat` and
  `Relu` are kernels added the way any new operation is.
- Neighbours (SPEC §14): `inlay/` runs okay-inlay programs on any Weft backend; `llm/` is a model run by Weft as an
  okay-llm backend.

Not yet: unquantized models, the Workshop (versions, promote, rollback), policies (`Decide`),
persistent caches on disk, the C ABI and kernels beyond MLX, the Workshop's MCP tools (the graph's door exists: `weft graph mcp`).

## JVM and native

Weft builds for both: `bin/weft` runs the JVM build (`appJVM`), `bin/weft-native` the Scala Native binary
(`sbt appNative/nativeLink`; same code, shared sources, platform files in `.jvm/` and `.native/`). The HTTP door is
a small socket server shared by both. A model's own program (a jar named in `config.json`) is a JVM class and runs on
the JVM build only.

## A model's own program, as data

`weft create derive` (a layer map), `weft create patch <name> --from <repo> --json '{"add_eos":[...],"logit_scale":0.5}'`
(stop tokens replaced or added; logits scaled, soft-capped `c·tanh(x/c)`, biased per token id; `layer_scale`: a decoder layer's contribution times a number, 0 skips it — `okay_patch` in config.json, `Patch`; and `--template <file.jinja>`: the chat template replaced, checked to render) and `weft create program` (a Scala
class compiled into a jar: arbitrary code, JVM only) make `local/<name>` models. The first two are DATA: they run the
same under `bin/weft` and `bin/weft-native`; a jar program needs the JVM build — `bin/weft-native` hands such a model's command (`run`, `serve`, `chat`) to `bin/weft` itself (`WEFT_JVM_LAUNCHER`).

## Memory knobs

`WEFT_PREFIX_GB` (6): the memory the held conversations may take, counted in bytes of their tensors;
`WEFT_PREFIX_TOKENS` (100000); `WEFT_FREE_OK` (40) / `WEFT_FREE_LOW` (20): the budget shrinks with the machine's free
memory percentage (macOS `kern.memorystatus_level`); `WEFT_SPILL_FROM` (256): a state leaving the memory is written to the
disk first (`WEFT_PREFIX_DIR`, `WEFT_PREFIX_DISK_GB` 8); `WEFT_PREFILL_CHUNK` (2048): a long prompt is fed in pieces; `WEFT_ADAPTER_CHUNK` (256): an experts adapter works that many tokens at a time.
Tests: `sbt appNative/test` runs the suites that need no big model on the native build too (the socket client of
ServeSuite, a portable page hash — `java.security` and `java.net.http` are not in Scala Native).
