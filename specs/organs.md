# Organs: extending a model with exact solvers, one contract

Status: written 2026-12-20. It is the design and contains no code. It gathers in one contract the forms of "model plus
solver" that already exist across the family: okay-desk's organs (`okay-desk/specs/organs.md`,
`okay.desk.organ.Organ`), okay-inlay's compiled programs (`okay.inlay.Program`, `weft.inlay.WeftForward`), this
spec's §11 effects (`Logic`, `Solve`, `Constrain`; `weft.Constraint`), §17's `Tool` nodes, and MCP tools. It also
takes the ideas worth taking from outside: tool calling, constrained decoding, and the "geometric organs" of the
CORTEX papers (a small module on a frozen host's residual stream, a model-independent core moved between hosts by
per-host sockets, injections scaled by the residual's norm). Everything claimed about existing code names the file.
Everything else is marked *not built*.

## 1. The claim

A solver extends a model safely when three things hold:

1. **The solver sits behind an effect with a law.** A reference handler defines what the solver means. A fast handler
   (compiled weights, a native `extern`, a soft semiring) has to equal the reference on the solver's domain, and this
   is checked before the fast handler serves.
2. **The model touches the solver at the shallowest boundary that does the job** (§2). Each boundary deeper in the
   network costs guarantees.
3. **Only the socket is learned.** An organ has an exact, model-independent **core** and a small **socket** for each
   host model. The socket brings the question into the core and is the one uncertain part. It is calibrated, it can
   stay silent, and its reading is said back to the user in words (§11.8).

The model's weights never change. What grows is its set of organs (okay-desk organs.md §1).

## 2. The boundaries

The ladder runs from the outside of the network to the inside. Take the first rung that works.

| | boundary | the model gives | guarantee | where it exists |
|---|---|---|---|---|
| B0 | **text** | a call written as text (a tool call, MCP, code to run) | none: the text may be malformed or wrong | `weft.graph.Solver` (`action`), MCP doors |
| B1 | **choice** | one option among a finite set; masked decoding | valid by construction; wrong ≤ ε once calibrated | okay-frames `Space`/`Reading`, `weft.Constraint`, okay-mlx grammar |
| B2 | **state read** | nothing generated: a reader on hidden states at chosen positions | calibrated; one reader per host | okay-llm `Read`, okay-desk `skill/Read.scala`, `Readers.scala` |
| B3 | **state write** | the residual stream gets a vector added at (layer, position) | exact only when the vector is compiled by law; else measured | inlay blocks beside a host; `Patch.layerScale` (`weft.models.Patched`) scales a layer; `Write` *not built* |
| B4 | **weights** | adapted weights (LoRA, a program inside the file) | none | mlx-scala `Lora`; inlay stage (c) closed |

Rules:
- **The answer never travels through B3 or B4 when an exact engine exists.** B3 has two uses: bringing an engine's
  result back to the model without spending tokens, and switching the model into a mode. B4 is only for teaching the
  model to *read*, never to compute.
- CORTEX reads at B2 (its taps) and answers at B3 ("zero-parser"). Its own limits show what that costs. Training on
  the outcome alone (one bit) stalls at 42–51%. Wordings it has not seen miss. The exactness it claims is a
  percentage on its own tests. okay-desk answers at B1 and B2 instead, and keeps its guarantees by part.
- inlay's lesson holds at B1 too: a mask guarantees the form of the output, but it does not give the model the
  knowledge to fill it.

## 3. The contract

```
Organ[In, Out] =
  signature   : the effect it handles (operations, In, Out)
  reference   : a handler that defines the meaning (an interpreter; pure, small)
  fast*       : handlers that serve: a compiled block (inlay Compile+Forward), an `extern` (§5), a semiring (§11.4)
  law         : every fast handler == reference on the domain (random inputs + the recorded pairs); gates install
  socket[M]   : how host M reaches In:   Words | Choice(space) | States(layers, positions, reader)
  back        : how Out reaches the host: Tokens(said back) | Mask | Write(layer, position, vector)
  calibration : ε, the calibration set, the rule for silence (sure / maybe, okay-desk organs.md §11)
  version     : hash of the rules or weights (§8); every call journaled (§3.4 interception)
```

How the forms that exist map onto it:

| existing | signature | reference | fast | socket | back |
|---|---|---|---|---|---|
| okay-desk `Organ` | `Organs.Call` → template | `Interpret.run` | `Forward.run(Compile(p))` | Words (stems) | Tokens (a term) |
| okay-inlay `Program` beside a host | records | `Interpret` | `WeftForward.records` | Words / States | Tokens; B3 *not built* |
| §11 `Logic` / `Solve` | query → answers, proof | naive Datalog, DPLL | okay-datalog, natives by `extern` | Choice (a term read) | Tokens (said back) |
| §11 `Constrain` / `weft.Constraint` | allowed tokens | grammar walker | okay-mlx grammar + jump-forward | — (the decoding itself) | Mask |
| §17 `Tool(name)` node | node → `Result` | the tool | — | the planner's node | `Result` value |
| MCP tool | JSON call | the server | — | Words (text) | Tokens |
| CORTEX organ | group state | — (none) | trained module | States (taps) | Write |

The last row is the one this contract excludes. An organ with no reference has no law, and an organ with no law does
not serve. A trained module can still be a **socket**. It just cannot be a core.

## 4. Core and socket

This is the one structural idea taken from CORTEX (v47: a frozen core of 43K parameters moved to two other host
families through per-host sockets of about 274K parameters).

- **Core.** The exact engine and its laws, independent of the model: okay-datalog, okay-calc, symdex's prelude, an
  inlay program.
- **Socket.** A small learned map from one host's states, or from its choice among options, to the core's input. It
  is trained on choices step by step, not on outcomes (CORTEX's failure on one-bit training agrees with okay-desk
  guarantees.md: "distill on choices, not states"). It is calibrated per host.
- **Moving to a new host** (0.6B → 1.7B → Qwen4, or to the phone's model) means training a new socket and keeping
  the old core. The core's guarantee is unchanged. The new socket's guarantee is re-established by its own
  calibration, and this does not happen by default.
- **The open question, and experiment E1 (§7):** can a reader's upper part be frozen as the core of the reading
  itself, leaving only a thin socket per host, while the calibrated bar still holds?

## 5. Composing organs

- **Routing is a reading.** Which organ answers is a choice among a finite set (B1), with silence allowed. It is not
  a router learned inside the network. For several steps, the planner of §17 builds a graph of `Tool` and `Check`
  nodes.
- **Organs compose through handlers, not by adding up in the residual.** A stack of handlers, interception (§3.4),
  policy (§12, okay-guard) and the journal already give order, refusal and audit.
- **When several organs do write into one residual stream (B3)**, each one's vector is scaled by
  `‖h‖ / ref_rms` at the point of writing. CORTEX reports that naive stacking breaks because an earlier write
  inflates the norm, and that this scaling restores composition. Here it is a rule of the `Write` handler, not a
  property of an organ.
- **Search is `Choose`** (§11.5). The KV cache is the continuation (`Cache.fork`), so a branch costs only the tokens
  written after the point where it forks. There is no replay.

## 6. `Write` (B3), when it is built

`Write(layer, position, vector)` is one more operation over `Tensor`, with a reference handler and an MLX one and an
agreement test in `MlxSuite` (AGENTS.md). Laws:
- a refused write leaves the states bit for bit equal to no write;
- every write is in the journal, and replaying the journal gives the same logits;
- the policy decides which vectors are allowed, who may ask for them and how often; the model may ask, but the
  handler decides (§12.5);
- the norm scaling of §5 is applied inside the handler, and the unscaled form is available to measure against it.

`Patch.layerScale` is the existing degenerate case: it multiplies a layer's output and adds no vector.

## 7. Experiments, in order

- **E1, socket transfer** (okay-desk, on okay-frames). Freeze the upper part of a frame reader trained on Qwen3-0.6B
  and train only a socket for Qwen3-1.7B. Then train the same reader from scratch on 1.7B. Compare three things: the
  data each needs, the calibrated bar ε reached on held-out questions, and right / asked / wrong. The answer decides
  whether §4 holds for readers or only for engines.
- **E2, back through tokens vs back through `Write`.** For one engine (okay-calc), return its value two ways: as
  said-back tokens, or as a compiled vector written at one layer. Measure the next reading's accuracy, and the
  latency on okay-mlx. This is the one place where B3 might win, and it is to be measured, not assumed.
- **E3, norm scaling.** Two organs writing into one stream, with and without `‖h‖ / ref_rms`. Is the result of each
  organ read back unchanged?
- **E4, authored organs** (okay-desk organs.md v1, okay-teach). The model writes an organ's rule as a term. inlay
  compiles it, and the law and the oracle gate it. Count how many of the readers' failure classes such organs close
  without breaking a right reading.

Each experiment states the guarantee it gives or tests (okay-desk guarantees.md: "every new step states which
guarantee it gives").

## 8. What is not claimed

- Not that an organ learns. No gradient flows from an answer into the host or into the core.
- Not that B3 is better than B1 or B2. B3 is allowed under a law and has to be measured.
- Not CORTEX's numbers. They are self-reported (100%, KL 0.000000, AUROC 1.0000) with no data sizes or seeds, and
  only its structural ideas are used here: the core/socket split, norm scaling, and supervision by step.
- Not a new library. The contract lives here, next to §11. okay-desk's `Organ` becomes one of its handlers when the
  contract is built.

## 9. Measured: E1, socket transfer of the readers (2026-12-21)

Bench: okay-desk `bench/.../SocketTransfer.scala`; log in okay-desk-private/e1/run1-L16.log. The readers by
constructor are linear probes on the residual after layer 16, read at the "shape" prefix. Host A is Qwen3-0.6B
(d=1024), host B is Qwen3-1.7B (d=2048), both 4-bit. The data are 1200 generated training pairs (`Pairs.many(42)`)
and 600 held-out pairs (`Pairs.many(43)`). The core is A's probes trained on all 1200. The socket is a ridge map
B → A fitted on questions only, with A's states as its targets and no labels. Calibrated means a margin bar per part,
set on half the test so that wrong ≤ 5% among the answered, then counted on the other half (7 parts × 300
questions = 2100).

| reader on B | labels used | whole question right | right / asked / wrong (calibrated) |
|---|---|---|---|
| A's core on A (reference) | 1200 | 60.7% | 1819 / 234 / 47 |
| **socket, all 1200 questions** | **0** | **61.7%** | **1826 / 230 / 44** |
| direct, all | 1200 | 72.5% | 1931 / 117 / 52 |
| direct 25 / socket 25 | 25 / 0 | 22.8% / 30.3% | 633 / 1446 / 21 vs 1478 / 566 / 56 |
| direct 50 / socket 50 | 50 / 0 | 39.5% / 38.5% | 1456 / 588 / 56 vs 1577 / 449 / 74 |
| direct 100 / socket 100 | 100 / 0 | 50.2% / 46.8% | 1665 / 372 / 63 vs 1638 / 411 / 51 |
| direct 200 / socket 200 | 200 / 0 | 58.3% / 54.7% | 1805 / 230 / 65 vs 1778 / 283 / 39 |
| direct 400 / socket 400 | 400 / 0 | 66.5% / 56.5% | 1879 / 165 / 56 vs 1815 / 228 / 57 |

What the numbers say:
- **The core moves with no labels.** A socket fitted on the questions alone reads B as well as the core reads A
  (61.7% against 60.7%, the same calibrated counts). §4 holds for readers, not only for engines.
- **The core carries its host's ceiling, not the new host's.** Trained directly on B with every label, the readers
  reach 72.5%. Through the socket, B's extra capacity (the 1.7B halving the 0.6B's errors, okay-desk frames.md §5.7)
  is lost. So a socket is the way to move a reader when labels are missing, or when the new host has to behave
  exactly like the old one. It does not replace training on the new host when labels exist.
- **With few labels the socket wins.** At 25 questions it answers 2.3× more parts than direct training at the same
  bar (1478 against 633 right). From 50 the two are close, and from 100 direct training is ahead on accuracy.
- **The bar held everywhere.** It was chosen at 5% on one half, and wrong among the answered was 2.1–4.5% on the
  other half, for every reader.
- **Limits.** One seed, one layer, one random subset per N. Differences of a few points between socket and direct at
  50–200 are within that noise. The pairs are generated, not the 1004 natural ones (calib/pairs.jsonl). The machine
  was swapping (26 GB) during the run, which made it slow but does not change the numbers.

Next, from this: a warm start, where the socket and the core are the initialization and B's labels train the core
further. It should keep the socket's advantage at few labels and reach direct training's ceiling. Then the same on
the natural 1004 and on the frame reader (the LoRA reader, whose "core" is not linear).
