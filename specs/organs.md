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
- **The socket alone carries its host's ceiling, not the new host's.** Trained directly on B with every label, the
  readers reach 72.5%. Through the socket alone, B's extra capacity (the 1.7B halving the 0.6B's errors, okay-desk
  frames.md §5.7) is lost. A warm start fixes this (below).
- **The bar held everywhere.** It was chosen at 5% on one half, and wrong among the answered was 1.8–4.6% on the
  other half, for every reader in every run.

**The warm start (measured the same day, states cached in okay-desk-private/e1/states).** The socket is fitted on all
1200 questions with no labels. Each probe starts as the core composed with the socket (w' = M·w, where M is the
ridge map as a matrix), and the N labels train it further for 300 steps. Whole question right, mean of three random
subsets (seeds 7, 8, 9; logs run3-seed*.txt):

| labels on B | direct | socket alone | **warm start** |
|---|---|---|---|
| 25 | 21.7% | 28.5% | **46.8%** |
| 50 | 38.2% | 41.4% | **55.1%** |
| 100 | 50.2% | 48.4% | **61.7%** |
| 200 | 58.4% | 54.8% | **65.5%** |
| 400 | 67.7% | 57.5% | **70.5%** |
| 1200 (all) | 72.5% | 61.7% | **75.3%** |

- **The warm start is best at every number of labels, including all of them.** With 25 labels it does what direct
  training needs about 200 for. With 100 it passes the core's own level on the old host. With every label it beats
  direct training (75.3% against 72.5%): the core is a better starting point than zero even when data are plentiful.
- **The calibrated counts follow.** At 25 labels: right 1745 / 1478 / 633 (warm with 100 steps / socket / direct, seed
  7). Wrong stays within the bar.
- **Steps matter by N.** With 100 warm steps (one run, seed 7) the warm start was better at 25–50 labels (54.5%,
  58.8%) and worse at 400 and at all (67.0%, 67.8%). Fewer steps stay near the core, which suits few labels. A rule
  that ties the steps to N, or early stopping on a held-out slice, is the next refinement.
- **What this gives the contract (§4).** Moving to a new host is: fit the socket on the host's states for unlabelled
  questions, compose it with the core, train on whatever labels exist, and calibrate again. The core is never thrown
  away, and its knowledge is what the few labels refine.
- **Limits.** One layer (16 on both hosts), one pair of hosts of the same family, linear readers, and generated
  questions rather than the 1004 natural ones (calib/pairs.jsonl). Next: the same on the natural 1004; a host of
  another family; and the frame reader (the LoRA reader, whose "core" is not linear).

**On natural questions (measured 2026-12-21; logs run4–run6 in okay-desk-private/e1).** The test becomes the teacher's
1004 natural pairs (calib/pairs.jsonl: en/ru/uk/pl, other wordings, never trained on). Training stays on the 1200
generated pairs, so every label here comes from the generated distribution. Whole question right:

| reader on B | λ = 1 | λ = 100 |
|---|---|---|
| A's core on A (reference) | 27.5% | 27.5% |
| direct, all 1200 labels | 39.0% | 39.0% |
| socket alone (fitted on the 1200 generated questions) | 15.6% | **31.9%** |
| warm start, all labels | 25.3% | **38.9%** |

| labels on B | 25 | 50 | 100 | 200 | 400 |
|---|---|---|---|---|---|
| direct | 0.8% | 30.5% | 11.1% | 30.2% | 37.4% |
| warm start, λ = 100 | 17.2% | 35.8% | 33.6% | 33.7% | 38.1% |

- **The socket has to be regularized to move off its distribution.** At λ = 1 it fits the generated questions'
  states closely (61.7% there) and breaks on natural ones (15.6%; order falls from 94.6% to 59.5%). At λ = 100 it
  moves the core at the core's own level (31.9% against 27.5% on A). The cost in-distribution is small (58.8% against
  61.7% on generated questions). The ridge's λ is the socket's trade between fitting the old questions and holding
  on new ones.
- **The unlabelled pool matters only when λ is too small.** In a run with an unlabelled pool, half of the natural
  questions (states only) is added to the socket's fit and the other half is read. At λ = 1 the pool lifts the
  socket from 16.1% to 28.7%. At λ = 10–1000 the pool changes nothing (29–31%).
- **The warm start removes the collapses.** Direct training with few labels from another distribution is erratic:
  0.8% at 25 labels and 11.1% at 100, a single subset each. Started from the core, it stays at 17–38% and is never
  below direct training except at 25 labels. With every label, warm start and direct training are equal (38.9% and
  39.0%). On generated questions at λ = 100 the warm start keeps its lead (45.8% against 22.8% at 25 labels, 73.2%
  against 72.5% at all).
- **The bar held off distribution too.** It was chosen at 5% on one half of the natural questions; wrong among the
  answered was 1.6–4.0% on the other half, for every reader. Paraphrases of one question can fall in both halves,
  so this bar is somewhat optimistic.
- **The real limit here is the core, not the transfer.** A linear reader trained on generated questions reads 27.5%
  of natural ones on its own host, and nothing moved through a socket can exceed what the core knows. The frame
  reader (a LoRA on the host's own head, okay-desk frames.md §5.13) reads about 92% of the same 1004. Linear probes
  are the right object for measuring a socket, not for reading natural questions.

**λ chosen without labels (measured, run7).** The socket is fitted on the 1200 generated questions. Its error in
predicting A's states for 502 unlabelled natural questions (‖s(x_B) − x_A‖² / ‖x_A‖², mean) is set beside how the
core reads the other 502 through it:

| λ | 1 | 10 | 30 | 100 | 300 | 1000 | 3000 |
|---|---|---|---|---|---|---|---|
| relative error on the pool | 1.023 | 0.796 | **0.770** | **0.773** | 0.790 | 0.816 | 0.847 |
| whole question right | 16.1% | 30.3% | **31.3%** | **31.5%** | 29.5% | 24.5% | 18.1% |

The minimum of the label-free error is where reading is best. So the socket's one setting is chosen from the new
host's states for questions of the target kind, with no label at all. This completes the procedure of §4: the
socket is fitted and tuned without labels, the labels that exist refine the core, and calibration sets the bar.

Next: labels from natural pairs (data-teacher/pairs.jsonl,
2967) instead of generated ones. Then the frame reader, whose core is a LoRA, where a socket has to be something
other than a linear map of states.

## 10. Design: moving the frame reader (not built)

The frame reader (okay-desk frames.md §5.13) is a LoRA on the host's own layers. It scores a frame's options with
the host's language-model head, and it is the best reader there is: about 92% of the 1004 natural questions. Its
core is not a linear map of states, so §9's socket does not apply directly. Three ways:

| way | what moves | labels | expected cost |
|---|---|---|---|
| **a. distil the choices** | the old reader's decisions on unlabelled questions: its option scores per hole become soft targets for a LoRA on the new host | none (the old reader is the teacher); the few labels refine | one pass of the old reader + LoRA training on the new host |
| b. map the adapter | ΔW = B·A of each adapted layer, carried through per-layer sockets fitted on states (input and output side) | none | per-layer sockets on both sides; dimensions differ (1024 → 2048); untested whether a LoRA survives it |
| c. a socket into the old reader | the new host's states mapped into the old host's at the adapted layer, the old LoRA and head run on top | none | runs two models' parts at reading time: no gain in size or speed |

Chosen: **a**, the socket in the space of choices rather than of states. It is the analogue of §9 one level up: the
core is what the old reader decides, and the socket is what makes the new host decide the same. It needs no
labels, it keeps the frame (the options are the space's, not the host's), and it follows the rule in okay-desk
guarantees.md ("distil on choices, not states"). It inherits the old reader's ceiling, as §9's socket did, so the
labels that exist are then used to refine it: the warm start of §9.

Experiment E1b:
- old reader: round-5 or tries-of-8 frame reader on Qwen3-0.6B;
- new host: Qwen3-1.7B;
- arms: LoRA on 1.7B trained (i) from N labels alone, (ii) on the old reader's scores for unlabelled questions,
  (iii) as (ii) and then the N labels;
- N in 0, 25, 100, 400, all;
- measured on the 1004 natural questions: right / asked / wrong at a calibrated bar, against the old reader's own.

Tools that exist: `Lora.stepTree` and `Lora.stepChoices` in mlx-scala (a listwise loss on options, which collapsed
alone in frames.md §5.12, so it must go beside the generative loss), `MlxReading.scoreTree` for the old reader's
scores, `FrameData` for the training mix.

## 11. The contract as code (built 2026-12-22: module `organs`, `weft.organs`)

| word | what it is |
|---|---|
| `Organ[D, T, A]` | name, version, an okay-frames `Space[D, T]` (what a text can mean over `D`), `reference: (D, T) => Either[String, A]`, an optional `fast` |
| `Case` | data, text, meant term, its answer: written by hand or by an oracle |
| `Installed.install(organ, cases, languages)` | the laws `reach`, `roundTrip`, `distinct`, `reference`, `fast == reference` on every case; no case, no install. Only an `Installed` organ can be read |
| `Weigh` | the effect that is the model's whole part: a score for each option of a hole |
| `Read(organ, data, text, bar, language)` | holes in order; a forced hole costs no call; a margin below the bar stops |
| `Reply` | `Answered(term, said, value, trace)`, `Asked(reading, hole, trace)` (a person's word resumes it: `Read.from`), `Unread(why, trace)` |
| `Bar.fit`, `Read.calibrate` | the lowest bar on a question's least margin with (wrong + 1) / (answered + 1) ≤ ε |
| `Attached`, `Route` | organs of different types in one list; choosing one is a `Weigh` over their names and `none`, held to its own bar |

Differences from §3 as first written:
- the socket is not a field: it is whatever handles `Weigh`, so one organ serves every host;
- `back` through tokens is the said-back term; `Mask` and `Write` are not part of the contract yet;
- the journal is the `Trace` in each reply, not an interceptor.

The bar is empirical: it holds for questions like the calibration's, and it is one bar per organ, not per hole.

Not built: a handler of `Weigh` on a real model (the next step: the frame reader's scoring behind it), and the first
real engines behind `Organ` (okay-calc, okay-datalog).

## 12. `Write` as built (2026-12-22: `weft.models.ResidualWrite`)

It is not a new `Tensor` operation, as §6 proposed: the sum, the product and the RMS norm already say it, so every
backend that has them has writes, and there is nothing new to agree on.

- A write is data: the application (layer), a vector, a strength, an optional `ref_rms`. It reaches a model through
  `okay_patch.writes` in its config, or `DecoderConfig.writes`; the decoder families only.
- `ResidualWrite.admit(asked, policy)` returns what the policy lets through and a journal of every write asked.
- Every write of a layer measures the stream as the layer left it, so their order does not change their scales.
- Laws held on the reference backend (`ResidualWriteSuite`): no write and a refused write are bit for bit the stream;
  the sum by hand; the per-position scale by hand; order; a wrong width refused.
- Narrower than §6: a write reaches every position its layer computes (no chosen position). Not yet run on a real
  model; E3 and E2 are not measured.
