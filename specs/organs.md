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

**On natural questions (measured 2026-12-22; log run9-natural-generated).** The test is the teacher's 1004 natural
pairs (calib/pairs.jsonl: en/ru/uk/pl, never trained on), over the domain tables they were written for. Training and
labels are the 1200 generated pairs; the socket's λ is 100. Whole question right:

| reader on B | labels 25 | 50 | 100 | 200 | 400 | all |
|---|---|---|---|---|---|---|
| direct | 23.7% | 39.8% | 44.7% | 54.9% | 57.3% | 62.6% |
| warm start | **37.4%** | **51.6%** | **52.4%** | **59.5%** | **59.5%** | 62.5% |

With no labels on B, the socket alone reads 47.1%, above the core on its own host (41.3%). So the picture of the
generated questions holds off their distribution: the core moves without labels, a warm start is ahead of direct
training while labels are few, and with all labels the two are equal. The bar held: wrong among the answered
1.6–3.4% for a bar chosen at 5%.

**Natural labels** (run9-natural-teacher: the 2967 natural pairs of data-teacher as training and labels, the same 1004
as the test, λ = 100):

| reader on B | labels 25 | 50 | 100 | 200 | 400 | all |
|---|---|---|---|---|---|---|
| direct | 29.1% | 41.7% | 58.1% | 67.3% | 73.2% | 77.4% |
| warm start | **56.1%** | **58.8%** | **67.1%** | **72.1%** | **74.7%** | **78.5%** |

The core reads 60.1% on its own host, the socket alone 66.3% on B. The warm start is ahead at every N, as on
generated questions. Training data of the users' own kind matters more than anything here: the core goes from 41.3%
to 60.1%.

**λ without labels, confirmed** (run10): a socket fitted on the generated questions, its error on 502 unlabelled
natural questions lowest at λ = 30 (0.504, against 0.52 at 10 and 100), where reading is also best (47.2%; 46.0% at
10, 46.4% at 100). The error is a criterion only for a socket that was not fitted on the pool: with the pool in the
fit it is small whatever the λ.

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
- Narrower than §6: a write reaches every position its layer computes (no chosen position). The per-position scale
  has a ceiling, `maxScale` (§14). Run on a real model for E3 (§14) and E2 (§17).

### E1b measured (2026-12-22): distilling the frame reader's choices, hard labels

The old reader (Qwen3-0.6B, adapter lora-t8-2e-4-s1) reads 2967 natural questions (data-teacher; their gold programs
unused); its frames become the training texts of a Qwen3-1.7B reader (2958 of them run). The other arm trains the same
way on the gold frames of the same questions (2884). One epoch, one seed, batches of 8, lr 2e-4. All three measured on
the same 1004 natural questions, frames scored by running them:

| reader | en (263) | pl (245) | ru (256) | uk (240) | right of 1004 |
|---|---|---|---|---|---|
| old, 0.6B | 251 | 198 | 224 | 204 | 877 |
| 1.7B from the old reader's choices (no labels) | 243 | 192 | 202 | 194 | 831 |
| 1.7B from the gold frames | 251 | 215 | 237 | 218 | 921 |

- **The reader moves to a new host with no labels, losing 46 of 1004** (877 → 831, 95% of the teacher's level).
- **Labels beat the teacher:** the labelled 1.7B is 44 above the old reader, the gain of the bigger host
  (frames.md §5.7), which distillation cannot give: the student learns the teacher's mistakes.
- So distillation is the way to move a reader when a new host has no labelled data, or must behave like the old one;
  where labels exist, train on them.
- Not measured: soft targets (option scores, §10's first arm), a warm start (distil, then the labels), N labels
  between none and all, more than one seed.

## 13. Real engines, read by real models (O1b, measured 2026-12-22)

**Engines** (module `organs-engines`): `Sums` — which operation and on which two numbers of the text, computed by
okay-calc (exact rationals); `Kin` — which relatives and of whom, derived by okay-datalog from parent facts the model
never holds.

**The model's part** (module `organs-model`, `ModelWeigh`): the `Weigh` effect as a program over `Tensor`, on any
`Lm` and backend. An option's score is the mean log-probability of its tokens after the context; the context is fed
once, every option goes on from that state. Its law is checked on the reference backend against a model small enough
to count by hand.

**Measure** (`organsBench`, 240 generated questions an organ, en and ru for sums; the bar calibrated at 5% wrong on
half, 120 read; untouched 4-bit Qwen3, zero-shot, the fields asked one by one):

| model | organ | no bar: right / wrong | under the bar: right / wrong / asked | time, 240 |
|---|---|---|---|---|
| 0.6B | sums | 70 / 50 | 19 / 0 / 101 | 12 s |
| 0.6B | kin | 24 / 96 | 0 / 0 / 120 (no bar holds) | 14 s |
| 1.7B | sums | 93 / 27 | 53 / 3 / 64 | 28 s |
| 1.7B | kin | 72 / 48 | 17 / 0 / 103 | 22 s |
| 4B | sums | 112 / 8 | 90 / 4 / 26 | 70 s |
| 4B | kin | 96 / 24 | 72 / 2 / 46 | 58 s |

What it says:

- The contract works end to end: a wrong value never comes from the engine; every wrong answer is a wrong reading.
- The bar turns a poor reader into a silent one, not into a wrong one: 0.6B on kin answers nothing rather than guess.
- Untrained, the reader decides the size of model needed: 4B reads 80–93%, 0.6B 20–58%. Making 0.6B enough is the
  training measured in §9–§10 (and okay-desk's), not this contract.
- Wrong among the answered under the bar: 0–5.4% (1.7B sums 3 of 56, the one above 5%).

Not claimed: the questions are generated from 12 and 10 phrasings, and the calibration and the test share them, so
the bound says nothing about other phrasings or people's own words. Which phrasings are misread was not looked at.

## 14. E3 measured: two writes into one stream (2026-12-22, `organsBench` `WritesBench`)

Qwen3-1.7B-4bit (28 layers). A write is a mode taken as the difference of mean states, instructed less plain, at the
last prompt position, over 12 questions: **French** written at layer 5, **emoji** at layer 9. Strengths chosen on those
12; counted on 28 other questions; no instruction in the prompt.

| | French | emoji | both | broken |
|---|---|---|---|---|
| no write, no instruction | 0 | 0 | 0 | 0 |
| instructed French / emoji / both | 28 / 0 / 26 | 0 / 21 / 10 | 0 / 0 / 9 | 0 |
| one write, raw: French; emoji | 11; 0 | 0; 6 | | 1; 0 |
| both writes, raw | 1 | 0 | 0 | 16 |
| one write, scaled: French; emoji | 11; 0 | 1; 10 | | 4; 1 |
| both writes, scaled | 0 | 1 | 0 | 6 |
| both, each at half strength: raw; scaled | 2; 1 | 0; 1 | 0; 0 | 0; 0 |

- **§5's rule was wrong as written.** The first position's stream has rms 375 against a median of 1.2: the scale of
  that position made the write hundreds of times larger and no scaled strength read anything but noise. The factor now
  has a ceiling, `maxScale` (4), and a law for it (`ResidualWriteSuite`).
- **A single write is a weak socket.** It switches a mode in 11 and 10 of 28, against 28 and 21 by an instruction.
  Where it acts is narrow: French only near layer 5 of 28, later layers give noise.
- **Two writes did not compose**, with the scale or without it: neither mode survives the other. The scale breaks
  fewer answers (6 against 16), which is not composition. CORTEX's claim was not reproduced for writes of this kind.
- So for switching modes a prompt is better than B3 on this host, and nothing here argues for B3 carrying a result.

Not claimed: one model, one pair of modes, one layer pair, one seed, vectors from 12 questions, strengths chosen for
each write alone; trained write vectors (CORTEX's kind) were not tried.

## 15. E4 measured: the model writes the organ's core (2026-12-22, `Authoring`, `organsBench` `AuthorBench`)

What is authored here is the **core** (§4), not a socket: Datalog rules for a relation the engine `Kin` does not have,
over parent facts. Eleven relations; the model is told the meaning in words, never the rules.

- **The gate** is an oracle of examples: the rules are installed only if what they derive over four example families
  is what the oracle says. A refusal goes back with its counterexample or the parser's words; up to six tries (the
  first greedy, then sampled). Rules that touch `parent`, add facts, are unsafe or do not parse are refused.
- **The truth**, for counting only: the same pairs as a hidden reference on 500 families the gate never saw.

| author | prompt 1: installed (all right) | prompt 2: installed (all right) | programs tried, both |
|---|---|---|---|
| Qwen3-1.7B-4bit | 0 of 11 | 0 of 11 | 38 |
| Qwen3-4B-4bit | 2: great-grandparent, coparent | 1: coparent | 64 |
| Qwen3.5-4B-4bit | 3: great-grandparent, coparent, uncle or aunt | 3: the same | 64 |
| Qwen4-35B-A3B (32 hot experts) | 7, all right | 7, all right (8 between the two) | 53 |

(Programs tried: those that parsed and could be run. Prompt 2 was written after reading the refusals of the first run:
"this is Datalog, not Prolog", and an example of negation through a helper.)

How much of an oracle keeps a wrong organ out, over all 219 programs of all runs:

| oracle | programs let through | wrong among them |
|---|---|---|
| one question and its answer | 31 | 8 |
| one whole family | 28 | 5 |
| four families | 23 | 0 |

What it says:

- **The loop works and nothing wrong got in** under four families. Each installed rule is exact on every family, and
  is kept after the model that wrote it is gone: it costs nothing to ask again.
- **A small oracle is not a gate.** One answered question let 8 wrong programs through of 31.
- **The author is the limit.** Chains of parents and one inequality are written; what needs two inequalities (full
  sibling) or negation through a helper mostly is not by 4B (Qwen4-35B writes them, mostly at once). The refusals were
  Prolog (`\+`, `\=`, `;`, `not (A, B)`),
  unsafe variables, and rules the counterexample did not get the model to mend. A better prompt did not move this.
- A bigger author does much better: Qwen4-35B wrote 7 of 11 in each run (about 12 minutes a run). Its first runs died
  of a leak in the MLX backend (hot experts' slot ids kept for good), since fixed.

Against §7's question (readers' failures closed by authored organs): not measured here. The generated questions come
from a few phrasings, so a cue would close them trivially; okay-desk measured cues authored by 1.7B on natural
questions (organs.md §11: 3 of 40 accepted, none fixed anything).

Not built: joining an installed rule to `Kin`'s options so the reader can ask for it; an organ kept on disk with its
oracle.

## 16. The written organ joins the reader (2026-12-22: `Grown`, `organsBench` `GrownBench`)

An installed relation is kept on disk as its rules under its name. Loading gates them against the oracle again, so a
file cannot add what the gate would refuse. The engine then offers one more word for the relation, and each relation is
derived by a program of its own (two authors' helpers of one name do not meet).

Eight relations written by Qwen4-35B (seven by one run, `only child` by the other) over the seven built in: 15 words.
112 questions about the new ones, 120 about the old, untouched readers (right answers):

| reader | | old, no bar | new, no bar | old, under the bar | new, under the bar: right / wrong |
|---|---|---|---|---|---|
| 1.7B | before | 72 | 0 | 17 | 0 / 21 |
| 1.7B | after | 72 | 49 | 0 | 0 / 0 (no bar holds) |
| 4B | before | 96 | 0 | 72 | 0 / 85 |
| 4B | after | 84 | 75 | 12 | 39 / 3 |
| 3.5-4B | before | 87 | 0 | 25 | 0 / 24 |
| 3.5-4B | after | 86 | 85 | 12 | 24 / 0 |

- **The loop closes:** a model writes a relation, the gate installs it, another model reads a question in words for it,
  the rules answer. No weight changed.
- **The bar does not protect against questions outside the space.** Before growth, 4B answered 85 of 112 questions
  about relations it was not offered, with margins above a bar calibrated to 5% wrong. The bar's promise is over
  questions like the calibration's, and these are not. A space needs a `none of these` option; `Kin` has none.
- **Growth costs coverage under the bar:** one margin for 15 words, calibrated over old and new together, leaves 4B
  answering 12 old questions of 120 where it answered 72. A bar for each word needs more calibration cases than these
  (19 right answers to pass 5% at all). Not solved.

## 17. E2 measured: a result back as tokens, or as a write (2026-12-22, `organsBench` `BackBench`)

The result (one of 24 single-token names) stands in a slot of a sentence. **By tokens** the slot holds the name. **By
write** it holds the token ` someone`, and the residual of that one position gets after layer L the name's compiled
vector: the mean difference of the states with the name and with the blank over six training sentences. Read on six
other sentences: the likeliest of the 24 names next. No change in the core: the slot is fed in a step of its own,
through a decoder with the write (a state is a value, and the two decoders share it).

| | 1.7B | 4B |
|---|---|---|
| nothing (blank, no write) | 6 of 144 (chance) | 6 |
| by tokens | 136 | 144 |
| by one write after an early layer (2, 3) | **139** | **144** |
| the same vector after every layer from there on | 85 | 90 |
| two names as tokens (` A and B`, both on top) | 121 | 128 |
| two names as one summed write in one position | 92 | 120 |

- **A compiled vector carries a result as well as the token does**, when it is written once, early. Written again at
  every later layer it is much worse.
- On the training sentences layers from 2 to 25 of 28–36 all read 34–36 of 36; only the best was tried on others.
- **For one value it saves nothing:** the slot is still one position, and feeding it apart is one more pass.
- **One position holds two values**, unevenly: 4B 120 against 128 by tokens, 1.7B 92 against 121. That is the only
  case here where B3 spends less than text (one position for three), and the order of the two is lost in the sum.
- §2's rule stands: the answer does not travel by B3 when it can travel by text. It now has a number.

Not claimed: single-token values from a table compiled beforehand by running the model on each; latency not measured,
on okay-mlx or elsewhere; three or more values in one position not tried.

## 18. `other`, and a bar for each word (2026-12-22: `Read.other`, `Bar.perWord`, `organsBench` `OpenBench`)

**`other`** is an option a hole may offer: a reading that takes it is unread. (One short word: a longer phrase would
score higher by its mean, its later tokens being easy.) **A bar for each word** is fitted on the readings whose first
choice is that word; a word with fewer than 19 right calibration samples at 5% is never answered.

The grown organ of §16 (15 words). Calibration: 32 questions a word of the organ's own, and 80 outside it. Test: 48
old, 64 new (same phrasings, other names), 40 outside with phrasings not calibrated on, and, **before** growth, the 64
new ones put to the organ that does not offer them. Right / wrong:

| 4B | old 48 | new 64 | outside 40 | unoffered 64 |
|---|---|---|---|---|
| before, closed, no bar | 33 / 15 | | 0 / 39 | 0 / 64 |
| before, `other`, no bar | 32 / 12 | | 0 / 3 | 0 / 41 |
| before, `other`, bar per word | 22 / 0 | | 0 / 0 | 0 / 14 |
| after, closed, one bar | 1 / 0 | 15 / 0 | 0 / 0 | |
| after, closed, bar per word | 8 / 0 | 21 / 0 | 0 / 0 | |
| after, `other`, one bar | 0 / 0 | 8 / 1 | 0 / 0 | |
| after, `other`, bar per word | **14 / 0** | **20 / 0** | 0 / 0 | |
| after, `other`, no bar | 32 / 6 | 30 / 21 | 0 / 1 | |

| 3.5-4B | old 48 | new 64 | outside 40 | unoffered 64 |
|---|---|---|---|---|
| before, closed, no bar | 38 / 10 | | 0 / 39 | 0 / 64 |
| before, `other`, no bar | 35 / 3 | | 0 / 0 | 0 / 35 |
| before, `other`, bar per word | 28 / 0 | | 0 / 0 | 0 / 19 |
| after, closed, one bar | 4 / 0 | 15 / 1 | 0 / 0 | |
| after, closed, bar per word | 14 / 0 | 30 / 0 | 0 / 0 | |
| after, `other`, one bar | 0 / 0 | 0 / 0 (no bar holds) | 0 / 0 | |
| after, `other`, bar per word | **11 / 0** | **37 / 0** | 0 / 0 | |
| after, `other`, no bar | 32 / 6 | 43 / 18 | 0 / 0 | |

- **`other` closes the far outside** (ages, birthplaces, cars: 39 wrong of 40 → 0–3, with no bar at all).
- **It does not close the near outside.** A kin relation the organ does not offer is still read as one it does: 35–41
  of 64 wrong with no bar, 14–19 under per-word bars. Which ones, was not looked at; several asked relations are
  near to offered ones (half or full siblings and siblings, great-grandparents and grandparents).
- **A bar per word gives back coverage** that one bar lost: after growth 34 and 48 of 112 answered with none wrong,
  against 8 and 0. It is still well under the reader with no bar, and most words have no bar at all (5 of 11 and 7 of
  12 words that were chosen have one): 32 calibration questions a word is little.
- `other` costs some right answers with no bar (4B new 43 → 30).

Not claimed: each word's bar is fitted on few samples and there are many of them, so the 5% is weaker than one bar's;
calibration and test share the phrasings of the organ's own questions.

## 19. What is misread, and more calibration (2026-12-22, `OpenBench`)

The open organ of §18. The test is now 8 questions a word (56 old, 64 new, 40 far outside). Each word has one or two
phrasings in the test, so errors come in blocks of 4 and say something about phrasings, not about names. Calibration:
up to 96 questions a word (two more phrasings a word, other names), 80 far outside, and 96 **near** outside (kin not
offered and not tested: spouse, godmother, stepbrother, second cousin). Right / wrong:

| 4B | before: old 56 | before: unoffered 64 | after: old 56 | after: new 64 |
|---|---|---|---|---|
| no bar | 35 / 16 | 0 / 43 | 35 / 9 | 32 / 19 |
| 32 a word, far | 21 / 0 | 0 / 15 | 14 / 0 | 21 / 0 |
| 96 a word, far | 33 / 0 | 0 / 35 | 16 / 0 | 30 / 1 |
| 96 a word, far + near | 27 / 0 | 0 / 5 | 16 / 0 | 30 / 1 |

| 3.5-4B | before: old 56 | before: unoffered 64 | after: old 56 | after: new 64 |
|---|---|---|---|---|
| no bar | 39 / 5 | 0 / 37 | 35 / 9 | 46 / 17 |
| 32 a word, far | 29 / 0 | 0 / 16 | 16 / 0 | 36 / 0 |
| 96 a word, far | 36 / 1 | 0 / 26 | 20 / 0 | 46 / 1 |
| 96 a word, far + near | 32 / 1 | 0 / 26 | 20 / 0 | 46 / 0 |

(Far outside: 0 wrong under every bar.)

**What is misread** (asked → read):

- **The broader word for a narrower relation not offered:** full and half siblings → siblings (every test question of
  both, with no bar), great-grandparents → grandparents or ancestors, childless descendants → descendants, only
  children → siblings, cousins → siblings. This is nearly all of the near-outside error.
- **The direction turned round**, between words of the organ itself: ancestors → descendants ("List everyone x
  descends from"), grandchildren → grandparents ("Who calls x grandma or grandpa?").

**What more calibration did:**

- **Coverage.** After growth, words with a bar 5 → 11 of 15 (4B), 8 → 14 (3.5-4B); answered right 35 → 46 and
  52 → 66 of 120.
- **More calibration of the organ's own words alone lets more unoffered relations through** (4B 15 → 35, 3.5-4B
  16 → 26): the bars are lower, and nothing in the calibration looks like a near relation.
- **Near questions in the calibration** closed that for 4B (35 → 5) and not for 3.5-4B (26 → 26). After growth they
  change almost nothing: the narrower words are offered then.

Not claimed: the calibration's extra phrasings are not the test's; the test's phrasings are few; one seed.

What the errors ask for, not tried: a line of meaning beside each option in the prompt (the words alone do not say
"both parents" or which way "ancestors" goes).

## 20. A line of meaning beside each word (2026-12-22: `Kin.lines`, `Grown.lines`)

The prompt of a field lists one option a line, «word: what it means», where the word has a line. The lines are
definitions written after §19's errors were seen; they quote no question. Questions, calibration and seed are §19's, so
the numbers compare directly (`ORGANS_LINES=off` gives the words alone). Right / wrong, words alone → with lines:

| | 4B | 3.5-4B |
|---|---|---|
| after growth, under bars (96 a word, far): of 120 | 46 / 1 → **55 / 0** | 66 / 1 → **85 / 1** |
| after growth, no bar: old 56 | 35 / 9 → 26 / 0 | 35 / 9 → 31 / 11 |
| after growth, no bar: new 64 | 32 / 19 → 37 / 10 | 46 / 17 → 55 / 9 |
| before growth, no bar: old 56 | 35 / 16 → 42 / 1 | 39 / 5 → 33 / 12 |
| before growth, unoffered read wrongly, no bar: of 64 | 43 → 39 | 37 → 26 |
| the same under bars (96 a word, far + near) | 5 → **16** | 26 → 12 |

- **Under the bars, where an answer is promised, both readers answer more and no worse**: +9 and +19 of 120.
- **The direction errors are gone on 4B** (ancestors ↔ descendants, grandchildren → grandparents). On 3.5-4B
  ancestors → descendants is still there with no bar, and one new confusion came: siblings → full siblings.
- **The broader word for an unoffered narrower one stays**: a line for `siblings` does not tell the reader that the
  question's «both parents» is not offered. 4B under bars lets more of them through than before (5 → 16).
- With no bar the lines are not a gain everywhere (4B old 35 → 26 after growth, 3.5-4B old 39 → 33 before).
- A reading takes 1.3–2 times as long (a longer prompt).

Not claimed: the lines were written knowing which words were confused; the test's phrasings are few; one wording of
the lines was tried.

## 21. A second wording of the lines (2026-12-22, `OpenBench`, Qwen3-4B)

§20's lines were written once. A second wording stated the edges of the confused words instead of their bodies:
`siblings` "a brother or sister: shares at least one parent (a half sibling counts too)", `grandparents` "... - not
great-grandparents", `other` "none of the listed relations exactly - a kin relation they do not name, or a narrower
one than a word means (one side of the family, exactly both parents or exactly one, the eldest only)". The same organ
(`grown-qwen4.dl`), questions, seeds and calibration as §20. Right / wrong, first wording → second:

| Qwen3-4B | first | second |
|---|---|---|
| before growth, no bar: of 56 | 42 / 1 | 36 / 2 |
| before growth, unoffered read wrongly, no bar: of 64 | 39 | 28 |
| before growth, 96 a word far+near, unoffered read wrongly | 16 | 11 |
| after growth, no bar: old 56 | 26 / 0 | 21 / 0 |
| after growth, no bar: new 64 | 37 / 10 | 34 / 10 |
| after growth, 96 a word far: old + new of 120 | 55 | 48 |
| words with a bar | 13 of 15 | 12 of 15 |

- The second wording closes more of the near outside before growth (39 → 28 with no bar, 16 → 11 under the bars),
  and answers LESS after growth (55 → 48 of 120 under the bars; none wrong in either). Under the bars, where an
  answer is promised, the first wording is kept - the file is as §20 left it.
- Not claimed: the first run was in another checkout of the same sources; one seed; 3.5-4B was not run for the second.

## 22. Not understood, then grown, then understood (measured 2026-12-22)

The loop closed: what the reader declines is handed to an author model, which names a relation, says what it means and
writes its rules; the asker's examples install it; the organ is read again. Six of the eleven relations the reader had
no word for were in no list given to the author.

1. **Declined** (`OPEN_DECLINED`): the 4B reader with no new words, under the bar calibrated on far and near questions.
   39 questions: 31 of the new relations, 8 from outside. Only one phrasing of each relation is kept.
2. **The asker** gives four example families for what the question means (here simulated by the hidden reference rules);
   none for a question that is not about the family.
3. **The author** (Qwen4-35B, served by okay-mlx) sees the question and the words offered, never the examples except
   as a counterexample to what it wrote. `NONE` is an answer. Up to four tries (`GrowBench`).
4. **The gate** (`Grown.grow`): the word is new, the rules are safe Datalog and derive the examples.

| 39 declined questions | |
|---|---|
| new relations grown | 6: cousins, full siblings, half siblings, only children, step-parents, aunts and uncles |
| covered by a relation grown earlier in the run | 16 |
| «not about the family» — all 8 outside questions | 8 |
| not written (founding ancestors, parents-in-law) | 9 |

All six are right on 500 families neither the author nor the gate saw. 62 calls, 27 minutes.

Then the grown organ is read, under a bar calibrated on 96 texts a word, far and near (right / wrong):

| | 4B | 3.5-4B |
|---|---|---|
| the new words' questions, before growth: of 48 | 0 / 4 | 0 / 7 |
| the same, after growth | **33 / 0** | **44 / 0** |
| of them, a phrasing the author never saw: of 22 | 15 / 0 | 18 / 0 |
| the old words' questions, before → after: of 56 | 35 / 1 → 27 / 0 | 30 / 0 → 26 / 0 |
| outside questions answered wrongly, of 40 | 0 | 0 |

**What it costs**: more words make the reader less sure of the old ones (35 → 27 and 30 → 26 answered; no wrong one).

**The first run was the harness's failure**: 2 of 39 grown, because it wanted the predicate `rel` and two separate
fields, while the author heads its rules with the relation's name and writes `cousins: …` on one line, in markdown.
`Grown.underRel` renames the single main predicate; the bench accepts both forms and refuses a meaning line that names
the asked person. These changes were made after seeing the failures.

Not claimed: the asker's examples come from the reference rules, so this shows the loop with a perfect asker; the
phrasings the new words are calibrated on were written by hand, a product would have to collect them; one run, one
author.

## 23. The door: any agent, through the gateway (2026-12-23)

`organs-door` (`weft.organs.door`) is the organs as tools. The agent gives the facts with each question; no model holds
them and none writes an answer.

| tool | what it does |
|---|---|
| `organ_ask` | a question + facts → `answered` (with `understood`, the meaning said back), `unsure` or `not_understood` |
| `organ_list` | the domains, the predicates of their facts, their relations |
| `organ_define` | a domain over the agent's own predicates, with relations as rules for `rel(X, Y)` |
| `organ_grow` | a question not understood + examples → an author writes rules; installed only if they give the examples |
| `organ_calibrate` | cases of known meaning → a bar for each word, tied to the reader that scored them |

A domain is a file `~/.cache/weft/organs/<name>.json` (`WEFT_ORGANS_DIR`); `family` is built in. The models are two
functions (`Models.score`, `Models.write`), so the door is tested without one (`DoorSuite`). okay-mlx gives them and
serves the tools on its `/mcp`: the reader is Qwen3.5-4B, the author the model loaded.

Seen live (okay-mlx on a test port, the reader 3.5-4B, uncalibrated; a smoke run, not a measure):
- `family`, 6 questions: 3 right (one in Russian), 2 of relations it has not said so, 1 read wrongly («who is Egor
  descended from» → descendants, margin 0.21; `understood` shows it).
- A domain defined with the words `reports` and `managers` was read as `other` for every question; with `direct
  reports`, `boss`, `colleagues`: 5 of 5 right, a near word («peers») and a foreign one («salary») not understood.
  **The words of a domain are part of its quality.**
- `organ_grow` with the 4B as author refused both relations tried: its rules did not give the examples, and nothing was
  installed. §22's growth was with Qwen4-35B as author.
