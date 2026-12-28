# SPRINT — okay-weft

## Now: abilities — a message's plan (opened 2026-12-28, the owner: "can the planning be iterative?")

- [x] The plan made step by step (specs/abilities.md): long questions 44 → 29 s, new ones 35 → 28 s, as often right.
  (DONE 2026-12-28)
- [x] Numbers of an answer that nobody stated, told by code (the model invented a room's windows): tried on 258 saved
  answers and dropped. Small numbers are reached from the message by one operation, so the windows passed; right values
  of a system of equations were told as strange. (DONE 2026-12-28)
- [ ] A computed value that is NOT in the answer: that is what the room's answer lacked (it was given 380 zł where
  418 follow). First see on the model how often a `Seen.Computed` turn drops or changes a value it was given; then
  either the values stand in the answer by code, before the model's words, or the model is asked again. The same would
  end the working out of proved values once more ("tickets", "raise"). Needs the model: after the night run of
  2026-12-28. Questions and scripts: okay-desk-private/trust.

## Now: steps — every step judged, no known answer (opened 2026-12-24, the owner's idea)

- [x] **The solver** (module `steps`, specs/steps.md): the model proposes a step, okay-proof's kernel judges it; an
  answer that hangs on a disputed reading is not given. 27 of 29 prose tasks, none wrong (the model alone: 28).
  (DONE 2026-12-25)
- [x] **Tasks the model alone answers wrongly** (`Unseen`, random by seed): on 48 the solver was never mended on, the
  model 45 right and 3 wrong, steps 41 right, 0 wrong, 7 no answer; the model's three are among the 41. (DONE 2026-12-25)
- [x] A draft first: measured, no better and twice as slow; off unless asked for. (DONE 2026-12-25)
- [x] `max`/`min` in statements, and where there is no proof the model's own answer, marked as not proved. On a new
  seed (23, 48 tasks): the model 44 right and 4 wrong, steps 45 right, 0 wrong, 3 no answer. (DONE 2026-12-25)
- [x] The largest and smallest: the best example first, then the proof. Seed 31, 48 tasks: the bound proved in all 12
  such tasks; steps 45 right, 0 wrong, 3 no answer; the model alone 48 right. (DONE 2026-12-25)
- [x] A lost number in an outvoted reading put right; values counted out of a remainder and bounds; plain facts first
  in a proof; the task over once its answer is known. Seed 41: steps 45 right, 0 wrong, 3 no answer (the model 47 and
  1 wrong); mended, seed 53: steps 48 right of 48 (the model 46 and 2 wrong), as fast. (DONE 2026-12-25)
- [x] Families where one has to reason (`Reasoned`: all integers, all reals, no bounds, dependent steps). Seeds 103,
  107, 109, 48 tasks each: steps 40, 47, 48 right; 0, 1, 0 wrong. The wrong one was a disputed QUESTION: one more
  reading must now agree. The model alone: all 144 right. The older families, seeds 61, 67, 71: 71 of 72, none wrong.
  (DONE 2026-12-26)
- [ ] Reasoning tasks the model alone gets WRONG: without them the solver's gain there cannot be measured. Then:
  suppositions that together cover everything joined (coins-4 of seed 41); a reading that swaps two numbers (load-4);
  nested cases of `never` (676 s once). New seeds: the spent ones are listed in specs/steps.md.
- [x] Harder families (`Harder`), one search tree, the engines as one list. Seeds 227 and 223, 72 tasks: steps 66 right,
  1 wrong, 5 no answer; the model alone 60 right, 11 wrong, 1 none. In `main`. (DONE 2026-12-26)
- [x] Notions (`between`, `exactly 2 of`), four outcomes, three mends of the reading. Seed 229, 48 tasks: 44 right, 1
  wrong, 3 none; the version before on the same 42, 2, 4; the model alone 42, 6, 0 (after a wrong key was mended). (DONE 2026-12-26)
- [x] Two more notions, "gives" (`moved`) and people counted by groups (`groups`). Seed 233: no gain, see specs/steps.md.
  (DONE 2026-12-26)
- [x] Tasks of others (GSM8K, MATH levels 4-5; `Bench file=...`). GSM8K 13 of 24 at first, 31 of 36 other ones once every
  quantity is to be named (the model alone 35); MATH 1 of 24: out of the language's reach. (DONE 2026-12-26)
- [x] **Merge and republish everything** (the owner, 2026-12-27: "merge all into main and republish, do not forget"), once
  the measures are no worse: okay-weft `steps` -> main; okay-proof `native` -> master; both republished on Pages as
  0.1.0 (never a new version), a clean ivy home builds; the other session's branches (grammar-list-break, parts-at-once,
  okay-mlx proved-ask) by that session, rebased second; then the gateway installed and its version checked.
  DONE 2026-12-28: okay-weft main a21b7f3 (steps, gravity, parts at once) and Pages; okay-proof 975c725; okay-mlx 8f42edd
  installed on :8090. Checked: a new project with empty caches solves by the published jar, its classes are the ones
  measured (1030d79); `conditions` is called on the installed gateway.
- [x] `steps-after` (measured 2026-12-28, no worse; merged): an unused number
  asked about whatever the question is; "the smallest that ..." written as a condition is asked for as min (of five such
  tasks 5 solved, 3 before); an answer that is a fraction is found by the search, without the model (the gateway has no
  model's steps, and refused them all); `conditions` tells a value, "e = 82", and what reaches it, not "e <= 82".
- [x] A count that comes to less than 0 in the answer's example (47 of 41 guests): asked about. (2026-12-28)
- [x] The meaning, with its unit, beside the value in `conditions`. (2026-12-28)
- [x] Conditions proved to contradict each other: the model is told them (`Reply.Cannot`), and says so: 3 of 3 asked on
  the gateway (27 legs of 10 animals; 40 euros of 3 and 6; ages 5 + 3 and 7). No change needed. (2026-12-28)
- [x] Joint work in English; an outvoted reading that only left something out is no doubt: main 56a2ada, installed on the
  gateway, the published classes are those measured. (2026-12-28)
- [x] A contradiction PROVED told as what was proved (`Reply.Partly`), not as "CANNOT": tried, TAKEN BACK (2026-12-28).
  18 tasks on the gateway, 46e70eb: a task with an answer (86, 44, 84 marbles) was called impossible, before it was
  right; the rule said beforehand was: not one. Of 8 with no answer all 8 were told so (before 7): stamps 28 s (before
  none in 420), coins 41 (287), but tickets 235 (37), sum 57 (25), guests 34 (9).
- [x] A reading that clashes with ITSELF is no contradiction of the task: "c2 = c2 - c2/2 - 6", one name for before and
  after, was a first reading of those marbles when asked again alone (the second reading was right, and it was solved).
  Written: an equation with one quantity on both sides that no amounts from 0 up meet is a doubt told to the reader
  (`Reading.itself`). Of 149 such equations kept from the measures it finds 7 more, all slips, none of a right answer.
  Measured (after18, tested46e; `Harder` 293: 48/0/0, 46/0/2; GSM8K 16: 30/2/4, 28/5/3, two keys wrong): the doubt was
  raised in none of 98 tasks, so it does no harm, and its use is not shown.
- [x] What clashes is most often no single condition: "a1 = a" at the start, "a = 48" at the end, and the later look at
  a contradiction could not mend it, being held to the same names. So conditions that contradict each other are a
  doubt told at the first reading, the fewest of them shown (`Reading.clash`). It goes in with the one above if, against
  tested46e: of 16 tasks with no answer none is given one more than before; on new tasks (`Harder` 307, GSM8K 17) none
  wrong on `Harder`, no more wrong by hand, at most 2 fewer right; on the marbles no fewer answered. (Said beforehand.)
  Measured (after19): NOT in: of 16 tasks with no answer 2 were given one, before none. "30 cups in two days" was left
  out by the settling reading, asked of the clash too with the names fixed; "how old" came to -160. `Harder` 307 47/0/1
  (46/0/2), GSM8K 17 32/1/3 (31/1/4), marbles 13 of 14 solved (12).
  Mended (after20): the clash is asked of the first reading alone; a settled reading that says only what a clashing one
  says, less, is not settled; "how old", "how long" cannot be less than 0. The same rule, on 8 more tasks with no
  answer (24), `Harder` 311, GSM8K 18, the marbles. (Said beforehand.)
  Measured (after20): IN. No answer given to any of 24 tasks that have none (tested46e: 1); marbles 14 of 14 solved (12
  of 14); `Harder` 311 47/0/1 (46/0/2); GSM8K 18 29/1/6 both, the same task wrong: a week's pay taken for a month's.
  One of `Harder` (liars-1) is lost to "with all that was read its conditions contradict each other". (2026-12-28)
- [ ] A contradiction told to the model again only after that is in, and only where no one of the 18 tasks nor of new
  ones with an answer is called impossible.
- [x] "The largest number of guests who can speak exactly two" went to `counting`, and 595 was told as exact, the key 14:
  the line of `conditions` says "the largest number of people who can speak two languages" now, that of `counting` "how
  many different sequences, codes or rolls of a given length". Choice test (2026-12-28): 6 of 6 such questions go to
  `conditions`, before 2 of 6; countings 4 of 4; 77 other messages, 0 changed; one of 4 easy tasks on rates goes to
  `arithmetic` now (two printers, 600 pages). On the gateway the guests are 14, proved, in 21 s. In
  graph/loop the peer session refuses a counting asked for a largest, and tells what numbers were left unused.
- [x] "Three times more points than" is read as 3 times (GSM8K 13, gsm-8: 10, the key 18): left so. Of 26 tasks of GSM8K
  with such words the keys mean "3 times as many" but in that one; "1/5 times more" adds a fifth, and is read so.
- [x] A right reading "d + d/5" of "1/5 more" was refused, the 1 being in no statement: mended. 36 tasks with such
  parts: 30/2/4 both, median 20 s, before 34 (neither "wrong" is one: the key adds the two numbers asked for, or takes
  1/4 of what is left); GSM8K 15 35/1/0, before 34/2/0 (one of them by a wrong key). (2026-12-28)
- [x] A word for what changes step by step (`Changes`): seeds 239, 241 of `Harder`, 3 and 4 of GSM8K, no wrong answer.
  (DONE 2026-12-27)
- [x] Empty readings: the reply told to be on one line; 25 of 36 read right at once, was 9. (DONE 2026-12-27)
- [x] A reading tested on worlds: the model's false alarms counted, 12 of 45 right conditions; not used in reading, see
  specs/steps.md. (DONE 2026-12-26)
- [~] A door in the gateway: the calculator "conditions" (`Proved`), okay-proof and steps on Scala Native. Left: the trial
  build, the choice among calculators measured again, installed.

## Now: organs — the three things not built (opened 2026-12-22, the owner: "all of these have to be done too")

Plan and measures: specs/organs.md. In order; a heavy model job only when no other one runs (memory: panic 2026-12-22).

- [x] **O1. The contract as code** (module `organs`, §11): a space of meanings + an exact engine + fast handlers,
  checked by law before install; reading through the `Weigh` effect with a bar; calibration; routing. No model. (DONE 2026-12-22)
- [x] **O1b. A `Weigh` handler on a real model, and real engines** (`organs-model`, `organs-engines`, `organs-bench`,
  §13, 2026-12-22): under the bar 4B reads 90 (sums) and 72 (kin) of 120 with 4 and 2 wrong; 0.6B untrained is mostly
  asked.
- [x] **O2. Moving the frame reader** (§10, E1b): distil the old reader's choices into the new host. Measured
  2026-12-22: 877 (old) → 831 distilled, 921 labelled. Left: soft targets, warm start.
- [~] **O3. Write into the residual** and authored organs (§6, E2–E4): the write is built (§12, `ResidualWrite`,
  laws on the reference backend, 2026-12-22). E3 measured on 1.7B (§14): the scale needed a ceiling; two activation
  writes do not compose, with it or without.
- [x] **E2, back by a write** (§17, 2026-12-22): a compiled vector at one position reads as the token does (139/136,
  144/144 of 144); two values summed into one position 92/121 and 120/128.
- [x] **E4, authored organs** (§15, 2026-12-22): the model writes Datalog rules, a gate of example families installs
  them. Qwen3.5-4B wrote 3 of 11, Qwen4-35B 7, all right; no wrong program passed four families. Joined to the reader
  (§16). `other` and a bar per word (§18): no wrong answer on far outside questions, 14–19 of 64 on near ones; coverage
  after growth 34–48 of 112 instead of 0–8. §19: with more calibration 46–66 of 120; the errors are the broader word
  for a narrower relation, and direction turned round. §20: a line of meaning beside each word: under bars 55 and 85
  of 120 (from 46 and 66). §21: a second wording of the lines (edges stated) closes more of the near outside before
  growth (16 → 11 under bars) but answers less after it (55 → 48); the first wording kept. Left: a broader word taken
  for an unoffered narrower one under no bar, and the coverage under the bars.
  §22: declined → grown → understood: 6 relations grown from the declined questions, all right on 500 families;
  their questions from 0 to 33 and 44 of 48 under bars, none wrong. Left: a real asker, collected phrasings.

## Now: memory and native (opened 2026-12-09, the owner: "the memory ceiling, cold prefixes to disk, programs as data;
## the rest into the sprint and the backlog")

In order; each: its test, commit + push, `sbt appNative/nativeLink`, the okay-mlx children restarted
(`pkill -f "okay-weft-run serve"`), docs (SPEC/README) in the same commit.

- [x] **A memory ceiling in okay-mlx** (DONE 2026-12-09, okay-mlx ff03958: Ceiling.scala, 503 memory_ceiling, /admin/status ceiling) (okay-mlx repo): today two different big models refuse each other (BigModel
  lock) and the gateway never unloads an idle one for another. Wanted: ONE ceiling for everything the gateway and its
  weft children hold (weights pages, caches, prefix stores) — `OKAY_MLX_MEMORY_GB` or a share of RAM; a request that
  does not fit makes the idle holders give back (unload the idle model, shrink prefix stores, `/admin/unload` of a weft
  child) before it is refused; refused only when what is busy is already over. Done when: Qwen4 busy + a request for
  another big model waits or answers 503 with who holds what (not a stack trace); an idle Qwen4 is unloaded for it;
  `/admin/status` shows the ceiling and each holder's share.
- [x] **Cold prefixes to disk under pressure** (DONE 2026-12-09: Engine.remember spills evicted states, Pressure.forced for tests, DiskPrefixes keeps shorter checkpoints; Qwen4Suite test) (okay-weft Engine): when `Pressure.share` drops, the held states that
  would be thrown away are written to `DiskPrefixes` first (oldest first, those over `WEFT_DISK_FROM` tokens) and only
  then released; a later turn reads them back. Done when: a test with a forced low share (the share is injectable)
  shows entries leaving memory AND a following generate reusing the saved prefix (`reused` > 0, same tokens).
- [x] **Model programs as data** (DONE 2026-12-09 as the smallest form: `okay_patch` {eos, add_eos, logit_scale}, Patch.scala, `weft create patch`; same tokens native and JVM; richer patches — token bias, softcap, per-layer scales — need ops the core lacks (tanh) and go to the backlog; jars stay JVM) (okay-weft models/run): a model's own program (`okay_program` in config.json:
  {"jar","class"}) is a JVM class loader — JVM only. Wanted: the program as DATA the same on JVM and native — a
  `Tensor`-effect program description the family interprets (the reading of `weft create program`'s output as a value,
  not a class). First: read how programs are used (Create.scala, LmFamily.parse, CreateSuite) and write the smallest
  data form that covers them in specs; then the interpreter, then `weft create` writing it; the jar path stays for
  old models. Done when: a created program runs under `bin/weft-native` with the same tokens as under the JVM.

## Now: ideas from LookAtMyQuant (opened 2026-12-10; the plan and measures live in okay-mlx/SPRINT.md)

- [x] **`Resident(experts, alpha)`** (2d4f180, SPEC §15.1 table): the router leans to the experts in a hot slot now;
  `WEFT_EXPERT_FAVOUR` = alpha, 0 = off; reference = ones; MlxSuite: ones without a tier, 1 + alpha with one. NOT
  measured: the gateway runs the published weft jars, so it reaches the gateway at the next weft release.
- [ ] Measure it with the Qwen4 hot tier (`WEFT_EXPERT_SLOTS=32`): hits/misses (`WEFT_PROFILE`), tok/s, tokens against
  alpha 0 — after mlx-scala's `qwen4Lean` gives the target alpha.
- [ ] Bits by sensitivity (KL per group + knapsack) as a `weft create` step on the experts; PLE table pressure.

## Next (in order, from the 2026-12-09 review)

- [~] Native build checked: core/models/app suites pass on native (2026-12-09: 29+16+4); speed vs JVM on a quiet machine still to measure.
- [ ] The shared BigModel lock seen live: Qwen4 in stable and next at once; RSS/swap not doubled.
- [x] okay-mlx `channels.sh build` relinks the native weft (2026-12-09).
- [x] Docs: README of Weft — cross build, bin/weft-native, memory knobs (2026-12-09).
- [ ] MTP drafts re-measured on a quiet machine (a script that refuses under load); off by default if no gain.

## Now: small models taught by exact checks (opened 2026-12-10; the owner: "programs in weights and training small
## models for a project — Weft as the one way to run and patch them; the orchestra uses neuro-symbolic subsystems and
## subagents")

The other session owns the orchestra's symbolic side (Prog = the program subagent, `calc`, planner prompt); this one
builds the teaching loop beside it, in files it does not edit. In order, each with its measure:

- [x] Record: `ORCH_SFT=<file>` makes `orchestrate` write every planner/executor exchange per task (Chat.tapped).
- [x] Distill (okay-orchestra `Distill.scala`): keep the exchanges of tasks the checker accepted, as prompt/completion
  lines (`repair` marks a retry). The exact check is the teacher.
- [ ] Collect on training seeds (NOT the held-out seed 7): Qwen4 plans + executes, `prog` nodes written by the executor.
- [ ] Train a LoRA on the program-writing exchanges (mlx-scala `Lora`, Qwen3.5-4B / 0.6B), save as an adapter;
  Weft serves it as `<repo>+<adapter>` (SPEC §16 adapters).
- [ ] Held-out run (seed 7, same 39 tasks): the small model with the adapter against itself without, and against
  Qwen4; report per area; the adapter is promoted only if no area falls (SPEC §17.7).
- [ ] Planner next (grammar-decoded, 17.6 step 4), then programs-in-weights (okay-inlay blocks) for the steps a
  program does exactly (counting, lookup) — after the first loop is measured.

### Throughput of the graph (found 2026-12-11, in order of expected gain; measure each on a quiet machine)

The graph and the solver send many short requests (a controller turn of ~100 tokens, node answers, CoT of 1–3k) to ONE
resident Qwen4; they wait for each other.
- [x] **Batch in the gateway: measured, not for Qwen4.** `Qwen4.stepMany` is a loop of single steps (the weights of the
  experts are read per sequence; a MoE with many experts gains nothing from rows that pick different experts), so a
  `BatchEngine` under Qwen4 would not be faster. The dense Qwen3.5-4B in okay-mlx's own batcher IS: 4 parallel 300-token
  requests took 21.9 s against 17.8 s for one (2026-12-11, ~3.2x aggregate). Consequence: small steps go to the 4B, many at
  once; Qwen4 only where its strength is needed (`think`).
- [ ] **Batch AND prefix reuse together (dense models only).** BatchEngine ignores `reuse` (SPEC §16 limit), so every controller turn
  re-reads its system prompt and the problem; the solver's turns share a long prefix. §17.8 step 4.
- [ ] **Chunked prefill in the batch**, so a 3k-token prompt does not stall the others (SPEC §16 limit).
- [ ] **Clients in parallel**: `orchestrate`/`routed`/`agentic` run tasks one after another; N tasks at once give the
  batch its rows (only worth it after the first item).
- [ ] **A small model where the step is small**: controller turns and `prog` writers on Qwen3.5-4B (130 tok/s) beside
  Qwen4 for `think`; both resident = 22 + 3 GB (the ceiling allows). Accuracy to be measured per instrument.
- [ ] **MTP drafts on Qwen4** (speculative decoding) re-measured; the CoT is long and predictable.

- [~] **Qwen4 `stepMany` is one pass over the rows** (2026-12-11, written, NOT yet run on the real model — the machine
  swaps (9 of 10 GB used) and a third Qwen4 would hurt every session on it): hyper-connections, projections, experts,
  back-writes, final mixer and head on the B rows at once; PLE, attention/indexer and the linear state a row at a time
  (`Qwen4.stepBatched`; `WEFT_QWEN4_BATCH=0` = the old loop of `step`s). Test `Qwen4Suite` "B sequences stepped together
  give each one's own choice" (top choice equal, bf16 noise < 4) — run it with the machine quiet, then measure
  `weft bench-batch` on Qwen4 at B = 1, 2, 4. If no faster than the loop, it is not worth keeping.

## Batching end to end (2026-12-11)
- [x] Batcher takes grammar constraints; `WeftBackend` serves a concurrent `Generator`; `WEFT_BATCH=1` (no adapter) picks
  `BatchEngine`. Measured: `weft serve Qwen3-0.6B-4bit --batch`, 4 requests x 120 tokens: 3.8 s one by one, 1.7 s together (2.3x).
- [ ] Qwen4 batched `stepMany` on the real model (Qwen4Suite test written) — waits for free memory.
- [ ] `WEFT_BATCH=1` in the gateway service plists — after the Qwen4 check, since a weft/ Qwen4 model would take that path.
- [x] Chunked prefill and prefix reuse in the batch (2026-12-11, SPEC §16): BatchSuite 5/5 on Qwen3-0.6B and Qwen3.5-0.8B
  (a second turn reuses 30 of 40 and 40 of 51 tokens, answers equal to the whole prompt's).
- [x] `WEFT_BATCH=1` on in both okay-mlx services (plists; a plist change needs bootout+bootstrap, not kickstart). Through the
  gateway, `weft/Qwen3-0.6B-4bit`, 4 requests x 100 tokens: 3.1 s one by one, 1.27 s together (2.5x). Qwen4 is left out
  (`WEFT_BATCH=all` includes it) until Qwen4Suite's batched-vs-alone test has run on the real model (22 GB: waits for memory).
- NOTE: weft `graph` depends on okay-calc 0.1.0, not yet on its Pages maven; okay-mlx builds resolve it from ivy-local
  (`sbt publishLocal` in okay-calc). Publish okay-calc (its RELEASING.md) before the next clean build elsewhere.

## The orchestrator after the grammar (2026-12-11)
- [ ] The planner asked only when a decision is needed: `Engine.loop` calls `Planner.extend` after EVERY level; skip it
  when the level had no Failed/Refuted, the answer is not ready and ready nodes remain. The token win of orch runs;
  EngineSuite with a host that counts its calls.
- [ ] The answer node never Failed while a dependency is Proved - `Engine.rescue` covers a level's result; a BLOCKED
  answer (one dep Failed, one Proved) is not rescued yet.
- [x] The `prog` grammar: `ProgGrammar` beside `PlanGrammar` (a `GrammarMode`), name "prog" in `response_format`
  (`Write.Request.lang`, `Chat.ask`, `WeftBackend`, `PlanPort` by name). 9375a98 + f02ceb6. Smoke on :8091 (Qwen3.5-4B,
  one task, ORCH_PLANS/ORCH_TRACE in a temp dir): 3 nodes, a prog node, Answered 7716 (expected 7716).
- [x] THE READER's first slice: `OptionsGrammar` (SPEC §17.6) - a finite Choice decoded only among its schema's
  options, name "options" with the symbols in `kind` (`Chat.request`, `WeftBackend`, `PlanPort`), sent for every
  Choice node; the planner's reader recipe (options are the answers themselves). ddecd07 + 8719e02 + 7a2ce06.
  Smoke on :8091: two readers in a plan, each exactly one option, vote -> answer.
- [x] The reader's symbol USED, and checked: `Plan.check` refuses a number taken from a choice with no numeric option
  (a calc naming it, a pick or vote into a number schema) and a route whose reader names no dependency; `how route`
  sends on the candidate its reader names (PlanJson, RemoteExec.routed). The plan grammar keeps the options of each
  node written, writes a route only of an eligible reader and all its symbols, and leaves a non-numeric choice out of
  a calc's variables. 043ed69. EngineSuite + PlanGrammarSuite cover them.
- [x] A route plan smoked on :8091: a hand-written 4-node plan (check choice:x -> prog x -> route -> pick) ran
  Answered 42; the reader said exactly `x`, the route "routed to x".
- [x] A TRAINED reader (the first one): LoRA on Qwen3-0.6B-4bit (`scripts/train.sh`) for the capability of a step -
  calc | prog | model - under the options grammar. First set (24 train, 9 held out, 8 epochs, rank 8, 18 s): 5/9
  untrained, 7/9 with the adapter. Second set (48 train, 18 held out on templates never trained, 8 epochs, 37 s):
  **10/18 -> 16/18** (`reader-tools2`). Small data, a small model: the mechanism is what it shows. Adapters in
  ~/.okay-mlx/adapters.
- [ ] Next: more reader data (a held-out generator per domain) and the adapter in the orchestra's plan; a live run
  where the planner itself writes a route (it needs >4 nodes to be useful: the cap is ORCH_MAX_NODES on the GATEWAY).
- [ ] The three Qwen4 A/Bs (extending planner, plan granularity 4 against 8, calc promotion) - wait for a free :8090.

## Now: the orchestra on 35B — speed and quality (opened 2026-12-15; results in okay-orchestra/RESULTS.md)

Run: okay-orchestra/runs/all35.sh (35B for every role, ORCH_PAR=2, n=2 early stop, twins in both paths: weft Batcher
5c58cb5, plain path mlx-scala `Session.shareEnd` + okay-mlx b69964d; stable 20261215-065946).

- [x] **1. Memory first.** (DONE 2026-12-15: no swap activity, 53% free; not the cause. The cause: program writers ran to the 1500-token limit — ProgGrammar accepted prose (`a b` = two statements), allowed comments (unbounded) and masked the stop after a last line without a newline; fixed 3 commits, okay-weft 0.1.0 republished, stable 20261215-072245; 54 tokens/1 s instead of 600/41 s)
  (was: Swap 4.8 of 6 GB used while 4 requests decode at 2.5–2.8 tok/s each. Check who else holds
  memory; compare 32 vs 64 hot experts and the ladder (is it too eager?) on the live load (okay-live-load-tuning rule).
  Done when: a measured table (tok/s, swap) and the setting kept or changed.)
- [ ] **2. Concurrency by seconds per task.** ORCH_PAR=1 vs 2 (4 vs 2 requests at once): measure seconds per task,
  not tok/s. Done when: both numbers on the same 5 tasks.
- [ ] **3. A mark at the roles' shared system prompt** (okay-mlx / mlx-scala): the roles differ but share ~335 tokens;
  make the cache take them always, not only on a lucky order.
- [ ] **4. Planning improvements from data** (all35 first run 36/39; the 3 wrong were writer defects, fixed same day, rerun 3/3; full rerun on the final version: 38/39, 2h55m — the one wrong: stoich-L3, writers' one-line formula; next: a check that a limiting-reagent program compares the reagents): after 8–10 tasks, split failures by stage (planning / budget / executor /
  voting), compare with Qwen4 CoT 35/39 and agentic 37–38/39; fix the biggest stage; RESULTS.md + memory.
- [ ] **5. Early exit statistics**: how often the two level-1 programs disagree (so greedy runs as third); if nearly
  always, the saving is small.
- [ ] **6. mlx-scala: no `MessageDigest` on Native** (PrefixStore.fileHash, ContextLog): own SHA-256, so feature/qwen4
  builds under Scala Native 0.5 and releases need no v0.1.0 detour.
- [ ] **7. twins test on a worktree**: PrefixCacheSuite twins test passed on feature/qwen4; rerun in mlx-scala-twins
  with MLX_SCALA_LIB set (the library path failed there).
- [ ] **8. Backlog notes**: gateway heap (GC_MAXIMUM_HEAP_SIZE 5g cap, Immix never returns memory); Constraint per-mode
  cache of allowed tokens.

- [ ] **9. Gateway timing**: a request stopped early (n answers, first wins) reports `tokens 0` and a negative `prefill_ms`
  in /admin/status `recent`; fix the accounting.
- [ ] **10. Other roles at the token limit**: check planner/thinker replies for runs to max_tokens in the new run's sft.

- [ ] **11. Slow but right**: counting-L1/L3, beam-L1/L3, probing-L3 take 1500–2450 s (verify/compute loops) — read their traces, find the loop that does not pay.
- [ ] **12. Empty choices after idle**: n=8 on a fresh prompt returned empty/`length` choices three times right after the gateway was idle (not reproduced in 15 later calls); suspect the idle memory fit closing generations — try after an idle pause.

## Now: the loop through an agent (opened 2026-12-22, the owner: "запиши всё в спринт ... и начинай")

The loop is on the graph door (`loop_solve`, 545fb92). Through `opencode run` 2/2 right, but the agent retold the NPV
with its own slips (375.67 for 375.66) and spent minutes on its own prompt for a 6 s loop. The gateway side (waiting,
one prefix computed once, interactive first, warm system prompts) is okay-mlx's SPRINT "agents on one gateway".

- [x] **Exact numbers passed on**: `loop_solve`'s description tells the agent to report the answer and `because` as
  they came back, not recomputed. Checked live once (an NPV through `opencode run`).
- [x] **Measured through an agent** (DONE 2026-12-22, okay-orchestra 7558f1c, RESULTS.md "agent"): the 13 L2 tasks
  of tasks1 + one s12b through `opencode run` (Agent.scala, Compare.scala): the agent called `loop_solve` by itself on
  1 of 14 (and kept the loop's right answer there); right 10/13 against plain CoT 11/13 and the loop alone 12/13 — its
  misses its own arithmetic in short replies; 44–159 s a task, 813 s with the loop (503 s inside it).
- [x] **A light agent for "solve and answer"** (DONE 2026-12-22, okay-orchestra 0310dde, RESULTS.md "agent-light"):
  the same 14 through okay-agent (1.9k-token prompt, the same door): 11/13 (12 in substance), `loop_solve` called
  by itself on 10 of 14 against opencode's 1 — the short prompt is what makes an agent use the loop. The guess "the
  cost is the prompt" was half right: wall a task median 116 s against 121 s, the loop itself (plan + run on Qwen4)
  60–250 s; one run lost 2047 s calling `graph_solve` and polling `graph_status`.
- [~] **The door says when, and hides the old one** (0e93159, okay-orchestra 7ddc7c4 "agent-door2"): the door lists
  the loop's tools alone (`graph_*` with WEFT_DOOR_GRAPH=1), `loop_solve` says call it first. okay-agent: 12/13, the
  loop on 13 of 14, no `graph_solve`, ~65 s a task — DONE for it. opencode: 0 of 13, 9/13 — the description does not
  move it; its 13k-token coding prompt wins.
- [x] **opencode puts the loop in its way** (DONE 2026-12-22, okay-orchestra f108f1a "agent-solve"): an opencode agent
  of its own (okay-orchestra agents/solve-opencode.json, `opencode run --agent solve`): the loop called on 13 of 13,
  its answer right 13 of 13, the agent's text right 13/13 in substance; median 143 s a task (the loop 5–88 s, the
  rest opencode's own turns). To use it in a project: that `agent` block in its opencode.json.
- [~] **A refusal is said, not guessed** (cb4992a: a refusal's result carries `say` — tell the user, do not answer;
  LoopDoorSuite): not seen live yet — two reruns of assignment through okay-agent got no refusal. Done when: a
  refusal in a live run and the agent saying it.
- [~] **A loop longer than its wait** (5f18932, LoopDoorSuite `follow`): THE CAUSE was okay-agent's MCP call timeout
  (120 s, okay-agent Mcp.scala): `loop_solve` waited 300 s, so a long loop's call failed and the agent polled
  `loop_status` (an instant read) until its 8 turns were gone (assignment, 407 s). Now `loop_status` waits for the
  end (`wait_seconds`) and both waits are 100 s by default. Live 2026-12-22: assignment L2 and L3 through okay-agent
  right in 55 s and 21 s — the loops were short, the long path not exercised. Done when: a 400 s loop answered
  through okay-agent within its turns.
- [x] **One model for every agent** (DONE 2026-12-23, specs/composite.md; okay-weft cba9850..HEAD, okay-orchestra
  4ba6340 RESULTS.md "composite"): `weft composite` serves `okay/composite` on OpenAI chat, Anthropic messages and
  OpenAI Responses; the model behind routes each agent turn (needs tools? then an exact task?), `solve` runs the loop
  and answers the turn, the rest goes to the gateway as it came. The 13 L2 tasks with nothing configured but the model,
  four rounds: opencode default 12–13/13, okay-agent 12–13, Claude Code 12–13, codex 11–13 (round 4: 12, 12, 12,
  13); every miss a task the router passed; coding messages with computed content `pass` in each agent, files right.
  Open: the router's residual flips under load (code to trace read as "needs tools"); a follow-up turn after a
  `solve` is the agent's own.

## Next: the loop of §17.12 — model of the task, hypotheses, checks, analysis (owner's design 2026-12-16)

- [ ] **L1. A harder set** (okay-orchestra): ~30 tasks where the first hypothesis is often wrong / the model of the task
  must be amended (multi-constraint puzzles, scheduling with conflicts, circuits with two readings, unit-heavy chains);
  exact keys; tasks1 stays the regression bar. Done when: the current `agentic` is measured on it (the baseline).
- [~] **L2. The model as data** (types DONE 2026-12-16: graph/.../loop/Model.scala — Problem + 10 classes, Q with okay-calc dimension, Ask, Mention, Graph, `mentions`/`graph`; ModelSuite 5 tests; grammar + JSON codec DONE: ModelGrammar.scala (Sch schema → derivative grammar G → SchemaMode for the gateway port), ModelJson.scala (schema, encode, decode with errors in words), ModelJsonSuite 4 tests; wiring the grammar into the gateway port ("model" mode) is NEXT): sealed types per problem class (start with the three that failed: reaction, hash table,
  counting with constraints) + a grammar so the model writes them typed; `Result.value` carries it. Done when: a test
  where a model of the task that does not typecheck is refused at the token, and the three classes round-trip.
- [~] **L2b. (validator DONE 2026-12-16: loop/Validate.scala — typed, complete against prose, consistent; ValidateSuite 7 tests; Modeller.scala: writer retry loop, error then small analysis, 3 tries then Unreadable, DONE (writer = function; Write-effect wiring + gateway "model" mode NEXT)) Validate the model before any hypothesis** (owner's rule): typecheck + completeness against the prose + consistency
  of units; on a failure the error, then a small analysis of it (field/edge, words of the problem, the repair) printed after
  it, both fed back to the writer, a few tries, then "unreadable" loudly. Done when: tests with a model missing a given number,
  a unit clash and a loose edge — each refused with its analysis; a repaired one accepted.
- [~] **L3. (exact solvers DONE 2026-12-17: loop/Solve.scala — hashing, counting, statements, grid, scheduling, loan, reaction; SolveSuite 8 tests; Loop.scala: Hypothesis, Verdict, Analysis, Store (memory/disk), Host, Loop.run — the whole cycle with contexts on disk, amend + new cycle, exit; LoopSuite 4 tests; L4/L6 mostly covered by it; the real Host (gateway "model" mode, Qwen) NEXT) Hypotheses and subagent checks**: `Assume` nodes over the model, each check given its slice; exact where a tool
  can. Done when: on the hash-table and reaction tasks the hypotheses are checked by programs generated FROM the model.
- [ ] **L4. The Analyse step**: one node reading the model and all verdicts, answering or amending (new model slice +
  hypotheses); a round and token budget; the trace shows every round. Done when: the loop reaches an answer on a task
  whose first hypothesis is wrong.
- [ ] **L4b. All refuted -> diagnose, check the causes at once, new cycle or exit**: the analysis of the model and the causes
  printed; each cause checked at once; a confirmed cause amends the model and starts a new cycle; none -> exit with the
  analysis and refutations as the result (never a guess). Done when: a task whose model has a wrong shared assumption is
  repaired in the second cycle, and one with no diagnosable cause exits with the analysis.
- [ ] **L6. Context on disk per step**: every step saves input/output/trace under the run directory (`Disk`), with the ids it
  rests on; a step is given a slice assembled from named files; a run resumes from the files and a failed step re-runs alone.
  Done when: a run killed after step 3 continues from step 4 with the same result, and the trace is readable from the files.
- [ ] **L5. Compare**: loop vs `agentic` on L1's set and tasks1 (accuracy, tokens, seconds); keep the loop only where it
  pays; an easy single-step task goes straight to `solve`.
