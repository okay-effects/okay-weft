# Using organs: a small model that understands, exact engines that answer

This guide is for someone who wants to **put this to work**: an application whose users ask questions in their own
words, in several languages, and must get answers they can trust, from a model small enough for a phone's browser.
The design is in [specs/organs.md](../specs/organs.md). The measurements are in its §9. This guide covers what you
can do with it, how to do it, and what you can promise.

## 1. What you get

```
question in words ──► small model ──► the MEANING, chosen from a finite set ──► exact engine ──► answer
 (en, ru, uk, pl…)     (reads only)    said back in words: "you asked: …"       (rules, SQL,     + how it was
                                       or a question back, when unsure          Datalog, units)    computed
```

- **The model only reads.** It never writes the answer, a number or a program. It chooses what the question means,
  among options the data and the rules offer, so it cannot invent a column, a rule or a value.
- **Exact engines answer**: a query over tables, Datalog rules, arithmetic with units (okay-calc), symdex over code.
  Each engine has a reference that defines what it means, and every faster version is checked against it.
- **A calibrated bar decides when to answer.** Below the bar the application asks the user ("did you mean the sum
  or the count?") instead of guessing. The bar is set from measured data so that wrong answers stay under a chosen
  rate, for example 5%.
- **The meaning is said back** in the user's language, so the user can see what was understood before trusting the
  number.
- **Engines are organs.** A new ability (a tax rule set, a units table, a code index) is an engine added beside the
  model. The model's weights are not changed.

## 2. When to use it, and when not

Use it when:
- the questions belong to a **domain with a structure**: tables, rules, statutes, a code base, units, a book's
  problems;
- a **wrong answer costs** something (money, taxes, legal status), so asking back is better than guessing;
- it must run **offline or cheaply**: in a browser, on a phone, on your own machine, with no cloud model.

Do not use it for:
- open conversation, writing texts, or summarizing: there is no finite set of meanings to choose from;
- domains with no exact engine: then there is nothing to guarantee, and a plain chat model is simpler.

## 3. Where it already runs

| application | the domain | what the reader does | engine |
|---|---|---|---|
| okay-desk (live page) | your own tables (CSV, JSON) | reads a question into a query frame | relational engine, Datalog |
| okay-tax (live) | Polish take-home pay, statutes | routes a question to the rules it needs | rules computed exactly |
| okay-migrant (live) | an immigrant's legal paths in Poland | routes own-words questions to areas | rules from the studied law |
| okay-invest (live) | accounts, taxes, plans | reads the user's question in the page | exact tax and plan engines |
| symdex `ask` (unreleased) | a code base | "who calls X", "what breaks if I change Y" | Datalog over the index |

All of them follow the same pattern: a finite space of meanings, an exact engine behind it, and a reader with a bar.

## 4. Building one for your domain

1. **Write the space of meanings** with okay-frames (`Space[D, T]`: `next` gives the next hole and its options,
   `assemble` builds the term, `say` and `parse` turn it into words and back). Check it with `Laws.reach`,
   `Laws.roundTrip` and `Laws.distinct`: every intended meaning is reachable, it is said back without loss, and two
   different meanings are never said the same way.

   ```scala
   resolvers += "okay-frames" at "https://okay-effects.github.io/okay-frames/maven"
   libraryDependencies += "io.github.okay-effects" %%% "okay-frames" % "0.1.0"
   ```

2. **Put the engine behind it**: a function from the term to the answer, with a reference version and tests against
   hand-computed results. Use the family's engines first: okay-datalog, okay-calc, okay-store, symdex.

3. **Get a reader.** Collect questions with their meant terms. A teacher model writes them and the engine checks
   them; the `teach-a-model` skill walks through it, and okay-desk `docs/toolkit.md` lists the commands. Train the
   reader on the small model (Qwen3-0.6B fits a phone's browser).

4. **Calibrate the bar** on questions the reader was not trained on: pick the wrong-rate you can accept, and
   `Measure.of` gives right / asked / wrong. Ship the bar with the reader.

5. **Ship it.** In a page, on the phone (WebGPU, else WebGL2, else CPU through okay-llm), or on a server through
   okay-mlx. The page runs the same program as the tests (okay-ui).

## 5. Moving your reader to a new model

New models come out, and the phone of next year runs a bigger one. With organs you do not start again: the reader's
knowledge (the core) is kept, and only a small socket is made for the new model. Measured on Qwen3-0.6B → 1.7B
(specs/organs.md §9):

1. **Fit the socket with no labels.** Run your questions (unlabelled; they cost nothing) through both models. A
   linear map then learns to predict the old model's states from the new one's.
2. **Choose its one setting with no labels.** Hold out some questions of the kind your users ask and keep the
   setting (λ) at which the map predicts the old states best. In the measurement this was also where reading was
   best.
3. **Start the new reader from the old one** (the core composed with the socket) and train it on whatever labels
   you have.
4. **Calibrate the bar again** on the new model.

What this gave:
- with **25 labels**, 46.8% of questions read fully right, against 21.7% when trained from scratch; trained from
  scratch, the new model needs about 200 labels to get there;
- with **all labels**, the warm-started reader was still at or above the one trained from scratch (75.3% against
  72.5% on generated questions);
- **the bar held** in every run on generated questions: chosen at 5%, measured 1.8–4.6%.

On 1004 questions people wrote (never trained on), with 25 labels: 37.4% right warm-started against 23.7% from
scratch; with all labels the two are equal (62.5% and 62.6%). The bar held there too (1.6–3.4% for 5%).

**The frame reader** (the best one, a LoRA) also moves, by learning the old reader's choices: with no labels the
new model kept 831 of 1004 natural questions right against the old reader's 877; trained on labels it reached 921.
So distil when the new model has no labelled data, and train on labels when it has them.

Today this is a bench, not yet a library: okay-desk `bench/.../SocketTransfer.scala`.

```sh
# in okay-desk; states are cached in okay-desk-private/e1/states, so only the first run reads the models
E1_NATURAL=<test pairs.jsonl> E1_LAMBDA=100 E1_WARM_STEPS=300 \
  sbt "bench/runMain okay.desk.bench.SocketTransfer"
# the label-free choice of λ: E1_POOL=1 E1_LAMBDAS=1,10,30,100,300,1000
```

## 6. What you can promise your users

| part | what it guarantees | how it is checked |
|---|---|---|
| the engine | the answer is exact for the meaning it was given | reference handler, tests by hand, laws |
| the space of meanings | only meanings that make sense can be read | `Laws.reach`, `roundTrip`, `distinct` |
| the bar | wrong answers stay under the chosen rate, for questions like the calibration set | right / asked / wrong on held-out questions |
| the said-back meaning | the user sees what was understood | produced from the term, not by the model |

What cannot be promised: that a question unlike anything calibrated is read right. The bar is valid for questions
like the ones it was set on, so collect your users' real questions and recalibrate from them.

## 7. What is there, and what is not yet

There, as code:
- **Give each word a line of meaning** in the prompt (§20, `Kin.lines`): more answers under the bar at the same errors.
- **The way out of a space** (`Read.other`) and a **bar for each word** (`Bar.perWord`), §18: use both for an organ
  people may ask anything.
- **The organ contract** (`weft.organs`, specs/organs.md §11): laws checked before an organ can be read, the model as
  the `Weigh` effect, the bar, a person's word to resume, routing among organs.
- **A write into the residual stream** (`weft.models.ResidualWrite`, §12), with a policy and a journal.
- **The model's part on a real model** (`organs-model`, `ModelWeigh`) and two engines, exact arithmetic and kinship
  over facts (`organs-engines`), §13. Untouched 4B under the bar answers 94 and 74 of 120 with 4 and 2 wrong; an
  untouched 0.6B mostly asks.

- **Growing what is missing** (§22, `GrowBench`): keep the questions the reader declines, give a few examples of
  what each means, and an author model writes the new relation; the examples decide whether it is installed.
  6 relations grown this way, their questions from none answered to 33–44 of 48 with none wrong. The examples
  were simulated, and the new words' calibration phrasings were written by hand.

Not yet:
- training that makes a small model enough for a new organ (the readers of §2–§3 are not yet wired to `Weigh`);
- moving a reader as a library (it is two benches), soft targets and a warm start for the frame reader;
- a result brought back by a write is measured (§17): as good as the token for one value, which saves nothing. Organs the model authors itself work as a loop (E4, §15) but a 4B model
  writes the simple ones (3 of 11), Qwen4-35B 7. A write was tried on a real
  model (E3, §14): it switches a mode weakly, and two writes do not combine — use a prompt for modes.

## 8. From any agent (through okay-mlx)

The gateway serves the organs on `http://127.0.0.1:8090/mcp`. Add it to the agent once:

    opencode:     "mcp": { "okay-mlx": { "type": "remote", "url": "http://127.0.0.1:8090/mcp" } }
    Claude Code:  claude mcp add --transport http okay-mlx http://127.0.0.1:8090/mcp

Then the agent has `organ_ask`, `organ_list`, `organ_define`, `organ_grow`, `organ_calibrate` (specs/organs.md §23).
For your own data: `organ_define` once (your predicates and the relations, named by the nouns people say), then
`organ_ask` with the facts. Read `understood` before using an answer: without `organ_calibrate` the reader can pick the
wrong relation.

    organ_ask {"organ":"family","question":"Who are the grandchildren of Olga?",
               "facts":[["parent","Olga","Anna"],["parent","Anna","Vera"]]}
    → {"state":"answered","understood":"the grandchildren of Olga","answer":["Vera"], …}
