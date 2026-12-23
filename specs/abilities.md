# Abilities: one way to extend a local model

Status: PROPOSED 2026-12-23, for the owner's word. Built so far: §3's turn, as `okay.llm.Abled` (okay-llm, branch
`abilities`), tested with a scripted model only. Everything else marked *not built* is not. It joins what exists:
[organs.md](organs.md), [loop.md](loop.md), [composite.md](composite.md).

## 1. The claim

A local model served by our gateway gains **abilities**: things it can do exactly, that it could not do or did
unreliably. It keeps them, it can gain new ones, and any agent that talks to the gateway gets them with nothing to
configure, because they are the model's and not the client's.

Scope (the owner, 2026-12-23): local models, through the local gateway. Models elsewhere are not a goal. MCP is a way
to give the model MORE (§5), never the border of what it can do.

Why inside the gateway: a tool offered to a client is subject to the client's prompt. opencode's default agent called
`loop_solve` on 0 of 13 tasks, an agent told to on 13 of 13 (okay-orchestra RESULTS, "agent-door2", "agent-solve").
The gateway sees every turn, writes the prompt the model reads, and controls each token.

## 2. An ability

| part | what it is |
|---|---|
| meaning | the typed question it answers; the model only produces this |
| engine | computes the answer from the meaning; exact; knows no model |
| cases | questions with known answers: the gate that lets it in, and lets a new version in |
| version | the hash of the above |

An answer is always one of three: **answered** (the value, and the meaning said back in words), **unsure** (what was
read, below its bar), **cannot** (no ability means this, or the engine could not prove it). Never a guess.

What exists already has this shape; the difference is how the meaning is produced:

| existing | meaning | engine |
|---|---|---|
| organs | CHOSEN among finite options (`Weigh`), with a bar | Datalog |
| the loop's problem classes | WRITTEN as typed data under a grammar, validated against the prose | the class's solver |
| okay-calc | an expression | exact rationals |
| okay-inlay programs | records | compiled weights, equal to an interpreter by law |

So the loop and the organs are not rivals: they are two ways to read a meaning. Chosen is safer and narrow; written is
wide and must be validated. Weights (inlay, a trained reader) only make an ability cheaper; they never change what it
means, and no user needs to know of them.

Not abilities: lessons and skills (advice, no engine) and the Workshop (changes the model itself; the owner's tool).
They stay where they are and are not offered to the model as abilities.

## 3. The turn

The model has tools of its own beside the client's. When it calls one, the gateway answers and the generation goes on;
the client sees one turn of one model. This is `Abled`, a `Llm.Backend` around a `Llm.Backend`, so it is under both
of the gateway's APIs at once and knows neither. Its laws (`AbledSuite`):

- a client never sees a call of the model's own tools, whole or streamed, on either API;
- the client's tools pass as before; called beside one of ours, ours goes first and the client's is called again;
- a side request (a system message, no tools: a title) and a request with a format are left as they came;
- an engine's failure is told to the model; the rounds of a turn are bounded.

Two ways a call begins:

1. **The model calls**, at any point, also in the middle of an agent's work on files.
2. **The gateway calls for it** at the start of the user's turn, when the router says the message is a task with an
   exact answer (composite.md §3). *Not built here*: composite is that router, today a server of its own in front of
   the gateway. It becomes the policy of this turn, not a second place where turns are decided.

Whether 1 is enough without 2 is a measurement, not an opinion (§7).

## 4. What the model sees

Two tools, however many abilities there are:

- `solve {task, facts?}`: which ability it is, is a reading too (`weft.organs.Route`), with `none` allowed.
- `teach {question, examples}`: after a `cannot`. An author model writes the rules; the examples decide.

*Not built*: today these are `loop_solve`, `loop_status` and five `organ_*`, on two servers.

Rules of the gate, from the measurements of organs.md §15:

- at least four examples, with one whose answer is empty. One example let 8 wrong programs through (of 31), four
  families none (of 23). `organ_grow` accepts one today: to be fixed;
- the examples are written before the rules and kept with their source: a person, a document, or the model. An ability
  whose examples are the model's alone is **provisional** and every answer says so, until a person confirms it: the
  same misunderstanding can be in both the examples and the rules;
- without a calibrated bar an answer is marked so in its first words. `organ_ask` says `answered` and puts
  `calibrated: false` in a field beside it: to be fixed.

One store for every model on the gateway: an ability learned under one model serves the next. What is per model is the
bar alone.

## 5. MCP extends

- **In** (*not built*): the gateway is an MCP client. The tools of the servers its owner lists become the model's own
  tools of §3, in every agent. They have no cases, so they are not abilities: their results are passed on as "from
  <server>", never as proved. Reads only by default; a tool that changes something needs the owner's word, since the
  client's own permission prompt never sees these calls.
- **Out** (exists for organs): `/mcp` offers the same two tools to a client that wants to call them itself, and to a
  person who teaches or inspects.

## 6. Open

- **The next turn's history.** The client sends back a conversation without the hidden calls: the prompt differs from
  the one cached from there on, and the model does not see what it had computed. The gateway must keep the hidden
  steps and put them back.
- **Waiting.** An engine may take minutes; the stream needs a comment every 10 s, as composite has.
- **A solution made an ability.** The loop solves a task and forgets it. Keeping the class with its engine for the
  next task has not been tried, and may not work beyond the classes written by hand.
- **Growth costs coverage**: more words, fewer questions answered under the bars (organs.md §16, §18, §22).

## 7. Done when

One slice first: `Abled` in okay-mlx with `solve` over the loop and `family`, under a model id of its own, so the bare
model stays for comparison. Then, against the bare model and against composite:

1. the 13 L2 tasks in opencode's default agent, okay-agent, Claude Code and codex: 12 or more right in each, with how
   often the model called by itself. If it does not call, the router of §3 calls for it;
2. coding tasks in the same agents: no worse than the bare model, in result and in time to first token;
3. an ability taught in one agent answers in another, under another local model;
4. questions no ability covers: `cannot`, not an answer.
