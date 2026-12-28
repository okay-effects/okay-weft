# Abilities: one way to extend a local model

Status: the owner's direction, 2026-12-23. Built on branches `abilities`: the module `abilities` here (§2, §3, §4), `Abled`
in okay-llm (the turn), `AbilityPort` in okay-mlx (`able/<model>`; in the main gateway since 2026-12-23). What is marked *not built* is not.
It joins [organs.md](organs.md), [loop.md](loop.md), [composite.md](composite.md).

## 1. The concept

**Abilities for local models: the model understands the question, an exact engine computes the answer, and the gateway
joins them so that the model has almost nothing to remember or to write.** MCP gives a model tools; abilities make it use
them rightly.

| who | does |
|---|---|
| the model | recognises what is needed and chooses among what is offered |
| the engine | computes, exactly; knows no model |
| the gateway | asks at the right moment, holds the form, brings the result back into the conversation |
| a person | confirms what was newly taught |

How it goes:

1. **Recognise.** Before the model answers, the gateway asks it: is there something here to compute, and is it all
   that is asked?
2. **Understand.** The model chooses the ability and its arguments among options. It writes only what cannot be chosen,
   and that is checked.
3. **Compute.** The engine does.
4. **Go on.** A whole answer goes to the user. A part goes to the model, which answers the rest and may ask again.
5. **Learn.** A missing ability is added from examples and stays, for every model of the gateway.

Four rules:

- the model does not write what can be chosen;
- the model does not compute what an engine can;
- the proved and the unproved are never mixed;
- an ability does not depend on the model: with a new model only the bar of sureness is set again.

Scope (the owner): local models, through the local gateway. An agent sees an ordinary model, `able/<model>`, and
configures nothing. A tool offered to a client is subject to the client's prompt: opencode's default agent called
`loop_solve` on 0 of 13 tasks, an agent told to on 13 of 13 (okay-orchestra RESULTS, "agent-door2", "agent-solve"). The
gateway sees every turn, writes the prompt the model reads, and controls each token.

Not shown yet: that ordinary coding work does not suffer, that a computed part helps, that this is better than the same
tools over plain MCP (§7).

## 2. An ability

| part | what it is |
|---|---|
| meaning | the typed question it answers; the model only produces this |
| engine | computes the answer from the meaning; exact; knows no model |
| cases | questions with known answers: the gate that lets it in, and lets a new version in |
| version | the hash of the above |

An answer is always one of four: **answered** (the value, and the meaning said back in words), **partly** (not the
answer, but values computed on the way to it: the model goes on from them), **unsure** (what was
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

The idea: make it EASY for the model. It is not asked to remember a tool among thousands of tokens of a client's
prompt and to write a call; it is asked, at the right moment, to recognise what is needed among what is offered.

**Before the model answers** (`Abilities.look`) it is shown the CALCULATORS there are (`Calculator`), a line each: what
comes out, from which data. It names the one that gives what the message asks for or a part of it, or `none`. It is not
asked "is there something to compute here": that question has no measure, this one has the list. In the same reply, two
more choices: does the sender want the RESULT, or only work done about it ("write tests for the hash table"); is the
result all that is asked. One reply of three fields under a grammar, so the message is read once (`Calculator.needs`).
Of a message over 6000 characters only the first and the last 3000 are read for this choice (`Abilities.ends`): what is
asked stands at an end, what is pasted between. A calculator, once chosen, gets the message whole.

| chosen | what happens |
|---|---|
| a calculator, its result is all that is asked | the engine's answer is the turn's answer |
| a calculator, more is asked | the PARTS of the message are listed, each a calculator and a task put for it; what they compute is told to the model, which answers the rest |
| none, or only work is wanted | the model answers as it would |

The calculator also fixes the FORM the task is written in: the model sees the fields of that one class of problem and
the grammar allows no other, instead of all the classes at once. What the message lacks is found there, by the validator.
`run-program` runs the program in the message; `arithmetic`, the last, has no form: a program is written for it. A list
line promises only what its solver answers ("payments of a loan" was promised and only the balance was solved: 240 s and
no answer); a solver that cannot tell what is asked says so ("who lies?" was answered with those who do not). A new
class of the loop must have a calculator (a test says so); a domain that is taught is one.

**Several calculators.** A message may ask a loan's balance, a break-even and an opinion. The model writes the list under
a grammar: at least one part (an empty list was the easy way out), the same calculator as often as needed.
Each task is complete in itself; one with a number the message does not state is dropped. The tasks are told with their
results (`PART: ...`), for that is how the message was understood. The list is asked for under the same words as the first
question, so neither they nor the message are read again. The parts need
nothing of each other and are computed at once, four at a time. An only part is given the message itself, up to 6000 characters: put in the model's words it lost what it was about (the names of
three people, that the boxes are full). Measured on Qwen4-35B: 9 of 9 messages of one to two parts listed with the right
calculators, no number invented (it tells nothing of the names).

**Several values, all computed.** "How many had each at the start: Ann, Ben, Cleo?" asks for three values, so it went to
the model as a part, with the tools; it computed the proved values again, 52 s of 103. Words do not stop that: told
"proved, make no check", it computed as often (12 tasks, 23 s a task before; 25 s and 21 s with two new texts). So it
is decided before the model: when the values of an only part, which had the message itself, are all that is asked, `all`
or `more` (0.9 s), they are the answer, as with a single value.
Of 54 messages, 25 of them written after the question was, none of the 33 that ask more was taken for `all`; 4 of the
21 others were taken for `more`, which costs time alone.

Whole turns of 12 such messages, one run each: 46 s in the mean with the parts told to the model, 31 s with the answer
at once for a part that left out no word, 22.5 s with the plan and the message itself for an only part. All 12 right in
the last two (11 in the first), 7 of 12 answered with no model after the calculator (3 before).

**A plan made step by step.** What needs an earlier result ("and what would the takings be at 15 euros?") is not planned
ahead: a plan written whole solved 20 of 39 tasks in the orchestra, one made step by step 38. When the first parts are
computed, the model is asked what is STILL missing, seeing the values: `{missing, calculator, task}`. Code computes it
and asks again. What formulas give is ONE step, however many values it is: a program prints up to eight, each from the
one before. A step a value took 8 steps for 5 values, 45 s against 36 with no plan at all; so a message of formulas alone
is given to a program without a list, and rounds are left for what needs another calculator. Each value is told with
what it is, its task or its name: told as bare numbers, 1000, 1260 and 210 gave a profit of 26 % for 47, "exact" for a
task that was put wrongly. A task with a number that neither the message nor a value has was half done by the model in
its head: the calculator is given the message, the values and the name of what is missing instead. The plan ends:

| when | the model then |
|---|---|
| `missing` is `nothing` | says the values, and the words that are asked; it has no tools, there is nothing to compute |
| no calculator gives it, or its task was given already | goes on from what was found, with the tools |
| two steps in turn gave no new value; 120 s are over; 16 steps | the same |

The number of steps is no measure of anything, so 16 is only a stop for a plan that goes round. The missing value is
NAMED first: asked to choose among `all`, `compute` and `words`, the model said `words` for 27 of 54 messages; naming
it, of 33 messages that ask more it missed none and named one that was given to compute though one could read it off.

Measured against the version without it, Qwen4-35B, whole turns: 6 questions of five or six values each, 29 s in the mean
of two rounds against 44 s in three; 6 others, written after the plan was, 28 s against 35 s; the 12 above, 22 s against
25 to 42 s. Other work ran beside some rounds, on both sides. Wrong: one question of a room's walls, in both versions (the
model took off windows nobody had stated), so the plan is faster and not more often right.

**By default.** An agent's request, one that brings tools, has the abilities without a prefix (since 2026-12-23);
`able/<model>` asks for them by name, `plain/<model>` is the model as it is, `OKAY_MLX_ABLE=0` leaves only the prefix. A
request with no tools is left alone: a script that measures the model, and the abilities' own questions to it.

**What "exact" means.** The engine is exact for the task AS IT WAS UNDERSTOOD, which is shown. Seen: a memory written as
one more cache gave 4.8 for 3.2 "exact"; a fact the model added to a puzzle with two answers "proved" one of them. So the
first is refused by the validator, a model may not amend a task to get a proof, and the solver's reason for a refusal
("the facts allow nurse, pilot") is told to the model.

An answer no solver proved is not told at all, to the user or to the model: `cannot`. Marked "NOT exact" it was
repeated as a fact (33.44 for 29.65). 

**Programs** (`Programs`, over the exact machine `weft.graph.Prog`) are how a message is computed from:

- a program IN the message is run as it is, no model copying it (a copy lost `n = n + 1`, and 0 was computed, "exact");
  told: what it printed, what every name holds at the end, how often each loop went round. No model is asked, so it
  takes no time;
- else the model WRITES one short program over the message's data. It is told together with what it printed: the program
  is how the message was understood. Numbers in it that the message does not state are named;
- what nobody stated is not assumed: asked for the paint of a room's walls, the program took off `windows = 3.5`, another
  number each time, and half of 14 answers were wrong. The instruction says so (2 programs of 8, before 4 of 4), and
  a name given a number that is neither stated nor known has the program written once more; the second is taken only if
  it runs and assumes less;
- "run exactly" is said only where the machine is Python: `Prog.trace` refuses a program where two names hold one list
  that is changed, or the order of a set shows. Beside CPython on 32 programs: 19 the same, 13 refused, none wrong;
- `datetime` is in the language (`date`, `datetime`, `timedelta`): a model asked for a date writes it whatever it was
  told of imports, and six calls failed in a row. Another language's program is refused as no Python.

**Today.** In a question of dates a day said in a word is written as a date too, "tomorrow (2026-12-24)", and a question
that names no full date is told what day it is, by this machine's clock; the answer says so. A model left to itself took a
day of its training ("today is June 25, 2025"); told only the day, it held "the day after tomorrow" as no days from today,
"exact" and wrong. As a stated date it must be held, or the task is refused. New Year and Christmas are written as dates the same way
(the next one; the last one after "since"), unless the task states a year.

**In the person's language.** A whole answer goes to the person as it is, so its own words, a weekday, yes and no are
said in the language of the message (`Told`: English, Russian, Ukrainian, Polish, told by the letters). What a model reads
stays the English lines of `Reply.text`. How the task was understood and why are the engine's words, not translated.

**A turn's own calls** (okay-llm `Abled`) end when the same call is made again, after six rounds, or after two minutes. A
turn that would then end with nothing said is begun once more without the tools: "write a function that adds 45 days" was
an empty answer after two minutes of trying the function out. `teach` is refused in a turn whose values were computed: a
model that had both of them told went on to have a calculator made, a minute and more. One that could not be
made is tried once a turn: asked again in other words ("a throw on the Moon") it was refused three times, 40 s, and the
answer came from `compute` in the end; the refusal now says to go there. When a program printed all that was asked
(`Seen.Computed`) and it is the first question of a chat without tools of a client, the model is offered no calculators:
told not to compute it again, it still did on 10 questions of 60 (9.1 s a question, 6.5 s without; every answer right both
ways). An agent and a long chat keep them: the tools stand at the head of the prompt, all of it would be read anew.
How each hidden call ended is in the gateway's log.

Measured on Qwen4-35B, the option held by the grammar, on 105 messages (39 generated tasks, 28 written questions, 38
about code or with nothing to compute):

| how it was asked | needed or not | the right calculator |
|---|---|---|
| "does it hold all the data to compute something it asks about?" | 80 of 85 | - |
| which calculator, asked BEFORE the message | 80 of 85 | 27 of 39: the first of the list taken for many |
| which calculator, asked AFTER the message | 81 of 85, none missed | 39 of 39, also with the list reversed |
| the same, then "result or work?" | 103 of 105, none missed | 39 of 39 |

One reply for the three choices, against three questions (2026-12-23, the same model, two at a time):

| | three questions | one reply |
|---|---|---|
| needed or not, 127 messages (most of those above, and 27 as people put them) | 126 | 127 |
| the right calculator | 39 of 39 | 39 of 39 |
| more than one value asked, taken for one (half an answer told as the whole) | 3 of 18 | 0 of 18 |
| one value asked, taken for more | 1 of 28 | 1 of 28 |
| time a message | 1.35 s | 1.01 s |

Asking instead whether the message gives the data the calculator needs lost 11 tasks. The two wrong ones are work taken
for a question; they cost time. The texts were changed on most of these messages: 20 were new to them. Small sets, by
one author.

**While it answers** the model may call `solve` and `teach` itself, again and again, also between the client's tools.

Both are one turn of one model to the client: `Abled`, a `Llm.Backend` around a `Llm.Backend`, under both of the
gateway's APIs. Its laws (`AbledSuite`): a client never sees a call of the model's own tools, whole or streamed; the
client's tools pass as before; a side request (a title) and a request with a format are left as they came; a failure
is told to the model; the rounds of a turn are bounded.

**The whole turn**, on 212 tasks not seen before (okay-orchestra seeds s12-s14, levels 1-3, each task's last run; level 2
whole on the last build, levels 1 and 3 partly on the builds before it), two at a time, Qwen4-35B:

| | tasks |
|---|---|
| exact and right | 196 |
| said to be exact and wrong | 0 |
| told by the model from a program's output, right | 16 (speed and pressure: they have no solver) |
| told by the model, wrong | 0 |

Level 2 at its first run: 46 of 70 exact; now 64, the median 23 s for 28. What the difference was:
- seven formulas behind one name, `business`, were passed over for `arithmetic`: a calculator has the name of what it
  computes ("projectile" lost a ball to "beam", "thrown-ball" does not);
- a task that now reached its solver showed what the solver let through: 9% held as 9 was "exact" (refused now, by the
  percent the words state), an increase told for a yearly percent, a total of all rows for the total of one product;
- two loops started at one instant had one id, and each could be told the other's answer.

Seen (Qwen4-35B, opencode's default agent, a smoke run and no measure): asked by the gateway, 2 of 2 tasks right, in 24
and 17 s; left to call by itself, it called on 0 of 4 and got 2 wrong. So the gateway asks; the model's own call is an
addition.

How deep the choice reaches into the model, the first that works:

1. a grammar: only an option can be written;
2. logits: the options weighed with nothing written, the margin seen (`MlxBackend.score`);
3. a reader on the hidden states of the message being read anyway (organs.md §9; none for Qwen4 yet).

This guarantees the form of a choice, not that it is right: hence the bar and `UNDERSTOOD`. A longer list is a less
sure choice (organs.md §18; 22 calculators were chosen among well), so many tools are chosen in steps: the calculator,
then the relation or the form, then the argument.

## 4. What the model sees

Three tools, however many abilities there are:

- `solve {task, facts?}`: which ability it is, is a reading too (`Abilities.solve`); in words alone, the model writes
  the facts down, a name not in the words is dropped, and the facts are said back.
- `compute {program}`: the model's own short program, run exactly. One it does call by itself: in 3 of 4 answers of the
  first run it was offered in, where `solve` was called in 1 of 4.
- `teach {question, examples}`: after a `cannot`. An author model writes the rules; the examples decide.

On `/mcp` there are two more: `abilities` (what there is, what waits) and `suspend`. To confirm is a person's (§4.1).

Rules of the gate, from the measurements of organs.md §15:

- at least four examples, with one whose answer is empty. One example let 8 wrong programs through (of 31), four
  families none (of 23). `teach` holds to it, `organ_grow` alone does not;
- the examples are written before the rules and kept with their source: a person, a document, or the model. An ability
  whose examples are the model's alone is **provisional** and every answer says so, until a person confirms it: the
  same misunderstanding can be in both the examples and the rules;
- every answer says how sure it is (`Sure`): exact; exact for what was understood; by a rule nobody confirmed.
  The answer is its last line.

One store for every model on the gateway: an ability learned under one model serves the next. What is per model is the
bar alone.

### 4.1 Calculators the model makes, and the catalogue

A program written for one message mixes the reading, the numbers and the formula, and nobody checked it. A calculator is
the formula alone: its inputs typed, with units, filled from the message by the model and compared with the message's
words. So it is checked once and used many times. (`Made`, `Making`, `Taught` in `abilities/`.)

**An entry** is data, a file in the organs' folder under `calculators/`: name, area, one line of what it computes, inputs
(name, meaning, unit), output (the same), the formula (an expression of okay-calc, over SI values), the question it was
made from, what a person confirmed, why it was suspended.

**Made** by `teach` with the question alone. The model writes the entry, told why when code refuses it, three times at most.

**States.** *provisional* (used, said so in every answer) -> *confirmed* (as a built-in one) -> *suspended* (not offered).
The confirmation is a copy of the definition: a changed formula, input or unit is provisional again.

**To provisional: by code, no model asked.** The formula has exactly the inputs, none of the question's values and no factor
that converts units (1000, 3600: the values are converted before it); its units give the output's unit; a formula written
apart, by a model that has not seen the first, gives the same on 12 sets of values; the answer, when one was given, is
right; it is not one already there under other names. Units miss a lost factor (1/2 in m v^2 / 2), and one model may be
wrong twice in the same way: so what passes is provisional and never more.

**Used** only when it takes the whole message: every number of the message must be an input. "60 km/h for 30 min, then
stands for 10 min" is refused by distance = speed * time and goes to a program.

**To confirmed: a person**, in the panel of okay-mlx (its Abilities tab, after Touch ID or the password) or in a
terminal: `okay-mlx taught` lists what waits, `okay-mlx confirm <name>` shows the formula,
the inputs and a worked example and asks for the name typed again. Uses without a complaint prove nothing and confirm
nothing. No model has a tool for it, and words in a message do not count, for a message may hold somebody else's text.
The name is read from the terminal itself, so a command piped by an agent's shell is refused.
A result said to be wrong suspends the calculator at once (`suspend`, a tool too): that only takes away.

**Measured** (2026-12-23): of six questions three were made, right all three, and three refused (a value misread each time;
fixed after, not yet measured); four natural questions over them in two languages right in 12-14 s (30-70 s by a program before); the six
speed and pressure tasks of the measure in §3 became exact.

**Choosing.** One list while it is short: 28 are chosen among well (§3). Longer: two questions, the area, then the
calculator within it, whose list ends in "another area" (back to the first question, once). Two steps multiply their
errors, so the second list also has calculators whose input units are all in the message, whatever their area. The switch
is made when the measure of §3, in both languages, says that the one list is worse, not at a number fixed ahead.
What is provisional and long unused leaves the offered list and stays in the catalogue. (*Two steps, and leaving when
unused: not built.*)

### 4.2 All the calculators in a person's hands, and how they are used

**Counted.** Each use is a line of `usage.jsonl` in the organs' folder: which calculator, how it was asked (for a whole
message, for a part of it, by the model itself), how it ended (answered, refused, a program computed instead), the
milliseconds, the client. A message as a whole is a line too: it needed nothing, was answered, or had something
computed.
Never a word of the message: a count needs none, and the file outlives the conversation. (`Use`, `Usage`.)

**Seen.** `Abilities.overview`: every calculator, made or built in, with its state and its counts; the gateway gives it
at `GET /admin/calculators` to the panel and to okay-remote. A use says nothing of right or wrong: *refused* and
*program* tell that a calculator is chosen for what it does not take, which is a reason to look at it, not a verdict.

**Managed.** What changes a calculator is a change of a file in the organs' folder:

| | the file |
|---|---|
| confirm | `confirmed` = the definition the person was shown, in `calculators/<name>.json`; `suspended` gone |
| take out of use, put back | `suspended` = why; gone, and it waits for a person again |
| remove | the file goes to `calculators/removed/` |
| a relation confirmed | its line leaves `unconfirmed.txt` |
| a solver or a domain switched off, on | its name in `off.txt` |

The gateway has no request that does these: any program on the machine can send it one, an agent's shell too, and what
gives a calculator its word must be a person's. So they are done where a person is known to be: the panel (Touch ID for a
confirmation), a terminal, the phone through okay-remote, whose every act waits for "Approve". The gateway only
tries one on values (`try`, no model) and has the model make one (`make`, what `teach` does for anybody).

`arithmetic` cannot be switched off: it is what takes the rest.

## 5. MCP, both ways

An ability has what an MCP tool has (a name, what it is for, typed arguments) and three things it has not: **cases**
that let it in, **how far to trust** each answer, and a way to be **chosen** by a model that would not have called it.
So each side can be made of the other, and what is lost or missing is known:

| | what it is for | what happens to the three |
|---|---|---|
| **out**: abilities as MCP tools | a strong model elsewhere, which our gateway cannot reach into | trust becomes a line of the text (`SURE`); choosing is that model's; the cases stay here |
| **in**: MCP tools as abilities (*not built*) | a local model, which then uses any MCP server by choosing, not by writing calls | no cases, so its answers are marked as from that server, never proved; choosing is ours |

Rules:

- **Out**, a strong model does not need our reader: it may give the meaning itself (the relation and of whom) and get the
  engine's answer. *Not built*: `solve` always has the words read by a local model.
- **In**, a tool's schema is the space of its meaning: an enum, a boolean and a name from the text are chosen; a free
  string is written, held to the schema by a grammar.
- **In**, only tools that say they are read-only. One that changes something waits for a person's word: the client's own
  permission prompt never sees these calls.
- A tool brought in and given out again is the same tool (a law to test). It gets cases, and with them a place among the
  proved, only when somebody writes them.

MCP stays the wire between programs; abilities are what a model does with what is on it. Nothing asks a server's author
to know of us.

## 6. Open

- **The next turn's history.** The client sends back a conversation without the hidden calls: the prompt differs from
  the one cached from there on, and the model does not see what it had computed. The gateway must keep the hidden
  steps and put them back.
- **Time.** The loop took up to a minute and a half on a task; a `part` of a coding question needs a limit, and a run
  that is given up must stop using the model.
- **Who asks the next question.** After a `part` the model may call `solve` again, or not. If it does not, the gateway
  can ask what is left to compute, as it asked first.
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
5. the same questions with symdex over plain MCP and with symdex brought in as an ability (§5): right answers, time,
   tokens. This one decides whether the idea holds.
