# The loop: a model of the task, hypotheses, checks, analysis

Status: design (owner, 2026-12-16). Not built. Extends SPEC §17 (the inference graph); §17.12 is the short form of this.
Vocabulary of §17 is kept: nodes, results, `Exact`, `Write`, the plan grammar, `Disk`.

## 1. The rule

A model that solves a task does not read the prose and write a formula. It works in a CYCLE:

1. **Model.** Build a MODEL OF THE TASK as data: algebraic data types and graphs of them.
2. **Validate the model** (before anything else). A model that fails is not used: the error is reported, a small analysis of
   the error follows it, both go back to the writer of the model.
3. **Hypotheses.** From the valid model, form hypotheses (candidate answers, candidate readings, candidate causes).
4. **Check.** Each hypothesis goes to a SUBAGENT that gets only the slice of the model it needs. A check is exact where a
   tool can (a program generated from the model, a rule set, `calc`), by a model otherwise.
5. **Analyse.** A separate step reads the model and ALL the verdicts together. Its output is one of:
   an answer; a diagnosis (the model is wrong in a named place) with new hypotheses; nothing (exit).
6. Repeat from 1 (with the amendment) until an answer is found, or the loop exits.

Every step saves its context to disk; the next step reads only the contexts it needs (section 8).

## 2. Why (the evidence behind it)

2026-12-15, tasks1 (39 tasks, Qwen4-35B everywhere): the controller (`agentic`) went from 36 to 38 right after fixing the
writers of programs. Every failure on the way was a MISSING MODEL: the writer saw prose and wrote
`answer = "7"` (a guess), `9 / 2.016 * 18.015` (one reagent's moles, no limiting reagent), or `import itertools` (no
value). A typed model makes the missing piece a field that must be filled (the extent of the reaction is a `min` over reagents
of moles / coefficient, it is not a formula the writer may skip). tasks1 is nearly saturated (38/39), so the gain can only
be shown on a harder set (section 10).

## 3. The model of a task

A model is a VALUE of a sealed type, written by the model under a grammar (the same device as `PlanGrammar` and
`ProgGrammar`: a token that cannot continue a well-typed value is not allowed). One sealed type per PROBLEM CLASS; the
class is chosen first (a `Choice`, finite options, never free text):

```scala
sealed trait Problem
final case class Reaction(equation: Equation, reagents: List[Reagent], ask: Ask, yieldFraction: Option[Q], purity: Map[Species, Q]) extends Problem
final case class Circuit(nodes: Set[Node], parts: List[Part], source: Source, ask: Ask)   // a graph: parts are edges
final case class Scheduling(tasks: List[Task], precedes: Set[(Id, Id)], workers: Int, ask: Ask)
final case class GridPaths(rows: Int, cols: Int, blocked: Set[Cell], rule: PathRule, ask: Ask)
final case class Statements(people: List[Id], roles: Set[Role], says: List[(Id, Stmt)], ask: Ask)
final case class Loan(principal: Q, schedule: List[RateSpan], payments: List[Payment], ask: Ask)
final case class Table(rows: List[Row], ask: Ask)               // data analysis
final case class Hashing(size: Int, keys: List[Int], rule: ProbeRule, ask: Ask)
final case class Counting(length: Int, alphabet: Range, constraints: List[Constraint], ask: Ask)
final case class Program(python: List[String], ask: Ask)    // a program the task states, one line an item, in Prog
final case class Other(facts: List[Fact], relations: Graph[Fact], ask: Ask)   // the escape: a typed graph of stated facts
```

- `Q` is a quantity with a unit (`okay-calc`'s `Quantity`): a number without its unit is not a `Q`.
- `Ask` is what the problem asks for: a quantity, a count, a choice, with its unit and tolerance.
- A model is also a GRAPH: its parts are nodes or edges with named ends (a circuit's parts connect nodes; a schedule's
  tasks are ordered by `precedes`). A validator walks the graph.
- `Program` is a task that STATES a program (a trace: what it prints; a loop count: how often a statement runs): the
  model is the program, written in `Prog` one line an item (a single string came on one line, the loop inside a
  comment), setting `answer`; its numbers are read from the code, comments left out; running it is the
  exact solver. Its numbers are the prose's (a program holding the answer itself, `answer = 45`, is refuted); a program
  that does not parse or never sets `answer` is inconsistent.
- `Other` exists so no task is refused for want of a class; a task that needs it is a signal for a new class.
- New classes are added by data and a grammar, not by code in the loop (the loop knows `Problem`, not its cases; section 9).

### 3.1 Data types, atomic and composite

The model, the solvers and the answers share one set of types (`loop/Data.scala`), as in a programming language:

- **atomic**: `Bool`, `Int`, `Frac` (a/b or a decimal, exact), `Pct` (stored as the fraction: 2% = 1/50), `Dec`, `Text`, `Ip` (IPv4,
  a 32-bit number), `Cidr`, `Date`, `Qty` (a number with a unit and a dimension, okay-calc);
- **composite**: `Many` (list), `Optional`, `Record`, `Variant`; the problem classes are composites of atomic types.

A type has a PHYSICAL form (the text a writer puts in the JSON: `"9/16"`, `"2%"`, `"10.253.49.106"`, `"2026-12-18"`, `"12 V"`) and a
LOGICAL value (`Val`). `Ty.read` turns the first into the second or says why it cannot; `Val.show` goes back. A solver computes
with logical values only and never parses text; its answer is a `Val`, in the type the question asks for (`AskKind.Typed`,
`Solve.coerce`). The writer's grammar is made per type (an address cannot contain a letter: `Sch.Atom(ty)`); a fact names its
type (a union keyed by `type`), so its value is read by that type. The validator reads the prose by type too (`Validate.scan`):
an address or a date is one value, not four numbers, and `9/16` is one number.

### 3.2 One tree, many interpretations (the owner's direction, 2026-12-18)

The data model is ONE abstract syntax tree: the type (`Ty`) is the tree of what a model may say, the value (`Val`) is the tree of
what it said. Everything else is an INTERPRETATION of the type tree, a fold over it — the same rule as for effects (data model =
effects, implementations = handlers; the tree can be a free monad, which is an implementation detail):

| interpretation of `Ty` | today |
|---|---|
| the grammar a writer decodes under | `G.of(Sch)` |
| the template shown to a writer | `SchDoc.describe` |
| value to JSON text, JSON text to value | `ModelJson.encode/decode` (by hand, per class) |
| the check of a value against its type | `Ty.read` (atomic) |
| the mentions of a model (what the prose must say) | `Problem.mentions` (by hand, per class) |

Today `Sch` and `Ty` are two trees for one thing, and every class has its encode, decode and mentions written by hand. The target:
`Sch` is dropped (a union is `Ty.Variant`, an object `Ty.Record`, an enum a variant of unit cases), the problem classes are
defined by their `Ty`, and grammar, template, codec and mentions are each ONE generic fold over `Ty`/`Val`; a new class is a type
plus a solver. Solvers read `Val`. Order: after the loop's benchmark numbers are in, so that a refactor does not move them.

### 3.3 Editing and transforming the tree

The tree is edited and transformed by one set of tools, written once for every class (`loop/Tree.scala`):

- **a path** names a place, in the text the validator already writes for a mention: `parts[2].value` (`Path`, `Step.Field`,
  `Step.Index`; `Path.parse` reads the text back). An optional and what it holds are ONE place: a path goes through an
  optional, and putting a plain value at an optional's place puts it inside.
- **the normal form**: an optional of an optional is JOINED into one, in the type and in the value (`Typing.normal`,
  `Tree.normal`: the monad's join, `Option.flatten`); the nesting carries nothing a model can say (one place, one JSON
  `null`), so every check and edit works on the normal form. A list of lists is not joined: `[[1,2],[3]]` is not
  `[1,2,3]` (rows of a grid), and a path tells the two apart. `Typing.wellFormed` refuses a field or a case named twice.
- **reading and editing** by path: `Tree.get`, `content` (through an optional), `put`, `insert` (a list item at an index,
  the size included; a new field), `delete`, `modify`.
- **an edit is data**: `Edit.Put | Insert | Delete`, a patch is a list of edits applied in order (`Patch`).
  `Patch.diff(a, b)` is the patch from `a` to `b`: nodes of one shape are compared inside, so one value changed deep in a
  model is one `Put` of that value; lists keep their common head and tail.
- **walking and rewriting**: `nodes` (every place with its path), `leaves`, `fold`, `find`, `bottomUp`, `topDown`,
  `bottomUpAt` (the rule sees the path), `rewrite` (rules to a fixed point, with a bound on the rounds).
- **typed**: `Typing.check(ty, v)` gives every place where a value is not of its type, with its path; `Typing.at` the type
  of a place (the value picks a variant's case); `Typing.edit/patch` refuse an edit that leaves its place not of the
  type, and a delete of an optional field empties it (of a required field, it is refused). The edits of a patch are made
  in order, then the WHOLE result is checked once against the type: a type can be dependent (§3.5: a table's cells are
  typed by its columns), so changing a column's type refutes the cells that no longer fit, and changing it together
  with the cells, in one patch, is accepted. `Typing.putText` reads a physical form by the
  type of its place (`parts[1].value` = `"250 ohm"`). `Typing.patchOf/putTextOf/rewriteOf/diffOf` do the same to a
  Scala value through its `Typed` (a model is edited, then read back as its class, then solved).

The laws, tested on random values of random types (`TreeSuite`): a generated value is of its type; every place is found
again by its path, and its path text reads back to it; putting what is there changes nothing, and getting what was put
gives it back; `Patch(a, diff(a, b)) == b`, typed as well; rewriting by the identity is the identity and visits every
node once.

What it is for: an amendment as a patch (the refutation names a place, the amender changes that place, not the whole
model); a validator's finding as the path of what to fix; a normalisation (units, names) as a typed rewrite; the change
between two models of one task as a diff.

### 3.4 The edits a model writes

A model edits a model of a task through the same tools, in a small language (`loop/PatchLang.scala`):

```json
{"put":[{"at":"parts[1].value","value":"250 ohm"}],"append":[{"to":"parts","value":{...}}],"remove":["parts[3]"]}
```

- `put`: a place takes a new value of the place's own type (`null` empties an optional); `append`: a list takes a new
  item at its end; `remove`: list items go. The edits are made in that order: puts and removes by the paths of the model
  as it is (removes from the last item, so the paths of the others hold), appends after.
- A patch is ITSELF A VALUE OF A TYPE, made from the model's type and the model as it is (`PatchLang.ty`): a put's case
  is named by its path, so the value after it is of that place's type; a remove is one of the items there are,
  each at most once (`Ty.Several`: a model wrote one place ~200 times, until its 1800 tokens were spent). So the
  interpretations of the one tree serve it unchanged: its grammar is `G.of(PatchLang.ty(..))` (a path that is not a
  place of this model, or a value not of its place's type, cannot be written), its template `Doc.describe`, its wire
  `Wire`. A refusal names the model's place (`parts[1].value: 'two' is not a number with a unit`), not the patch's.
- `PatchLang.write(ty, a, b)` is the patch from `a` to `b` in the language: records and cases of one shape compared
  inside, a list's common items one by one, the rest removed from its end or appended. The law (`PatchLangSuite`, on
  random values): the grammar of `a` admits it, and it makes `b`.
- `Patch.diff` and `PatchLang.write` are one algorithm: the diff's list edits are removes from the end and appends,
  which the language can say, and `write` renders it.
- Where the loop uses it:
  - the WRITER'S RETRIES (`Modeller.build`): a model the validator refutes is told back as it is now (its canonical
    JSON, not the writer's text), with the errors at its places and the places a patch may name; the next try is a
    patch to it, or a whole model when the class is wrong. A patch that does not fit is an error in words, and the
    model it was for is kept for the next try. Only the last state is told, not every try;
  - the AMENDMENT (`ChatHost.amend`): the model is shown its places with their values and types (`PatchLang.shown`)
    and changes only what the cause names; the rest is kept as it was, not written again. A whole model in reply is
    still read;
  - the CHECK of a hypothesis sees a slice of the model by PATHS (`Loop.slice`): a hypothesis names the places its
    answer uses (`uses`), its check sees those and the ask (a place that is not one of the model is left out); a
    hypothesis that names none is checked against the whole model.
- A grammar reaches a decoder in the process (`SchemaMode`), and a gateway's as a type sent in the request (§3.6): a
  model behind it can write only a patch of this model; the strict reading stays the check where there is no grammar.

### 3.5 Dependent types (a type computed from a value)

Some types are known only from a value: a table's cells are typed by its columns (`"ty": "Qty"` makes that column's cells
quantities). A dependent type is ONE NEW CASE of the tree, self-contained, that the rest of the type system does not
see until it is resolved (`loop/Dependent.scala`):

- `Ty.Dep(family)` is the type of a FIELD, computed from the fields BEFORE it in its record (a Σ record: a dependent
  pair, fields in order). `Family` is data, not a function, so it can be checked, shown and sent: `Fixed(ty)`,
  `Named(at)` (the type whose name is the value at `at`: an enum or a text, `Ty.named`), `Each(over, item)` (a tuple,
  one item per element of the list at `over`, each typed by `item` relative to that element), `ManyOf(item)`,
  `OptionalOf(item)`. A table's rows: `Dep(ManyOf(Each(columns, Named(ty))))`.
- `Ty.Tuple(items)` is a list of a fixed size with a type per item (the resolved row).
- `Dep.resolve(fields, value)` turns a record's fields into plain ones against the value, and EVERY interpretation
  resolves first, then does what it does to plain types: `Typing.check`, `Typing.at`, `Wire.toJson/fromJson` (a record
  is read field by field, so a later field is read by the earlier ones), `Doc.describe` (the family in words).
  Nothing else knows `Dep`: a type without it works as before, and `Typed` derivations do not change.
- `Dep.wellFormed` refuses a family that reads a field that does not come before it.
- The GRAMMAR binds (`G.Bind`, the monad's bind on grammars): the text of the fields before a dependent one is read as
  their values, the family resolved on them, and the grammar goes on with the resolved type. So a cell of a `Qty`
  column can only be written as a quantity, and a patch's `put` of a cell has the cell's own type.
- `Table.fromVal` reads a cell written as text by its column's type; a typed cell is kept.

The tests (`DependentSuite`): cells read by their column's type; the grammar binds rows to columns; `Typing.at`,
`putText`, a column changed with its cells in one patch, a patch's grammar and its shown places (`rows[0][0] = 1 (Int)`);
`wellFormed` and `resolve`.

### 3.6 Grammars through a gateway

A type is data, so it is SENT where its grammar is wanted (`loop/TyJson.scala`): an atom is its name, a composite an
object of one key naming its kind (`{"many":"Int"}`, `{"record":[["k","Text"]]}`, `{"dep":{"manyOf":..}}`);
`read(write(t)) == t` on random types (`TyJsonSuite`). A request asks for a type's grammar by the name `schema`, the type
as its kind: `response_format: {"type":"weft_grammar","name":"schema","kind":"<the type as JSON>"}`, or a LIST of types
the reply may be any one of. The gateway (okay-mlx `PlanPort`, weft's own `WeftBackend`) builds `G.of` there and decodes
under it (`SchemaMode`, `ModeConstraint`), so no grammar is coded at the gateway per class: a new class, a patch to this
model, a dependent table are each one more type.

Every ask of the loop (`ChatHost`) says the types its reply may be of:

- the WRITER: a model (`Problem`); after a refuted model, a patch to it or a model (`Modeller.shapes`);
- the AMENDMENT: a patch to the model, or `{"fault":false}`;
- the HYPOTHESES: `{"answers":[{"value","reason","uses"}]}`, `uses` one of the model's places (an enum of its paths);
- the CHECK: `{"holds","because","witness"}`; the ANALYSIS: `{"summary","causes"}`.

A grammar fixes the order of the fields, so the WORKING comes first (`reason` before `value`, `because` before
`holds`): with the answer first, the model had to answer before it reasoned, and it wrote junk into the answer and the
working after it (loop39g: trace-L2 answered ":reason"). A text may carry escapes (`\"`), so the working can quote.

AN EXAMPLE OF THE FORM IN A PROMPT IS WRITTEN AS THE GRAMMAR WRITES IT: compact, no space after `:` or `,`. A model
follows the example; shown `"unknowns": [{"name": ...` and held to a grammar with no spaces, it gave an empty list in 15
of 18 readings, and in none with the same example written compact (2026-12-28). White space allowed after `[` was tried
and was no cure (17 of 36).

A gateway that knows no `schema` ignores it and the strict reading stays the check (`LOOP_GRAMMAR=0`: asked with none).

### 3.7 Onto okay-simple's shapes (the plan; step 1 done)

The one tree is not ours alone: okay-simple's `shape` module (`okay.effects.shape`) already is a typed schema of a value as
data — `Shape[P]` (decoder, encoder, form, JSON Schema, `fold` by a `ShapeAlgebra`), erased to `Schema`, derived from case
classes (`Shape.derived`, `derivedBy(key)`, `enumeration`). It lacked what the loop needs; those were added THERE (the right
level), not here:

| the loop's | okay-simple's | state |
|---|---|---|
| `Ty.Bool/Int/Dec/Text/Enum/Many/Optional/Record/Variant` | `Shape`/`Schema` Bool, Integer, Number, Text, Choice, Many, Optional, Record, OneOf(key) | OneOf key added (a98bbd1+) |
| atomic types with a physical form and a logical value (`Frac`, `Pct`, `Ip`, `Cidr`, `Date`, `Qty`) | `Shape.Scalar(kind, Form, parse, show)`, `Form` = the text's shape as data | added; `Ty.form` is the loop's one definition, the grammar a fold of it (dfce42c) |
| `Typed[A]` by `Mirror` | `Shape.derived`, `derivedBy("class")`, `enumeration` | added; swap pending |
| `Wire`, `Doc`, JSON Schema of a type | `Shape.decode/encode`, `JsonSchema` | swap pending (needs the two rows below) |
| `Ty.Tuple` | a fixed-length list of different shapes | NOT in okay-simple yet |
| `Ty.Dep(family)`, `Family` (3.5) | a record field whose shape is computed from the fields before it, the family as data | NOT in okay-simple yet |
| `Path`, `Tree`, `Patch` (3.3, 3.4) | paths, get/put/insert/delete, diff, patch over `Json` + `Schema` | NOT in okay-simple yet; belongs there (any shape-described value is editable) |

What stays in weft: the grammar fold (`G`, a derivative walk, over `Schema`/`Form`), the mentions fold (what the prose must
have said), the solvers and the validator. Order: (1) Tuple and the dependent field in okay-simple, with the families as data;
(2) a bridge `Ty -> Schema` so `Wire`/`Doc` are dropped; (3) `Typed` -> `Shape.derived`; (4) paths/edits/patch over `Json`+`Schema`
in okay-simple, `Tree.scala` thin. Each step lands with the tests green; whoever edits `Ty`/`Tree` meanwhile: say so in the
room first, the bridge is the place to keep both in step.

## 4. Validating the model (the first step, always)

A validated model is the only input of the hypotheses. Three checks, each exact (no model in them):

1. **Typed** — the text parses as a `Problem` under the grammar (a value of the sealed type, well-typed).
2. **Complete against the prose** — every number and every name in the problem text is a field of the model or is listed in
   `unused` (with the words that say why); nothing in the model is absent from the text (no invented value); the `ask` is
   present. (The numbers of the prose are found by a lexer, not a model.) A NAME the writer gives (a fact's or an
   item's `name`, a link's ends, a part's nodes) is a label, not a fact of the prose, so it is not asked of it; its
   value is. A name that IS the prose's (a species' formula, a parent's genotype) is asked.
   A count (`Counting`) may leave no stated figure in `unused`, and is refused where the task asks for a largest or
   smallest: it once answered "the largest number who speak exactly two" by 595 sequences, four figures put aside. For
   every class the figures left unused are told beside the answer ("stated, not used: ...").
3. **Consistent** — units and dimensions agree (`okay-calc`); a quantity has one place; the graph has no loose end, no
   unreachable node; ranges are non-empty; counts are integers.

On a failure the step does NOT go on. Output, in this order:

```
model error: <what failed, where (field or edge), against which words of the problem>
analysis: <the cause named (a number not found in the model: "19" in "19 g of O2"; unit clash: g vs mol at Reagent.amount),
           what a repair would change>
```

The analysis is small (one short pass; an exact explanation where the check can give it, a model otherwise), printed AFTER
the error message, and both are given to the writer of the model for the next try. A few tries (default 3); then the task is
declared UNREADABLE with the last error and analysis as the result: loud, never a guess.

## 5. Hypotheses

A hypothesis is a node of kind `Assume` (§17.1) over the model: a claim with an id, the part of the model it is about, and
what its check must produce.

- Candidate ANSWERS ("the limiting reagent is O2", "the last key lands at index 8") — the hypothesis the loop wants proved.
- Candidate READINGS where the prose allows more than one valid model (the loop keeps the readings the model allows; a
  consistent misreading is the case the analysis catches).
- How many: a few (default up to 4). For a task whose class has an EXACT SOLVER the hypothesis is the solver's one result
  (the checked answer); the model then only chooses the class and fills the fields (the cheap path: no cycle).

### 5.2 A table is answered by a query

A table has no solver of its own: what to compute is the question's. Its hypotheses are QUERIES — programs in Weft's
`Prog` over the rows (`columns`, `rows` as tuples, `records` as dicts by column name), each setting `answer`, one per
reading of the question (at most 3), the reading said in words first (`TableQuery`). Running a query is exact; a query
that fails or never sets `answer` is no hypothesis. The check is told the number is the machine's and judges the
READING only: does the query compute exactly what `ask` asks, every condition and grouping. So a misreading is code a
check can see (s12b groupby-L3: a free answer summed C by region and took the largest, the question asked for C in the
region with the largest total, and a model check agreed with the arithmetic). The answer is still a model check of the
reading (weaker than a solver), stated so in its evidence.

Readings are written in TWOS: the most literal first, then the closest other. Readings whose queries agree are one
answer. Readings that DIFFER are a choice, made by a separate ask that compares them against the question's words
(which reading the words state, each phrase as written, no word added) — a comparison, not a yes/no on one reading,
because a check asked about one reading agreed with the misreading every time (tq4: all three L3 misread, all three
"proved"). The comparison is asked twice, the readings reversed the second time; a choice that follows the order and
not the words is none (tq9 s12-L3: the misreading listed first was chosen, where tq8 chose the other). When the words
do not decide there is no hypothesis: a refusal, not a guess. The reading chosen carries the
others and their answers in its claim, so the check sees what was not taken.

Exactly two readings (the grammar's tuple: asked for two, a model wrote one), and each its query TWICE, the second written
another way: a reading counts when its two versions agree, and when any reading's versions disagree no answer is taken
(two versions of one program catch a bug in one: tq6 s22 took `max` over a dict's keys, a name, and a check that sees
the code passed it). The check sees the question and the columns, not the rows: the number is the machine's, and a check
given the rows recounted them and refuted a right 0 (tq5 s21).

## 6. Checks by subagents

A check is a node that sees a SLICE: the model fields the hypothesis names (§17.1: an executor sees its goal, its
dependencies' results, its schema; nothing else, never another executor's trace). Subagents run at once (a level).

- `Tool` check where a tool can: a program GENERATED FROM the model (the generator of programs is code, not a model, for the
  classes that have one), a `Rules`/Datalog run, `calc`. Result: `Proved` / `Refuted(with the witness)` / `Failed`.
- `Model` check otherwise: a subagent asked to verify the claim against the slice, answering by a schema
  (`holds: Bool`, `because: Text`, `witness: Option[Value]`). Weaker, labelled as such in the result.
- Every verdict carries its evidence (the witness, the value the program printed) so the analysis reads facts.

## 7. Analyse, diagnose, exit

Before it, once a cycle: when EVERY hypothesis is refuted, the host is asked for new ones told why (`Host.again`, each
refuted hypothesis with its witness), because the fault may be the hypotheses' and not the model's. A table offers first
the readings it computed and did not take, then queries written again with the refutations; a new hypothesis of a value
already refuted is dropped. Only when these are refuted too is the model doubted (tq8 groupby-L3-s21: the wrong
reading's query was refuted, the right one was already computed, and the cycle amended the table instead).

One step, a node of its own: input the model and ALL verdicts. Output (a sealed `Verdict`):

```scala
sealed trait Analysis
final case class Answer(value: Value, because: List[Id]) extends Analysis        // proved by a check, not by agreement
final case class Diagnose(causes: List[Cause]) extends Analysis                  // valid model, every hypothesis refuted
final case class Exit(reason: String, refutations: List[Id]) extends Analysis    // nothing to try
```

- `Answer` only from a `Proved` hypothesis whose check was exact, or from the agreement rule of today's `compute` (several
  programs written independently agree) when no exact checker exists — recorded which.
- **All refuted, model valid:** a small analysis of the model and of the likely causes is PRINTED (which assumption the
  refutations share, which reading of the prose could differ). Each named cause is CHECKED AT ONCE as a hypothesis about the model
  (to a subagent). A confirmed cause amends the model (the amendment and its evidence recorded) and a NEW CYCLE starts
  from step 2. If no cause is named, or none is confirmed: EXIT. The result is the analysis and the refutations; never a guess.
- Budgets: rounds (default 3), tokens, seconds. When one is spent the loop exits with what it has, said so.

## 8. Context on disk

Every step writes its context as files and the next step is given a slice built from named files, not the conversation.

```
runs/<run-id>/
  problem.txt                      the task as given
  cycle-1/
    model.json                     the model (typed value), + validate.json (the checks, the error and analysis if any)
    hypotheses/h1.json ...         id, about (model path), claim, expects
    checks/h1.json ...             verdict, evidence, tokens, the slice it was given (a list of paths)
    analysis.json                  Analysis (section 7) + the ids it read
  cycle-2/ ...                     (after an amendment: model.json carries `amends: cycle-1/analysis.json#cause2`)
  result.json                      the final: answer or exit, the ids it rests on, tokens, seconds
```

- Each file names the files it was built from (`reads: [...]`); a step's input is exactly those files.
- A run can stop and continue from the files; a failed step re-runs alone (its inputs are on disk); the explanation of an
  answer is the chain of `reads`.
- Built on `Disk` (§17.5) and the trace references already in `Result.trace`.

## 9. Effects and handlers (the architecture rule)

The data model is the effects, the implementations are the handlers; a run is one line (see the rule: data model = effects):

```scala
trait Loop[R]:   // the operations a step asks for
  Write[Model]      : Problem text -> Problem        (the model's writer, under the grammar)
  Validate          : Problem -> Either[ModelError, Valid]   (exact; with Analyse-the-error on failure)
  Hypothesise       : Valid -> List[Hypothesis]
  Check             : (Hypothesis, Slice) -> Verdict         (Tool or Model; subagents at once)
  Analyse           : (Valid, List[Verdict]) -> Analysis
  Save / Load       : step contexts on disk
```

Handlers: the real ones (Qwen4-35B through the gateway, `Exact`, `Disk`), a REPLAY (a recorded run's files give the replies,
no model), and a TEST handler (scripted replies) so each rule above is a test without a model.

## 10. Measures

tasks1 is the REGRESSION BAR (must stay at 37+/39; tokens a right task not above 1704). It cannot show a gain (38/39).

The harder set `tasks-hard.jsonl` (okay-orchestra `Hard.scala`, 36 tasks, exact keys): bridge circuits (not series-parallel),
two-worker schedules with precedence, grid paths with blocked cells and turn limits, knights and knaves with counting
statements, a loan with a changing rate and an extra payment, a reaction with excess, purity and yield. Baseline: today's
`agentic` (run `hard36`). Also tracked per run: model errors caught at validation (and repaired in how many tries), cycles
per task, tasks exited, accuracy of exact versus model checks, tokens, seconds, and the share of tasks that took the cheap
path (no cycle).

## 11. Build order (SPRINT L1–L6)

1. L1 the harder set + the baseline (done: set built; baseline measured).
2. L2 the model as data for the classes of the failures (reaction, hashing, counting), a grammar, round trip.
3. L2b validation (typed, complete against the prose, consistent) with the error + analysis, tested without a model.
4. L3 hypotheses and subagent checks (slice only; generators of programs from models for the first classes).
5. L4 / L4b the Analyse step, diagnosis, checking the named causes, new cycle or exit.
6. L6 context on disk per step; resume.
7. L5 compare against `agentic` on both sets; keep the loop where it pays; the cheap path for single-step tasks.

## 12. Open questions

- How far a class-per-problem scales: how a task of no known class is modelled (`Other`) and how its validation stays exact.
- Whether the model's writer and the analyst are the same model (memory: one resident model) or the analysis uses a second
  pass with a different prompt (cheap; planned: same model, different role).
- A consistent misreading that passes validation and produces a wrong answer every hypothesis agrees on: the agreement of
  hypotheses is not a proof; only an exact check or a refutation by the prose is.
- Where tasks have no exact checker at all (open questions): what `Proved` means (a vote of independent subagents, recorded as such).
