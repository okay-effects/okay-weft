# One logical machine

Status: PROPOSAL, 2026-12-26. Built of it: improvements 1 and 2 of §7, and the one search of step 1 of §8. The owner's
request: the neuro-symbolic solvers unified and simplified into one consistent logical machine, not a set of separate
abilities. It would join [steps.md](steps.md), [loop.md](loop.md), [organs.md](organs.md) and
[abilities.md](abilities.md).

## 1. What is separate today

| | `steps` | `loop` | `organs` | `abilities` |
|---|---|---|---|---|
| a task is written as | conditions, `Statement` over okay-proof's `Formula` | one of 27 classes of `Problem` | a point of a `Space` | text and rows |
| what is asked | `steps.Ask` | `loop.Ask`, `AskKind`, a phrase searched for words | a part of the point | the calculator chosen |
| the engine | search and the kernel | a function of `Solve.scala` per class | Datalog | any of the others |
| why the answer holds | a theorem | a line of text (`Solution.facts`) | a derivation | `Sure` |
| how it may end | `Outcome` | `Right`, `Left(text)` | `Reply`, a bar | `Reply` |
| a doubt of the reading | two readings compared by the kernel | numbers and roles against the prose | a calibrated bar | shown to the user |

Seen in the code:

- Liars and truth-tellers are solved twice: `Solve.statements` goes through 2^n masks, `steps` proves it from
  conditions. `Solve.assignment` goes through permutations of the same kind of facts.
- Both of those, and `steps`, ask one question (does every way that fits give one answer?) and each has its own code,
  and its own words, for "none fits" and "several fit".
- "Proved" means different things. In `steps` a kernel checked a theorem. In `loop` a function returned `Right`, and
  `Verdict.Proved` is written with no check of it.
- A lesson stays where it was learnt: the doubts of `steps` about a reading do not guard `loop`, and the units of
  `loop` do not guard `steps`.

## 2. The idea

**A task is a set of conditions and a question. An answer is what holds in EVERY way the conditions can be true, under
EVERY admitted reading of the text.** All the rest follows from this sentence.

Let `R1 … Rn` be the admitted readings, each a set of conditions, and `q` the term asked for:

| what is found | outcome | what is said |
|---|---|---|
| `Ri ⊢ q = v` for every i, and each `Ri` has an example | **Determined(v)** | the answer, its evidence |
| two examples that differ in `q` | **Open(e1, e2)** | what is missing, shown by the two: a question to the user |
| `Ri ⊢ False` for every i | **Contradictory** | the conditions that clash |
| neither, within the budget | **Unknown** | what is known so far; never a guess |

An ambiguous text and a task with too little data are then ONE case: two examples that differ. They may come from one
reading or from two; the question to the user is made the same way. A reading that contradicts itself is dropped if
another stands, as now.

The example matters: conditions that no value fits prove anything.

## 3. The parts

1. **One language**: okay-proof's `Formula` and `Term`, with `Statement` as its written form. Sorts: whole numbers,
   decimals, truth values, finite kinds (people, items). Units are checked at the door by okay-calc and then dropped.
2. **One state**: a list of items, each a formula with its GROUND:
   `Read(quote)`, `Known(theory, name)`, `Derived(evidence)`, `Supposed`. Observations (an example, a best value so
   far) are kept apart: they direct the search and prove nothing.
3. **One judge.** Only it adds a `Derived` item, and only by checking evidence:

   | evidence | checked by | gives |
   |---|---|---|
   | `Theorem` | the kernel of okay-proof | proved |
   | `Example` | putting the values in | the conditions can hold; a refutation |
   | `Derivation` | replay of the Datalog steps | proved over the given facts |
   | `Exhausted` | going again through a finite space stated as data | proved, trusting the enumerator |
   | `Run` | running the program again on the exact machine | the value of that program |
   | `Interval` | bounds rounded outward | a value within an error |

   The kind is said with the answer. Floating point with no bounds gives no evidence and proves nothing.
4. **Engines are handlers of one operation**: `find(state, goal): Option[Evidence]`. Linear arithmetic, corners,
   remainders, search, Datalog, the exact machine. An engine may be wrong or slow, never believed. New engine, no new
   notion.
5. **Classes are theories.** What a class knows (a balance grows by its rate; mass is moles times molar mass) becomes
   named axioms and definitions, which `okay.proof.Theory` already is. The class keeps its FORM: a small record that
   the grammar holds the model to, and a function from the record to conditions.
6. **The model has two roles**: it READS (text to conditions or to a form) and it PROPOSES (a step, when the engines
   alone do not get there). Neither can add a fact.

As effects: `Read`, `Propose`, `Find`, `Judge`, `AskUser`. The machine is one program over them.

## 4. Where the present parts go

| now | then |
|---|---|
| `Steps`, `Judge`, `Examples`, `Corners`, `Real` | the machine, the judge, four engines |
| `Statements`, `Assignment` | two forms; their solvers deleted |
| `Breakeven`, `Equilibrium`, `Reaction`, `Circuit`, `Loan`, `Subnet`, `ModPow` | forms with a theory |
| `Scheduling` | a form; the least time is a `Min` question |
| `Counting`, `GridPaths` | a finite space, `Exhausted` |
| `Program`, `Hashing`, `Table`, `Dates` | a computation, `Run` |
| `Projectile`, `Beam`, `Growth`, `Eoq`, `Stats` | a theory, `Interval` where a root or a sine enters |
| organs, okay-frames | a reading by choices, its bar a property of the reader |
| `Sure`, `Reply`, `Verdict`, `Analysis`, `Outcome` | the four outcomes, the kind of evidence |
| the doubts of `Reading`, the checks of `Validate` | one list of checks between a text and conditions |

## 5. What it does not give

- **It does not make a reading right.** Two readings with the same mistake still agree: so were residues-5 and
  residues-6 of seed 211 answered wrong. The machine moves all trust to the reading; it does not remove the need.
- Not every task is conditions. Running a program stays running a program; it only gets the same outcome and evidence.
- Free conditions are harder to write than a class's form. So forms stay; to drop them would be a loss.
- The logic is limited: linear arithmetic is decided, products and quantifiers only partly. `Unknown` will be common
  outside of what the engines cover.
- A proof costs time where a direct formula costs none.

## 6. Alternatives

| | for | against |
|---|---|---|
| only one `Reply` above the present solvers | cheap, a few days | the duplicates stay; "proved" stays unequal |
| an SMT solver (Z3) as the core | far stronger search | native, large, its answer is trusted whole; good as one ENGINE |
| Lean as the core | the strongest logic | a small model writes it badly; heavy to run beside the gateway |
| all in Datalog | simple, runs on a phone | no arithmetic reasoning |
| **okay-proof's language and kernel, all else engines** | exists, small, checked; `steps` runs on it | its engines are ours to improve |

## 7. What the paused measure shows (2026-12-26, seed 221, 30 tasks of 48, stopped half way)

26 right, 2 unanswered, 2 wrong. Read from the logs:

- **The time goes where the answer is already known.** In 19 tasks the solver's own first step was proved: 38 s in the
  middle. In 4 it was not, though the search held a right answer: they took 1740 of all 2901 s, two of them ended with
  no answer, and the model wrote twenty steps to find a proof by hand.
- hands-3: a chain of equations, each giving one more value. `a3 = 95 and b3 = 158` was not proved; `b3 = 158` and then
  `a3 = 95` were, one at a time. liars-1 and places-2: unknowns of 2 and of 6 values, nothing to invent.
- **Both wrong answers are "the conditions contradict each other"**, of a misreading both readings share. places-1: "not
  between" written as its opposite. hands-1: one name for a number at the start and at the end.
- The two readings are not independent: one model, one prompt, no chance in the choice. They catch a slip, not a
  habit.

Four improvements follow, the first two with no model at all:

1. **Values one by one** (an engine; BUILT 2026-12-26, now `Tree`): an equation with one unknown left gives its value,
   proved and put into the rest; an unknown of few values is gone through by cases, the narrowest first. The proof is
   made of small theorems. The model is asked for a step only after this. With exact readings and no model, 42 of 42
   liars, places and marbles of seed 213 were proved in one step, 1.0 s in the middle, 1.9 s at most. How many
   unanswered
   tasks this ends, only a fresh set with the model will say.
2. **A contradiction is checked by another route** (BUILT, now in `Settled`; not measured with the model). It may be the
   right end: in the logs it was so in 57 runs, of tasks made to have no answer, and wrong in 4. So the model is asked
   the task once more, freely, with no reading to share the slip with; unless it too finds no answer, the end is
   `Disputed`: not an answer, and the conditions in doubt are shown.
3. **Notions instead of formulas** (BUILT 2026-12-26 but for `says`, which is `p <-> q`; not measured): the
   language gets names with one definition each: `between(e, f, d)`,
   `distinct(...)`, `exactly 2 of (...)`, `says(b, ...)`, `p <-> q`. The model names what the words name; the machine
   writes the formula. In this set it wrote "a liar's words are false" by hand for each speaker, and "exactly 2" as a
   remainder. This is §3.5 made smaller: what is shared by classes is the notion, so a class may need no form at all.
4. **A reading tested on worlds** (the cases are BUILT, `Worlds`, see steps.md; an alarm on 27 % of right conditions, so not used). For each
   condition the search makes a small case that fits it and one that breaks it,
   and the model is asked of the SENTENCE alone: "Eve is 2nd, Finn 1st, Dan 3rd: is it true that Eve finished not
   between Finn and Dan?" Yes or no against what the condition says. To judge a case is another task than to write a
   formula, so the mistakes should be less shared. Not known: how often the model judges a case wrongly.

## 8. The way there

Each step is useful by itself, deletes something, and is not merged if it answers worse.

0. Improvements 1 and 2 of §7, then the measure of `steps` on fresh harder sets; merge.
1. **The core out of `steps`**: state, evidence, four outcomes, `find`. No new ability. Done 2026-12-26: the search and
   the proof are one tree, `Judge` only makes steps, the limits are counts, nothing mutable outside the state, the
   engines are a list of handlers of one typed `Question`, a task ends in one of the four ways. Left: the evidence as
   one type (now a theorem, or an example).
2. **The test of the idea: `Statements` and `Assignment`** as forms over the core. Guard: on some thousands of generated
   tasks the same outcomes as the present solvers, and the tasks of `loop` no worse in answers and time. Then delete the
   two solvers. If a proof takes seconds where the enumeration took milliseconds, `Exhausted` is the engine there; if
   the forms do not fit at all, stop here: the idea is wrong and only one step was spent.
3. The linear classes with theories, then the computations as `Run`. One class at a time.
4. The notions and the test on worlds (§7), measured first on the misreadings kept in the logs. One list of checks for a
   reading; every check of `steps` and `loop` then guards every form. Measured by wrong
   answers on fresh sets, as this is where they come from.
5. `abilities` and `organs` return the four outcomes. The gateway needs okay-proof on Scala Native first.

To be settled in step 1: finite kinds as a sort of okay-proof or as whole numbers with names; definitions by recursion
(a loan's balance) in the kernel or unrolled for a given number of months.
