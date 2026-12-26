# One logical machine

Status: PROPOSAL, 2026-12-26. Nothing here is built. The owner's request: the neuro-symbolic solvers unified and
simplified into one consistent logical machine, not a set of separate abilities. It would join
[steps.md](steps.md), [loop.md](loop.md), [organs.md](organs.md) and [abilities.md](abilities.md).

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

## 7. The way there

Each step is useful by itself, deletes something, and is not merged if it answers worse.

0. Finish the measure of `steps` on the harder sets; merge.
1. **The core out of `steps`**: state, evidence, four outcomes, `find`. No new ability. Guard: the suite of `steps`, and
   the answers on spent seeds as before.
2. **The test of the idea: `Statements` and `Assignment`** as forms over the core. Guard: on some thousands of generated
   tasks the same outcomes as the present solvers, and the tasks of `loop` no worse in answers and time. Then delete the
   two solvers. If a proof takes seconds where the enumeration took milliseconds, `Exhausted` is the engine there; if
   the forms do not fit at all, stop here: the idea is wrong and only one step was spent.
3. The linear classes with theories, then the computations as `Run`. One class at a time.
4. One list of checks for a reading; every check of `steps` and `loop` then guards every form. Measured by wrong
   answers on fresh sets, as this is where they come from.
5. `abilities` and `organs` return the four outcomes. The gateway needs okay-proof on Scala Native first.

To be settled in step 1: finite kinds as a sort of okay-proof or as whole numbers with names; definitions by recursion
(a loan's balance) in the kernel or unrolled for a given number of months.
