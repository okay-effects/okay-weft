# Steps: a solver that checks every step, for a task whose answer nobody knows

Status: the owner's idea, 2026-12-24. Module `steps` (JVM). The loop (specs/loop.md) solves a task whose CLASS is known:
the model fills in the class, exact code computes. This one has no class and no code for the task: a language model
proposes ONE STEP at a time, and a proof kernel (okay-proof: a theorem is a value only the kernel makes) judges each.

## The rule

A step becomes a fact only when it is PROVED from what is already known. Nothing is compared with a known answer, at any
point: there is none.

- **Proved**: a fact, with the theorem; its hypotheses are the conditions it rests on.
- **Does not follow**: an example is found that fits everything known and breaks the claim. The example is shown.
- **Not proved**: neither. It is NOT accepted; a smaller step is asked for.

## The moves

| move | meaning | what the kernel checks |
|---|---|---|
| `claim s` | s follows from what is known | the proof |
| `cases a or b or …` | go through the cases | that they cover everything; each is then its own branch |
| `suppose s` | see what follows from s | nothing; a contradiction proves `not s`, a conclusion C proves `s -> C` |
| `conclude s` | what this branch comes to | the proof, inside the branch |
| `try s` | look at small examples with s | nothing: an OBSERVATION, never a fact |
| `drop` | leave a supposition that leads nowhere | |
| `answer s` | the answer | see below |

A branch that contradicts itself is closed by the kernel at once; so is a case that leaves one value for everything
asked (proved, as any step). An answer given inside a branch is judged for the whole task first, then as that branch's
conclusion. A step refused since the last thing learnt is not judged again, and the next one is asked for more freely
(a higher temperature). Where the largest or smallest is asked, examples come with their value and the best is shown. When every case is closed or concluded, what the
surviving cases say is a fact of the parent.

## When it is solved

- *find x*: `x = 5` (or `x = 1 or x = 4`) is PROVED from the conditions (nothing else is possible), and each of its values
  is part of an example that satisfies every condition (it is possible).
- *prove s*: s is proved. *decide s*: s is proved, or an example fits the conditions and breaks it.
- *max/min e*: the bound is proved, and an example reaches it.
- the conditions contradict each other: proved, and that is the answer.

## What is not proved

The READING: that the formulas say what the prose says. It is checked otherwise: every condition quotes the prose, a
second reading is made without seeing the first, and the kernel compares the two; where they differ, an example that
fits one and not the other is given back to the model. A reading not settled is said, and the task is not solved.

Settled by a third reading, the conditions that differed stay with the task as DISPUTED. An answer whose proof uses
one, or whose example breaks one, is not given as the answer: `Unsettled` names the condition it hangs on. (Measured
need: a task's order `a < b < c` was in one reading, voted out by two, and a wrong answer was proved without a fault.)
Two readings wrong in the same way are not caught by anything here. A difference in the QUESTION is not among the
disputed.

The kernel's statements: `+ - *` of integers or of rationals, `= != < <=`, `mod` and divisibility by a number, `and`,
`or`, `not`, `->`. No sequences, no geometry, no sums of n terms: such a task is refused as unreadable, not guessed.

## What the judge can do

Linear arithmetic of integers (complete, by the Omega test) and rationals; round it cases on `or` and `!=`; linear
equations solved for an unknown and put in; products: each premise with a product beside the linear ones of its own
unknowns, then integer unknowns with proved bounds halved down to single values (so `b*b = 321` has no solution); all
premises' products together last. An example against a claim is looked for before a proof. 8 s a step.

## Measured (2026-12-25, Qwen4-35B-A3B, 29 prose tasks, answers by brute force; `steps/Test/runMain weft.steps.Bench`)

| | right | wrong | no answer |
|---|---|---|---|
| the model alone, free to reason (6000 tokens) | 28 | 0 | 1 |
| steps | 27 | 0 | 2 |

The model alone was run once a task, the solver after its faults on these very tasks were mended: its 27 is no measure
on unseen tasks. It is about two to three times slower on most (20–100 s), far more where a largest value is searched for
(`van` 18 min; `workshop` 26 min and `stamps` 11 min unsolved; three tasks at a time on one model). So far: the
solver gives a proof with its answer and says when it has none; that it is right where the model is WRONG is not shown,
because no task was found where this model answers wrongly.

Left: tasks the model gets wrong; a draft first, its steps then checked; the largest value searched for less blindly.

## Parts

`Statement` (text ↔ formula), `Judge` (proofs by cases over okay-proof's arithmetic), `Examples` (exact search, for
examples), `Steps` (a machine: state and move in, state and verdict out; the proposer is a function), `Reading`, `Model` (what
asks a language model), `Main`.
