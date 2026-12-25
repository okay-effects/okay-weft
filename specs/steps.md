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
(a higher temperature).

Where the largest or smallest is asked, the best example comes first, then the proof that nothing is better: before
the first step the search goes from an example to a better one until it finds none, and shows it with its value (an
observation: a better one may still be). A case proved to hold nothing better closes by itself.

When every case is closed or concluded, what the surviving cases say is a fact of the parent.

## When it is solved

- *find x*: `x = 5` (or `x = 1 or x = 4`) is PROVED from the conditions (nothing else is possible), and each of its
  values is part of an example that satisfies every condition (it is possible).
- *prove s*: s is proved. *decide s*: s is proved, or an example fits the conditions and breaks it.
- *max/min e*: the bound is proved, and an example reaches it.
- the conditions contradict each other: proved, and that is the answer.

Where nothing is proved, the model is asked once more, freely, and its own answer is given under the words "NOT PROVED,
the model's own answer (it may be wrong)". It never counts as solved.

## What is not proved

The READING: that the formulas say what the prose says. It is checked otherwise: every condition quotes the prose, a
second reading is made without seeing the first, and the kernel compares the two; where they differ, an example that
fits one and not the other is given back to the model. A reading not settled is said, and the task is not solved.

Settled by a third reading, the readings not the same as it stay with the task (`others`). An answer is given only if
it holds under each of them, judged by the kernel and not by the wording: every condition the proof uses follows from
the other reading, and every example fits it. Otherwise `Unsettled` names the condition it hangs on. (Measured need:
twice a wrong answer was proved without a fault, of a task misread by the majority.) Readings all wrong in the same way
are not caught by anything here; a difference in the QUESTION is not looked at.

The kernel's statements: `+ - *` of integers or of rationals, `= != < <=`, `mod` and divisibility by a number, `max` and
`min`, `and`, `or`, `not`, `->`. No sequences, no geometry, no sums of n terms: such a task is refused as unreadable,
not guessed.

## What the judge can do

Linear arithmetic of integers (complete, by the Omega test) and rationals; round it cases on `or` and `!=`; linear
equations solved for an unknown and put in; products: each premise with a product beside the linear ones of its own
unknowns, then integer unknowns with proved bounds halved down to single values (so `b*b = 321` has no solution); all
premises' products together last. An example against a claim is looked for before a proof. 8 s a step.

## Measured (2026-12-25, Qwen4-35B-A3B on the gateway, answers by brute force)

`steps/Test/runMain weft.steps.Bench [plain] seed=… each=…`: random tasks of eight families (`Unseen`), a seed a set.
"The model alone": free to reason, 6000 tokens, once a task.

| set | who | right | wrong | no answer | median, mean time |
|---|---|---|---|---|---|
| **seed 31, 48 tasks, never mended on, the best example first** | the model alone | 48 | 0 | 0 | 44, 53 s |
| | **steps** | 45 | **0** | 3 | 58, 80 s |
| seed 23, 48 tasks, never mended on, with `max`/`min` | the model alone | 44 | 4 | 0 | 43, 53 s |
| | steps | 45 | 0 | 3 | 69, 106 s |
| seed 11, 48 tasks, never mended on, before `max`/`min` | the model alone | 45 | 3 | 0 | 39, 47 s |
| | steps | 41 | 0 | 7 | 78, 129 s |
| seed 7, 32 tasks, mended on | the model alone | 30 | 2 | 0 | |
| | steps, as first run | 25 | 1 | 6 | |
| | steps, mended | 29 | 0 | 3 | 91, 145 s |
| | steps with a draft first | 28 | 0 | 4 | 221, 325 s |

The three sets never mended on, together (144 tasks): the model alone 137 right and 7 wrong, `steps` 131 right, 0 wrong,
13 with no answer. It does not find more answers than the model; what it gives is an answer that can be relied on, or
none, at up to twice the time. Of the model's seven wrong ones it proved the right answer for six and gave none for
the seventh. Tasks of eight families only, one run a set; 0 wrong of 131 is not proof of never: the reading is not
proved. Nor is the model's own count steady: on seed 31 it was right on all 48, yet asked again about `digits-1` (the
unproved answer given beside) it was wrong.

The best example first (seed 31): the bound was proved in all 12 tasks that ask for the largest or smallest; loads
took a median 72 s where seed 23 took 277 s. With no model, 200 random loads and 200 of stamps: the example climbed to
was the true best every time, and proved so at once (1.5 s at most). In tasks this small that is the work of the search
and the kernel; the model reads the task and claims the bound.

The three of seed 31 with no answer: remainders joined, then the values not counted out of `n mod 504 = 116` (rows-1);
digits, the cases listed wrongly again and again (digits-1); a load proved, but one of the readings had said "at most 47
kg and 40 litres" as 40 of both, so the answer hung on a reading that was plainly wrong (load-5).

A draft (`WEFT_STEPS_DRAFT=1`: the model solves freely first and sees it as an unchecked plan) was expected to help and
did not. Why the seven of seed 11 had no answer: readings that differ (2: a "largest digit" said without `max`), a `max`
that cannot be written (1), remainders the model combined wrongly again and again (3), a largest value gone through by
cases until the steps ran out (1).

Left: a reading outvoted and breaking the text's own numbers should not hold back an answer (load-5); values counted
out of a remainder and a range. Seeds 7, 11, 23 and 31 are spent: the next change is measured on another.

## Parts

`Statement` (text ↔ formula), `Judge` (proofs by cases over okay-proof's arithmetic), `Examples` (exact search, for
examples), `Steps` (a machine: state and move in, state and verdict out; the proposer is a function), `Reading`, `Model`
(what asks a language model), `Main`.
