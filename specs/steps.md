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

Where values are asked for, the examples there are come first in the same way, if they are few: what fits is shown, and
the work left is to prove that nothing else does. Of several things claimed at once the wrong one is named.

An integer between known bounds, with a remainder known, is one of a few numbers: where they are eight or fewer they
are written down by going through the range, and that they are all is proved.

## When it is solved

As soon as the whole of what is asked is proved and shown possible the task is over; nobody has to say "answer".

- *find x*: `x = 5` (or `x = 1 or x = 4`) is PROVED from the conditions (nothing else is possible), and each of its
  values is part of an example that satisfies every condition (it is possible).
- *prove s*: s is proved. *decide s*: s is proved, or an example fits the conditions and breaks it. The example is
  looked for at the start, and the proof tried again whenever a fact is learnt.
- *max/min e*: the bound is proved, and an example reaches it.
- the conditions contradict each other: proved, and that is the answer.

Where nothing is proved, the model is asked once more, freely, and its own answer is given under the words "NOT PROVED,
the model's own answer (it may be wrong)". It never counts as solved.

## What is not proved

The READING: that the formulas say what the prose says. It is checked otherwise: every condition quotes the prose, a
second reading is made without seeing the first, and the kernel compares the two; where they differ, an example that
fits one and not the other is given back to the model. A reading not settled is said, and the task is not solved.

A condition that quotes a number no statement has ("at most 47 kg and 40 litres" read as 40 of both) is asked about
once. In an outvoted reading such a condition is replaced by the settled one; all else that reading says still stands
as a doubt.

**Whole numbers where a part is possible.** "How many hours do both need together?" was read as a count, and
`36 = 7*t` has no answer in whole numbers. Where the conditions contradict each other in whole numbers alone, the kind
of each quantity that would not be whole is asked apart: a count or a measure. Asked within the reading ("look again: is
t a count?") it was no use: each reading is shown the kinds of the one before, and kept to them. A count stays one: of
guests there is indeed no answer.

**One name for several quantities.** `t = 9`, `t = 12` and `1/t = 1/9 + 1/12`: the two pipes and both. Said to the first
reading, where a name can still be added; all later ones keep to its names, so there it could not be mended.

**What was refused of right readings.** `t = 1/(1/a + 1/b)` is read now, with a, b and a + b not 0; and where the task has
fractions numbers alone are worked out (`1/(1/4 + 1/7)`, `5*6/(5 + 6)` were refused there, in whole numbers not).
Joint work, six tasks: 5 proved, before 3.

**Conditions that contradict each other are told to the first reading**, the fewest that do. Most often one name stands
for what there was at the start and at the end, and a name can be added there only: later readings keep to the names of
the first. Asked of those too, the model left out what did not fit, and a task with no answer had one. So a settled
reading that says only what an outvoted, contradictory one says, and less, is not settled.

**An outvoted reading that only left something out is no doubt.** Where all it says follows from the settled reading,
it does not say otherwise, it says less ("everyone speaks one of them" forgotten, one side of what an islander says).
It stays a doubt where
- what it lacks quotes no words of the text: then the settled reading may have made it up;
- it has a bound the settled one has not (`p <= 0.5` for `p = 0`): the words were understood otherwise;
- it says nothing of what is asked. Found by the first measure of all the changes together (GSM8K seed 13, the oven):
  the outvoted reading had no condition on the setting asked for, the two that agreed had a wrong one, and 520 was
  given for 500, which the rule alone let go. So that measure was failed, and new seeds decide again;
- the settled conditions contradict each other: all follows from those, so nothing is shown.

On 81 old undecided tasks, no model asked: held back 65 before, 44 now; the 21 let go are all right. Those tasks were
looked at while the rule was made, so new ones decide. Set before the measure: on the same new tasks (GSM8K seed 12,
Harder seed 281) no more really wrong than 6dbe42e, none wrong on Harder, at most 2 fewer right.

Settled by a third reading, the readings not the same as it stay with the task (`others`). An answer is given only if
it holds under each of them, judged by the kernel and not by the wording: every condition the proof uses follows from
the other reading, and every example fits it. Otherwise `Unsettled` names the condition it hangs on. (Measured need:
twice a wrong answer was proved without a fault, of a task misread by the majority.) Readings all wrong in the same way
are not caught by anything here.

A difference in the QUESTION: one more reading is made, not told of the others, and it has to ask what the settled one
asks; otherwise the answer is `Unsettled`, "the question: …". (Measured need: the one wrong answer this solver gave,
below.)

The kernel's statements: `+ - *` of integers or of rationals, `= != < <=`, `mod` and divisibility by a number, `max` and
`min`, `and`, `or`, `not`, `->`. No sequences, no geometry, no sums of n terms: such a task is refused as unreadable,
not guessed.

## What the judge can do

One search does everything: `Tree`, a tree of cases. At each place of it

1. the facts give what values they can (an equation with one unknown left; a remainder, a largest or smallest of what is
   known; the one number in its range that divisibility allows), each value proved and put into every other fact;
2. the numbers are asked for a contradiction: linear arithmetic of rationals, the Omega test for integers; each product
   beside the linear ones of its own unknowns; all together, products taken as unknowns and squares not negative;
3. an equation of two unknowns tells one by the other, and it is put in;
4. nothing more following, the narrowest thing is gone through by cases: an unknown of at most nine values, a fact with
   `or`; a wide range by its halves; at last a `!=`, or an `or` with one in it, which settle themselves where values
   are gone through.

A place ends in a contradiction or in values for everything. So the tree gone through whole is at once every answer
there is and the proof that there is no other. A claim is proved by supposing its opposite: every place ends in a
contradiction, or one is an example against the claim. It is given up after 4000 places, a count and not a time, so
the result does not depend on what else the machine does.

`Judge` opens no case and looks for nothing: it makes the small steps, each a theorem of the kernel, and joins the ends.

Real numbers no fraction is (x*x = 2): that nothing else is possible is proved as ever; that there IS such a number is
shown by a change of sign between two exact fractions (`Real`). This is not the kernel's proof, and the answer says so.

A task ends in one of four ways: `Determined` (values, yes, no), `Contradictory`, `Open` (it came to an end that hangs
on a doubt: the condition in doubt and an example of what else is possible, which is the question to ask), `Unknown`.

The end must hold however the text was read: it follows from each of the other readings, and what it gives is possible
there. A contradiction of the conditions is an answer ("none is possible") only if the model, solving the task freely,
finds none either: a slip of the reading ends in the same way.

## Notions

`between(b, a, c)`, `distinct(a, b, c)`, `exactly 2 of (p, q, r)`, `at least`, `at most`, `p <-> q`: said by who reads
the task, and written out as a formula here, once. "Not between" was once written by hand as "between, or before both", and
the answer was wrong.

## A reading tested on worlds (`Worlds`; built, not used in reading)

For each condition small cases of numbers are made in which it holds and in which it does not: every comparison put just
at its edge where the whole hangs on it; both sides of an "if" together; numbers below 0 and two the same, where nothing
forbids them. The model is then to judge the WORDS in each case, the condition not shown (`Model.judged`).

Without the model, by slips put into right readings of the logs, at most 12 cases for a condition: of 1101 slips in the
condition itself 1026 are shown by some case (93 %), 54 end in "the case does not say", 21 are missed, most of them one
bound left out of a long list. A wrong name (302) always ends in "does not say". 

With the model (seed 221, 16 tasks, the 14 it read; the 45 conditions of readings that gave the right answer, 319
cases): it judges 32 cases (10 %) otherwise than the right condition does, never "does not say", and 12 of the 45
conditions (27 %) get at least one such alarm. None of them in `cargo`, `implies`, `places` ("not between" too),
`residues`; they are in the words of liars, in sums of several numbers, and where the words quoted say less than the
condition ("Of 43 guests" for "none is negative"). Too many to refuse a reading for one, and 10 to 90 s a task: so
reading does not use it. The first try was worse by faults of the test itself: held to a form the model wrote an empty
list; cases outside what an unknown can be; two conditions of the same words judged apart (`Worlds.together`).

What it may serve for: two readings that differ, asked only of a case where they do; not built.

## Measured (2026-12-25, Qwen4-35B-A3B on the gateway, answers by brute force)

`steps/Test/runMain weft.steps.Bench [plain] seed=… each=…`: random tasks of eight families (`Unseen`), a seed a set.
"The model alone": free to reason, 6000 tokens, once a task.

| set | who | right | wrong | no answer | median, mean time |
|---|---|---|---|---|---|
| **seed 53, 48 tasks, never mended on, over once the answer is known** | the model alone | 46 | 2 | 0 | 36, 42 s |
| | **steps** | **48** | **0** | 0 | 32, 38 s |
| seed 41, 48 tasks, never mended on, values counted out | the model alone | 47 | 1 | 0 | 48, 51 s |
| | steps | 45 | 0 | 3 | 47, 86 s |
| seed 31, 48 tasks, never mended on, the best example first | the model alone | 48 | 0 | 0 | 44, 53 s |
| | steps | 45 | 0 | 3 | 58, 80 s |
| seed 23, 48 tasks, never mended on, with `max`/`min` | the model alone | 44 | 4 | 0 | 43, 53 s |
| | steps | 45 | 0 | 3 | 69, 106 s |
| seed 11, 48 tasks, never mended on, before `max`/`min` | the model alone | 45 | 3 | 0 | 39, 47 s |
| | steps | 41 | 0 | 7 | 78, 129 s |
| seed 7, 32 tasks, mended on | the model alone | 30 | 2 | 0 | |
| | steps, as first run | 25 | 1 | 6 | |
| | steps, mended | 29 | 0 | 3 | 91, 145 s |
| | steps with a draft first | 28 | 0 | 4 | 221, 325 s |

The five sets never mended on, together (240 tasks, the solver bettered between them): the model alone 230 right and
10 wrong, `steps` 224 right, 0 wrong, 16 with no answer. What it gives is an answer that can be relied on, or none.
Its last version, on seed 53 only, answered all 48 and took no longer than the model alone. Tasks of eight families
only, one run a set; 0 wrong of 224 is not proof of never: the reading is not proved. Nor is the model's own count
steady: on seed 31 it was right on all 48, yet asked again about `digits-1` (the unproved answer given beside) it was
wrong.

The better part of the last gain is the search's and the kernel's, not the model's: tasks of remainders are over once
they are read (as are conditions that contradict each other: 11 of the 48 took no step at all), those of the largest
and smallest after a claim or two. The families are small enough for that; it says
little of tasks where neither the values nor the best example can be gone through.

The best example first (seed 31): the bound was proved in all 12 tasks that ask for the largest or smallest; loads
took a median 72 s where seed 23 took 277 s. With no model, 200 random loads and 200 of stamps: the example climbed to
was the true best every time, and proved so at once (1.5 s at most). In tasks this small that is the work of the search
and the kernel; the model reads the task and claims the bound.

The three of seed 41 with no answer: the only value left, 879, known before the first step and gone over by the model
until the steps ran out (rows-4; hence the task is now over when its answer is known); every case gone through by
suppositions and the answer never said (coins-4); a load proved, but one reading had taken the kilograms for litres,
no number lost, so the answer hung on it (load-4).

### Tasks where one has to reason (2026-12-26)

`Bench reason [plain] seed=… each=…`, eight families (`Reasoned`): a statement about every integer (`always`, `never`),
about all real numbers (`form`), a remainder out of two others (`remainder`), integers with no bound given (`pairs`),
real sizes (`fence`), several dependent steps (`chain`), powers of a sum and a product (`powers`). Values cannot simply
be gone through in most of them.

| set, 48 tasks each, mended between the sets | who | right | wrong | no answer | median, mean time |
|---|---|---|---|---|---|
| **seed 109, a disputed question needs one more reading** | the model alone | 48 | 0 | 0 | 24, 26 s |
| | **steps** | **48** | **0** | 0 | 32, 38 s |
| seed 107 | the model alone | 48 | 0 | 0 | 27, 27 s |
| | steps | 47 | **1** | 0 | 38, 58 s |
| seed 103 | the model alone | 48 | 0 | 0 | 27, 27 s |
| | steps | 40 | 0 | 8 | 50, 78 s |

Measured, right / wrong / none, new against 6dbe42e. With the rule as first made: Harder 281 46/0/2 and 43/0/5, 283
48/0/0 and 45/0/3; GSM8K 12 31/2/3 and 33/2/1 (one of the two wrong by a wrong key), 13 27/2/7 and 29/1/6: failed,
the oven. With the last condition above, new seeds: Harder 287 47/0/1 and 45/0/3, GSM8K 14 35/0/1 and 35/0/1; six
tasks of joint work 6, before 3.

**The wrong answer** (seed 107, remainder-2), the first the solver gave on a set it was not mended on: asked for a
remainder, the settled reading asked whether it is 0, 1 or 2, and this was proved without a fault. The readings had
differed in the question, and that was not looked at. Now one more reading has to agree. This rule is tested
by `StepsSuite` only: with the model the dispute did not come up again, neither on seed 109 nor in ten more runs of the
same task (nine right, one not settled over another condition).

**The model alone made no error in these 144 tasks.** Here the solver gives a proof, not better answers, and takes
longer. Its gain needs tasks the model gets wrong, as some of the eight older families are.

The eight older families with this work in: seeds 61, 67 and 71, 24 tasks each, 71 right, 0 wrong, 1 no answer (the
model alone was not run on them).

### Harder tasks (2026-12-26)

`Bench harder [plain] seed=… each=…`, eight families (`Harder`), made because the model alone erred in none of the
reasoning ones: `cargo`, `hands`, `implies`, `liars`, `mix`, `overlap`, `places`, `residues`. Mended between the sets.

| set | who | right | wrong | no answer | median, mean time |
|---|---|---|---|---|---|
| **seed 229, 48 tasks** | the model alone | 42 | 6 | 0 | 57, 60 s |
| | steps, the one tree | 42 | 2 | 4 | 40, 52 s |
| | **steps, with notions and four outcomes** | **44** | **1** | 3 | 41, 55 s |
| **seed 227, 48 tasks, the one tree** | the model alone | 41 | 7 | 0 | 58, 62 s |
| | **steps** | **42** | **1** | 5 | 49, 68 s |
| **seed 223, 24 tasks of `cargo`, `mix`, `residues` only** | the model alone | 19 | 4 | 1 | 67, 82 s |
| | **steps** | **24** | **0** | 0 | 29, 29 s |
| seed 211, 48 tasks, before the tree | the model alone | 38 | 8 | 2 | |
| | steps | 42 | 2 | 4 | |
| seed 213, the same three families, before the tree | the model alone, 23 tasks | 17 | 5 | 1 | |
| | steps, 24 tasks | 22 | 0 | 2 | |

The three families of seed 223 were chosen beforehand as those the model alone erred in, so they show where the solver
gains, not how it does in general. The older families with the same version: 48 of 48 (`Reasoned` seed 113, `Unseen`
seed 73, 24 each).

**The wrong answer** (seed 227, places-5): "Eve finished not between Ann and Dan" was read by both readings as
`(a < e -> e < d) and (d < e -> d < a)`, which says that Eve IS between. The second reading added more of the kind and
was outvoted. The proof is right, of another task. The word is a notion now (`not between(e, a, d)`); not measured.

The five with no answer: a helper name shifted by one between readings (hands-1), a helper left unbound in the first
reading (hands-4), a syntax slip told with the wrong reason (liars-1), a slip in one reading (overlap-1), a quote not
word for word (overlap-3). The first, third and last are mended after this set.

**Seed 229, the same tasks by both versions**: six differ, four better with notions and two worse; within what one run
to another gives, so no gain is shown. What can be told apart: places-6, "not between" written by hand and wrong, is
right with the notion, as are all six of `places`. The wrong one of the new version is a reading again, hands-2: "Ben
gives Ann half, and 1 more" as `b - b/2 - 1` left and `+ b/2 - 1` come, in both readings.

**The bench itself was wrong**: the key of some `overlap` tasks was too small (a bound that did not belong in
`Harder.twos`), and right answers were counted as wrong. Found as solver and model agreed with each other and not with
the key; the logs of all sets gone through by an independent count: overlap-3 of seed 229 and three tasks of seed 233,
no others. The numbers here are the corrected ones; the key has a test now.

**"Gives" and groups** (`moved`, `groups`; seed 233, `hands` and `overlap` only, 18 tasks): with them 11 right, 0 wrong,
7 none; the version before 13, 0, 5; the model alone 12, 3, 3. No gain: `moved` was used in every task of `hands`, and
what fails there now is WHICH state a step goes on from (`c -> c3` where c2 was meant, a name used twice). `groups` was
not used once; an example is in the prompt since, not measured.

In the 120 tasks of seeds 227, 223, 113 and 73 the model never split into cases nor supposed anything: the tree does
it. It made a claim of its own in a few tasks only. In the runs since (up to Harder 241 and GSM8K seed 4) it did split,
suppose or conclude in 5 tasks and none of them was solved: every answer proved was found by the search. The moves stay:
they are how a person, or a better proposer, works with the machine, and cost nothing where not used.

### Tasks of others (2026-12-26)

`Bench [plain] file=… seed=1 each=24`: drawn from public sets by the seed, the rule said beforehand (`Bench.foreign`),
none put aside after a look at it.

| set | who | right | wrong | no answer | median, mean time |
|---|---|---|---|---|---|
| GSM8K (school), 24 | the model alone | 22 | 2 | 0 | 9, 9 s |
| | steps | 13 | 1 | 10 | 31, 37 s |
| MATH levels 4-5 (competitions), 24 | the model alone | 23 | 1 | 0 | 21, 38 s |
| | steps | 1 | 0 | 23 | 64, 125 s |

**Outside its own families the solver is worth much less, and the model alone much more.** These sets are public and may
have been in the model's training; that is not known. The solver's one wrong answer (gsm-22) is the model's too, 600 for
"tickets cost 50% more than the supplies. How much does travel cost?" where the key adds the supplies.

Why no answer: on GSM8K all ten were not READ, mostly as only the quantity asked for was named and the rest said in
words ("total distance is 12 miles"). On MATH the language of conditions has no word for the task: arrangements, sums
over divisors, roots, high powers, "for all x", functions. That is not mended by a notion or two: such tasks are not for
this solver, and the model's own answer is given, marked as not proved (right in 22 of those 23).

**Every quantity named** (the prompt and the reason given back changed; GSM8K seed 2, 36 other tasks, all on one build):
before 23 right, 0 wrong, 13 none; after **31, 0, 5**; the model alone 35, 1, 0. Of the five left three tell of something
that changes from day to day or step to step (gsm-6, gsm-17, gsm-33: `c = c - 4`), as `hands` does: what a quantity is
AFTER a step has no word in the language, and the reader makes up names for it. The other two: people in rows (gsm-7),
a proportion (gsm-16).

**What changes keeps its name** (`Changes`, 2026-12-27): `c := c - 4`, `moved(c/5 + 3, c -> a)`, and in the question
`start(c)` or `now(c)`. Which state a step goes on from is said by the order of the conditions; each change is written
out as one more unknown (`c_after1`) and an equation before the kernel sees anything, so the kernel knows nothing new.
Each on its own seed, so the rows are not to be compared with each other; no wrong answer in these 165 tasks (3 lost):

| set | build | steps: right, wrong, none | the model alone |
|---|---|---|---|
| GSM8K seed 3, 36 | with changes | 29, 0, 7 | not measured |
| Harder 239, 48 | with changes | 41, 0, 7 (3 lost to a restart of the gateway) | not measured |
| GSM8K seed 4, 36 | and small mends | 23, 0, 13 | 35, 0, 1 |
| Harder 241, 48 | and small mends | 39, 0, 9 | 41, 6, 1 |

**With the reply told to be on one line** (30f0f0a, 2026-12-27, new seeds, the model alone on the same tasks):

| set | steps: right, wrong, none | median, mean time | the model alone | median, mean time |
|---|---|---|---|---|
| GSM8K seed 6, 36 | 28, **0**, 8 | 33, 59 s | 36, 0, 0 | 10, 10 s |
| Harder 251, 48 | **40, 0**, 8 | 43, 66 s | 35, 11, 2 | 56, 60 s |

Of the 13 harder tasks the model alone gets wrong or leaves, steps answers 11, all right. On school tasks there is
nothing to gain but the proof. Why the 16 had no answer, and what was done of it since (tests only, not measured yet):
"how many can he buy" read as find and not max, with several answers left (asked about now, with two examples);
`a <-> (c -> d = 0)` not read, and written out by hand wrongly (read now); "if there is any tea" read as t = 0 in
three tasks of the same family, very like the example the prompt had then (another example now); one name before and
after a change (asked about); two readings that differ on the way and give the same answer (they agree now: each is
proved). The model's own steps took minutes in these and found nothing: 8 at most now, none in the gateway.

**Empty readings: not the grammar, the example in the prompt.** Most of what was not read had an empty list of unknowns. The first
reading alone, no second try, 36 tasks (GSM8K seed 5), temperature 0, the JSON's form told in words in all four:

| | right | wrong | none | empty | tokens, mean |
|---|---|---|---|---|---|
| held to the grammar | 9 | 1 | 26 | 16 | 114 |
| and told: on one line, no spaces outside the strings | 25 | 0 | 11 | 0 | 203 |
| no grammar | 23 | 1 | 12 | 0 | 278 |
| no grammar, and told of the one line | 23 | 1 | 12 | 0 | 197 |

The last three do not differ by more than chance; the first does. Two explanations were wrong before the right one was
found (by the session that keeps the gateway, 2026-12-28): that the grammar is to blame (that comparison had changed two
things at once), and that the model wants a new line the grammar has not (let to write one, it left 17 lists empty). It
is the EXAMPLE of the form in the prompt, written with spaces between its parts, which the grammar has not: of 18 tasks
15 lists were empty, and with the same example written without spaces none. Kept: the grammar, the example without
spaces, and the one line. The wrong one (gsm-24: "Two years ago Mark was 5 years older than half Jan's age. If Jan is
30") is read twice alike with Jan's age of today: two readings of one model share such a slip, and nothing here sees it.

**11888d4 against the version before it on the same tasks** (2026-12-28; "before" is about c9e3538; "wrong" is really
wrong: one school task, in both sets, has a wrong key, 3 for 3.5, and is counted nowhere):

| set | before: right, wrong, none | 11888d4: right, wrong, none |
|---|---|---|
| GSM8K seed 7, 36 | 30, 0, 5 | 31, 1, 3 |
| GSM8K seed 8, 36 | 30, 2, 3 | 29, 2, 4 |
| Harder 257, 48 | 44, 0, 4 | 45, 0, 3 |
| Harder 263, 48 | not measured | 42, 0, 6 |

No better and no worse than chance allows. Each wrong answer is a right proof of a wrong reading, the same slip in both
readings: 50 % read as 0.5, asked where the 50 had gone, and then half of the formula in percents (2400 % for 24 %);
"originally" passed over, -6 to "how much more"; two even numbers on a die for three; one more in the version before.
So about 3 in 100 school tasks are proved wrong, and "0 wrong" of the seeds before was luck of small sets. Mended after
it: a share said as 0.3, 0.7 or 1.3 is no lost number; an answer less than 0 to "how many", or a chance over 100, is
asked about. The die is not to be seen by either.

With the mends (1030d79), the same way of counting; seeds 7 and 8 are those it was mended on:

| set | 11888d4 | 1030d79 |
|---|---|---|
| GSM8K seed 9, 36 (new) | 32, 1, 3 | 33, 1, 2 |
| Harder 269, 48 (new) | not measured | 41, 0, 7 |
| GSM8K seed 7, 36 | 31, 1, 3 | 31, 0, 4 |
| GSM8K seed 8, 36 | 29, 2, 4 | 29, 1, 5 |

The wrong one left is one task, the die, in the sets of 8 and 9 both. Of the harder, most left without an answer are
groups that overlap and hands (6 of 7).

**The next round** (66f3262 against 1030d79, new tasks, the same for both; right, wrong by the key, none):

| set | 1030d79 | 66f3262 |
|---|---|---|
| GSM8K seed 10, 36 | 30, 2, 4 | 30, 2, 4 |
| Harder 271, 48 | 42, **1**, 5 | 44, 0, 4 |

The two of GSM8K are the same in both: 2000 cents for 20 dollars (right, but the unit is only in the meaning of the
unknown), and a text that has ten stalls and then twenty (176 by its words, the key takes ten both times). The one of
`Harder` is the first proved wrong there since the search is one tree: of 41 guests 47 speak exactly two languages,
those of one language being -9, as no condition said that a count is not negative. 66f3262 did not answer it; nothing
in it is made for that, so it is luck.

What the round has: "find the smallest n that" written as a condition on n is asked for as the min (of five such tasks 5
solved, 3 before); an answer that is a fraction no decimal is, 180/7, is found by the search where the equations are
linear (it was left to the model's steps, and the gateway has none); an unused number is asked about whatever the
question is; the calculator `conditions` tells "e = 82" and what reaches it, not "e <= 82".

**A count below 0, and units** (6a58f0a against 66f3262, new tasks, the same for both; right, wrong by the key, none):

| set | 66f3262 | 6a58f0a |
|---|---|---|
| GSM8K seed 11, 36 | 30, 3, 3 | 30, 2, 4 |
| Harder 277, 48 | 46, 0, 2 | 45, 0, 3 |

Of the wrong ones by the key: the horse race (a wrong key) in both; 6 years for 4 (the key divides by all the new income,
the solver by what it is more; disputed) in the older; and "-110" to "how much money was he out?" in both ("sells them
for 40" read as 40 each): asked about, and read so again. So such an answer, less than 0 to "how many" or "how much", or
a chance over 100, is not given at all when the reading asked about it still says it: of all the logs' five negative
answers none was right. That is after the measure, and made of tests and that one task.

**Work done together** ("one pipe fills a tank in 9 hours, another in 12"): `1/t = 1/9 + 1/12` is read since a division
by an unknown is, and proved, 36/7, in 6 to 14 s. The choice sent such tasks to `arithmetic`, where the model often gave
no answer at all; told of them in the line of `conditions`, it sends 5 of 5 there, and of 77 other messages none moves.
The wording matters: "how long several take together, each at a given speed" took 3 of 5, and moved a bug report.

A count below 0 where the largest or smallest is reached is asked about: the 47 of 41 guests, read again, gets its
conditions `>= 0`, and no wrong answer. The meaning of what is asked stands beside the value, "a = 17 (Ann's age)", in the
language of the task, and the reader is asked for the unit.

**A division by an unknown** (`n = 90/p + 90/s`) was refused and cost a reading each time; it is read now, multiplied
out, and the comparison itself says that p is not 0 (taken as given it would be false: a step that divides by p would
prove it). "The least n" and "n" are one question where one n is proved to be all there is.

### What did not help, and what is left

A draft (`WEFT_STEPS_DRAFT=1`: the model solves freely first and sees it as an unchecked plan) was expected to help and
did not. Why the seven of seed 11 had no answer: readings that differ (2: a "largest digit" said without `max`), a `max`
that cannot be written (1), remainders the model combined wrongly again and again (3), a largest value gone through by
cases until the steps ran out (1).

Left: a reading that swaps two numbers holds back a right answer (load-4 of seed 41); suppositions that together cover
everything are not joined (coins-4); reasoning tasks hard enough for the model alone to fail. A `never` that goes
into nested cases is slow (676 s once). Spent seeds: 7, 11, 23, 31, 41, 53, 61, 67, 71, 73
of `Unseen`; 101, 103, 107, 109, 113 of `Reasoned`; 201, 211, 213, 221, 223, 227, 229, 233, 239, 241, 251,
257, 263, 269, 271, 277 of `Harder`; 1 to 11 of GSM8K, 1 of MATH (the sets of GSM8K overlap a little).
The next change is measured on another.

**One tree for the six searches there were** (2026-12-26). 671 readings kept from the logs, the first step only, no
model: before, 901 s and 21 not proved, one of them a crash; the tree, 101 to 141 s by how busy the machine was and 20
not proved, all other answers the same. What stays unproved is mostly the powers whose roots are no fractions. The
search against going through all values: of 124 claims that follow none is missed (it was up to 15), nothing false
proved. With the model: seeds 227, 223, 113 and 73 above.

## Parts

- `Task`: the words: a task read, a move, a verdict, an outcome. `Statement`: text ↔ formula.
- `Engines`: what an engine can be asked (`Question`: does it follow, every value, what fits, the best, real roots) and
  the list of engines in the order they are asked. A new engine is one more in the list, and is trusted for nothing.
  1. `Tree`: the one search, by cases: proofs, and all the values there are; it stands on `Judge`, the small steps, each
     made by the kernel;
  2. `Examples`: exact search among small numbers, for examples;
  3. `Corners`: the best of linear conditions, and examples of fractions;
  4. `Climb`: from an example to a better one;
  5. `Real`: that a real solution exists, by a change of sign.
- `Steps`: the machine alone, state and move in, state and verdict out; the proposer is a function. It stands on `Posed`
  (the task as the kernel is told it), `Observed` (what the engines see before a step), `Answers` (an answer judged),
  `Settled` (the end against the other readings).
- `Solver`: from a text to the words of its end, whoever the model is. `Main`, the bench: the JVM's own (`.jvm`); all else
  is for Scala Native too. `Proved` (module `abilities`): the calculator "conditions" of the gateway.
- `Worlds`: cases of numbers a reading is tested on.
- `Changes`: what changes as the text goes on, written out as unknowns of its own.
- `Reading`, `Model` (what asks a language model), `Main`.
