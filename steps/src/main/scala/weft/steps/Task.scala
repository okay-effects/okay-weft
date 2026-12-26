package weft.steps

import okay.proof.Kernel.Thm

/** what a task asks, over its unknowns */
enum Ask:
  case Find(names: List[String])
  case Prove(says: String)

  /** is it so? */
  case Decide(says: String)
  case Max(of: String)
  case Min(of: String)

final case class Unknown(name: String, meaning: String, integer: Boolean)

/** a condition: the prose's own words, and what they say */
final case class Given(quote: String, says: String)

/** THE TASK READ: what the kernel is told. Nothing here says the answer: nobody knows it. `others`: other readings
 * made of the text, not the same as this one; an answer they do not give too is not given as the answer. `asks`: other
 * questions it was read to ask, and that stayed in doubt: then no answer is given as the answer */
final case class Task(
    text: String,
    unknowns: List[Unknown],
    givens: List[Given],
    ask: Ask,
    others: List[List[Given]] = Nil,
    asks: List[Ask] = Nil
)

enum Move:
  case Claim(says: String)
  case Cases(says: String)
  case Suppose(says: String)
  case Conclude(says: String)
  case Try(says: String)
  case Drop
  case Answer(says: String)

/** what became of a move */
enum Verdict:
  /** a fact now */
  case Proved(what: String)

  /** an example fits everything known and breaks the claim */
  case NotSo(example: String)

  /** neither proved nor broken: not accepted */
  case Open(why: String)

  /** the move cannot be made here, or its text is no statement */
  case Unfit(why: String)
  case Seen(observation: String)
  case Opened(what: String)

/** one turn: the move, why it was made (the proposer's words, which prove nothing), the verdict */
final case class Turn(move: Move, why: String, verdict: Verdict)

/** what the proposer sees */
final case class View(task: Task, facts: List[(String, String)], branches: List[String], turns: List[Turn], left: Int,
    best: Option[String] = None, found: List[String] = Nil)

/** THE PROPOSER: the next step from what is known, and why. A model, a person, a script — it is trusted for nothing.
 * (A function, not an effect: the judge runs a program of its own for each proof, and one program is not run inside
 * another. The solver is a plain machine: state and move in, state and verdict out.) */
type Proposer = View => (Move, String)

enum Outcome:
  /** proved, and each value it gives shown possible by an example; `rests`: the conditions the proof used */
  case Solved(answer: String, examples: List[String], rests: List[String], proof: Thm)
  case Yes(proof: Thm)

  /** an example fits the conditions and breaks what was asked */
  case No(example: String)

  /** the conditions contradict each other */
  case Impossible(rests: List[String], proof: Thm)

  /** `end` was reached, and it is another one where the text is read with (or without) `condition` */
  case Unsettled(condition: String, end: Outcome)
  /** the conditions contradict each other as they were read, and the model, solving freely, finds `other`: one of the
   * two is wrong, and more often than not the reading */
  case Disputed(other: String, end: Outcome)
  case GaveUp(known: List[String])

final case class Run(outcome: Outcome, turns: List[Turn])
