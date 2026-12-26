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

/** what is known in every way the conditions can be true, and what stands for it */
enum Answer:
  /** proved that nothing else is possible, and each value it gives shown possible by an example; `rests`: the
   * conditions the proof used */
  case Values(says: String, examples: List[String], rests: List[String], proof: Thm)
  case Yes(proof: Thm)

  /** an example fits the conditions and breaks what was asked */
  case No(example: String)

/** why an end is not given as the answer */
enum Doubt:
  /** another reading of the text does not say (or alone says) `condition`; `other`: an example that fits that reading
   * and not this end: with the end's own example, the question to ask of the user */
  case Read(condition: String, other: Option[String])

  /** no answer is possible as the text was read, and the model, solving freely, finds `other` */
  case Freely(other: String)

/** THE FOUR WAYS A TASK ENDS */
enum Outcome:
  /** the same in every way the conditions can be true, however the text was read */
  case Determined(answer: Answer)

  /** the conditions contradict each other */
  case Contradictory(rests: List[String], proof: Thm)

  /** it came to `end`, and that hangs on a doubt: more than one answer is still possible */
  case Open(doubt: Doubt, end: Outcome)

  /** neither proved nor refuted: what is known so far, never a guess */
  case Unknown(known: List[String])

final case class Run(outcome: Outcome, turns: List[Turn])
