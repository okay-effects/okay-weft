package weft.abilities

/** A CALCULATOR as a model is offered it: a kind of task that is solved exactly, told in one line — what comes out, from
 * which data. The model never says whether "there is something to compute"; it says which of THESE computes it, or none.
 *
 * `classes`: the forms the task is then written in (`weft.graph.loop.Problem`), the only ones the model is shown. None:
 * a program is written for the message. */
final case class Calculator(name: String, about: String, classes: List[String] = Nil)

object Calculator:
  private def of(name: String, about: String) = Calculator(name, about, List(name))

  /** those with a solver of their own */
  val solvers: Vector[Calculator] = Vector(
    Calculator("run-program", "run a program whose code is in the message: what it prints, returns, how often a line " +
      "runs", List("program")),
    of("circuit", "currents, voltages, power in a circuit of resistors and sources with given values"),
    of("beam", "deflection or stress of a simply supported beam with given load and section"),
    of("projectile", "height, range or time of a body thrown with given speed and angle"),
    of("reaction", "masses or moles in a chemical reaction with given amounts"),
    of("genetics", "chance of offspring with a phenotype from given parents"),
    of("memory-hierarchy", "average access time of caches with given hit rates and times"),
    of("subnet", "network, broadcast or host count of a given IPv4 address and prefix"),
    of("hashing", "where given keys land in a hash table with a given probing rule"),
    of("mod-pow", "a power modulo a number, all given"),
    of("counting", "how many sequences over a range meet given conditions"),
    of("grid-paths", "how many paths cross a given grid with blocked cells"),
    of("scheduling", "the shortest time for given jobs with durations and order on given workers"),
    of("loan", "balance or payments of a loan with given sum, rate and term"),
    Calculator("business", "net present value, real value, growth rate, order quantity, break-even, elasticity or " +
      "market equilibrium from given numbers",
      List("npv", "real-value", "growth", "eoq", "breakeven", "elasticity", "equilibrium")),
    of("stats", "mean, median or spread of given numbers"),
    of("table", "a value from the rows of a table that is in the message"),
    of("assignment", "who has what, from given clues, one to one"),
    of("statements", "who tells the truth and who lies, from what they are quoted to say"))

  /** what none of the others takes, by a program written for it */
  val arithmetic: Calculator = Calculator("arithmetic", "any other number, date or list that follows by formulas or " +
    "steps from quantities given in the message")

  val none = "none"

  /** the list as it is read, the same for every message (a gateway keeps it read); the question comes AFTER the message:
   * asked before it, the first of the list was taken for a third of the tasks */
  def offered(all: Vector[Calculator]): String =
    "Here are calculators. Each solves one kind of task exactly, from data that must be in the message itself; it sees " +
      "no files, logs, projects or internet.\n" + all.map(c => s"- ${c.name}: ${c.about}\n").mkString +
      s"- $none: nothing the message asks for can be computed from what it says: something must be written, changed or " +
      "looked up\n"
  val which: String = "Which calculator gives what this message asks for, or a part of it? Answer with its name and " +
    "nothing else."

  /** a message ABOUT a calculator's subject may only want work done on it ("write tests for the hash table") */
  val wants: String = "You say what the sender of a message to an assistant wants.\n" +
    "result: to be told something that is worked out from what the message says; also when they want an explanation, " +
    "advice or a fix besides.\n" +
    "work: only that code, tests, documents, settings or files be written, changed or looked into.\n" +
    "`Does the tank run dry before noon, and how to avoid it?` result. `Write a function that says when a tank runs " +
    "dry.` work."
  val wanted: String = "What does the sender want: `result` or `work`? Answer with one word."
