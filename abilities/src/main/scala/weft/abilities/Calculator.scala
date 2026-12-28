package weft.abilities

import weft.graph.loop.Ty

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
    of("beam", "deflection or stress of a loaded beam on two supports with given load and section"),
    // as "projectile" it lost a thrown ball to "beam" now and then
    Calculator("thrown-ball", "height, range or time of flight of a ball or another body thrown at a given speed and " +
      "angle", List("projectile")),
    // as "masses or moles in a chemical reaction" it took hens and rabbits, told in Russian or Ukrainian
    of("reaction", "grams or moles of chemical substances in a reaction with given amounts"),
    of("genetics", "chance of offspring with a phenotype from given parents"),
    of("memory-hierarchy", "average access time of caches with given hit rates and times"),
    of("subnet", "network, broadcast or host count of a given IPv4 address and prefix"),
    of("hashing", "where given keys land in a hash table with a given probing rule, after how many probes"),
    of("mod-pow", "a power modulo a number, all given"),
    // "how many sequences over a range" took "the largest number of guests who speak exactly two": 595 for 14
    of("counting", "how many different sequences, codes or rolls of a given length over a range meet given conditions"),
    of("grid-paths", "how many paths cross a given grid with blocked cells"),
    of("scheduling", "the shortest time for given jobs with durations and order on given workers"),
    of("loan", "the monthly payment of a loan with given sum, rate and months, or what is still owed on it"),
    // each by its own name: seven behind one word, "business", were passed over for "arithmetic" (15 tasks of 21)
    of("npv", "net present value of an outlay and yearly returns at a given discount rate"),
    of("real-value", "what a deposit is worth after inflation, or its real rate"),
    of("dates", "the date or weekday a given period after or before a given date, or the time between two given dates"),
    of("growth", "yearly growth rate, total increase or doubling time of a quantity that grew over given years"),
    of("eoq", "the order quantity of least cost, or that cost, from demand, order cost and holding cost"),
    of("breakeven", "units to sell to break even or to reach a given profit"),
    of("elasticity", "how quantity or revenue changes with a price, from a given price elasticity"),
    of("equilibrium", "price, quantity or tax revenue where given demand and supply meet"),
    of("stats", "mean, median or spread of given numbers"),
    of("table", "a total, average, count or the group with the largest total, over records or table rows that are in " +
      "the message"),
    of("assignment", "who has what, from given clues, one to one"),
    of("statements", "who tells the truth and who lies, from what they are quoted to say"))

  /** numbers told of by conditions: every step proved (module `steps`), where the gateway gives it a model to read with */
  val conditions: Calculator = Calculator("conditions", "unknown numbers from given conditions on them: equations, " +
    "limits, remainders, every number that fits; the time a job or a tank takes with several at work together, from the " +
    "time each takes alone; the largest or smallest a number can be (the largest number of people who can " +
    "speak two languages), the most that can be made or earned within given limits, the least that is enough")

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

  /** a message may need several calculators, or one several times: its parts, a calculator and a task each.
   * One part is always there (`first`): a list was left empty by a model that wanted to begin with a word */
  val parts: String = "Which calculators give what this message asks for? List the parts they compute, each with its " +
    "calculator and its task: one question, complete in itself, with every value and condition it needs copied from " +
    "the message as written there. The same calculator may come twice. A part that needs the result of another, an " +
    "explanation, advice or a change of code is not listed: it is done later. Never write a result. Reply with JSON " +
    "only: {\"first\":{\"calculator\":\"subnet\",\"task\":\"...\"},\"others\":[{\"calculator\":\"...\"," +
    "\"task\":\"...\"}]}; one part leaves others empty."
  def listed(names: List[String]): Ty =
    val part = Ty.Record(List("calculator" -> Ty.Enum(names), "task" -> Ty.Text))
    Ty.Record(List("first" -> part, "others" -> Ty.Many(part)))
  /** asked beside the values computed for a message of several: told the values are right, or it judges them instead */
  val enough: String = "A calculator was given a message and gave values. The values are right: that is not the " +
    "question. You say whether they are all the message asks for. `all`: it asks only to be told values, and every " +
    "value it asks for is given. `more`: a value it asks for is not given, or it also asks to explain, show steps, " +
    "check, compare, advise, write or make something."

  /** THE NEXT STEP, seeing what is computed. The value is NAMED first: asked to choose among "all", "compute" and "only
   * words are left", the model chose words for 27 of 54 messages; naming what is missing it was right on all of 33 */
  def next(known: Vector[String], refused: Vector[String]): String =
    val done = if known.isEmpty then "" else
      s"Some of it is computed already, exactly:\n${known.mkString("\n")}\n\nThe values are right. "
    val not = if refused.isEmpty then "" else "These calculators could not do these tasks, do not ask them the same " +
      s"again:\n${refused.mkString("\n")}\n\n"
    done + not + "What is still to be computed? `missing`: the name of a value the message asks for (a number, a " +
      "date, a name, a sum, a share, a price) that is not among those computed, in the words of the message, or " +
      s"`$nothing`. When it is worked out from another that is missing too, name that other. Explanations, " +
      "steps, equations, checks, advice, texts and code are not computed. `calculator`: " +
      "the one that gives it. `task`: one question for it, complete in itself, with every value and condition it " +
      "needs copied from the message or from what is computed. Never write a result. When nothing is missing, " +
      s"`calculator` is `$none` and `task` is empty. Reply with JSON only: " +
      "{\"missing\":\"the price of the fence\",\"calculator\":\"arithmetic\",\"task\":\"...\"} or " +
      s"{\"missing\":\"$nothing\",\"calculator\":\"$none\",\"task\":\"\"}."
  /** the task of a step when the model's own words for it will not do */
  def only(text: String, known: Vector[String], missing: String): String =
    s"$text\n\nComputed already, exactly:\n${known.mkString("\n")}\n\nFind only this: $missing"
  val left = "every value the message asks for that is not computed yet"
  val nothing = "nothing"
  def lacks(names: List[String]): Ty =
    Ty.Record(List("missing" -> Ty.Text, "calculator" -> Ty.Enum(names), "task" -> Ty.Text))
  /** no plan is longer: one that needs so many steps goes round in a ring */
  val most = 16
  /** no step is begun later than this after the message came */
  val seconds = 120
  /** as many are computed at the same time: each is a request to the same model */
  val together = 4

  /** WHAT A MESSAGE NEEDS, as one reply of three fields: the calculator; whether its result is wanted or only work done
   * about it ("write tests for the hash table"); whether that is all. One reply and not three: the message is read
   * once, and each field is written knowing the one before. The list and the meanings are the same for every message, the
   * question comes after it (`offered`) */
  def needs(all: Vector[Calculator]): String = offered(all) +
    "\nYou reply about a message with JSON of three fields.\n\n" +
    "`calculator`: which calculator gives what the message asks for, or a part of it.\n\n" +
    "`wants`: what the sender wants.\n" +
    "result: to be told something that is worked out from what the message says; also when they want an explanation, " +
    "advice or a fix besides.\n" +
    "work: only that code, tests, documents, settings or files be written, changed or looked into.\n" +
    "`Does the tank run dry before noon, and how to avoid it?` result. `Write a function that says when a tank runs " +
    "dry.` work.\n\n" +
    "`alone`: does it ask to be told one value and nothing more? A value is a number, a name, a word, a list of " +
    "names, a printed output. It does not matter how hard the value is to find.\n" +
    "yes: it has one question, and the reply can be the value alone. The facts and statements before the question do " +
    "not count, however many.\n" +
    "no: it also asks why, or to explain, fix, suggest, compare or decide, or it asks for several different things.\n" +
    "`A tank holds 90 l and loses 4 l a minute, when is it empty?` yes. `Four friends sit in a row, Kim is not at an " +
    "end, ... Who sits first?` yes. `When is it empty, and how can it last longer?` no. `How long is the fence and " +
    "what does it cost?` no."
  val need: String = "Which calculator gives what this message asks for, or a part of it; what does the sender want, " +
    "`result` or `work`; is one value all that is asked, `yes` or `no`? Reply with the JSON and nothing else."
  def needed(names: List[String]): Ty = Ty.Record(List("calculator" -> Ty.Enum(names),
    "wants" -> Ty.Enum(List("result", "work")), "alone" -> Ty.Enum(List("yes", "no"))))
