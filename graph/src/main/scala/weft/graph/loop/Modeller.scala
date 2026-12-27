package weft.graph.loop

/** BUILDING THE MODEL, REFUTABLY (specs/loop.md §4): the writer writes a model of the task as JSON under the schema's
 * grammar; `decode` and `Validate` try to refute it BEFORE any hypothesis. A refusal is told back as the error message
 * and, right after it, a small analysis of the error (what kind it is, the likely cause, what to change); the writer
 * writes again, three tries at most, then the model is `Unreadable` and the loop exits with the last errors.
 *
 * The writer is a function (the loop's `Write` effect at the edge): the instructions, the prose and what the earlier
 * tries said go in, a text comes out. */
object Modeller:
  /** one try, kept whole so a later step (and the disk) can read what happened */
  final case class Try(text: String, problem: Option[Problem], errors: List[String], analysis: String):
    def ok: Boolean = problem.nonEmpty && errors.isEmpty

  enum Outcome:
    case Built(problem: Problem, tries: List[Try])
    case Unreadable(tries: List[Try])
    def tries: List[Try]

  type Writer = (String, String, String) => String   // (system, prose, history) => text
  /** a writer told the types its reply may be of (the grammar a gateway decodes under, specs/loop.md §3.6) */
  type TypedWriter = (String, String, String, List[Ty]) => String

  val maxTries = 3

  /** what a class needs said about it, to a writer that may write it */
  private val notes: List[(String, String)] = List(
    "program" -> ("A task that states a program (what it prints, how often a statement runs) is a \"program\": " +
      "\"python\" is that program in Python, ONE LINE AN ITEM, indented with spaces, step by step as the task says " +
      "it (// for integer division), no comments; its LAST line is `answer = ` and the name that holds what is asked (a " +
      "counter for how often a statement runs); never the answer itself. "),
    "memory-hierarchy" -> ("The levels of a \"memory-hierarchy\" are its caches only; the main memory is " +
      "`memoryTime`, never a level. "),
    "loan" -> ("The rates of a \"loan\" are fractions (6% is 0.06), the first of them from month 1; " +
      "\"monthlyPayment\" is 0 when it is what is asked. "),
    "npv" -> ("The rate of an \"npv\" is a fraction (9% is 0.09). "),
    "real-value" -> ("The rates of a \"real-value\" are fractions (9% is 0.09). "),
    "breakeven" -> ("The tax rate of a \"breakeven\" is a fraction (20% is 0.2), 0 when none is said. "),
    "dates" -> ("\"start\" is the date the task states; \"count\" and \"span\" the period from it (45 Days), " +
      "\"back\" true when before it, count 0 when no period is said; \"end\" only for a second stated date, else null; " +
      "\"wanted\" is TimeBetween for how long it is between two dates (count 0, \"span\" the unit asked, Days when none " +
      "is). \"ask.kind\" is Typed Date for a date, Typed Text for a weekday, Count for days. "),
    "genetics" -> ("\"phenotype\" names each gene of the parents once, by its capital letter, with \"dominant\" true or " +
      "false for the trait asked; \"count\" is how many of the offspring show it (all three of three: 3). "),
    "statements" -> ("\"liars\" is how many of the people lie when the task itself says it (one always lies: 1; two of " +
      "three tell the truth: 1), else null; what a person says about the number goes to \"says\". "),
    "circuit" -> ("A \"circuit\" is closed: \"ground\" is the node where the source's other end and the last parts " +
      "meet; every node joins two parts or more. "))

  def system(classes: List[String] = Problem.classes): String =
    "Write a MODEL of the task below as one JSON object, nothing else. First pick the problem class (\"class\"), then " +
      "put into the model EVERY number and name the task states, each with its unit as the task writes it. A value the " +
      "task states but the answer does not need goes to \"unused\" with the reason. \"ask\" says what the task asks, in " +
      "English whatever the task's language, its unit too (m, not м; money: currency). " +
      "Write each value in the form of its type: a fraction as 9/16 (or a decimal), a percent with %, an address with " +
      "dots (10.0.0.1), a date as yyyy-mm-dd, a quantity with its unit (12 V); an amount of money is a plain number. " +
      notes.collect { case (c, note) if classes.contains(c) => note }.mkString +
      "Classes: " + classes.mkString(", ") + "." +
      (if classes.contains("other") then " Use \"other\" only when no class fits." else "")

  /** the tries: a model the validator refutes is told back as it is now (its canonical JSON), with the errors at its
   * places and the places a patch may name; the next try is a PATCH to it (specs/loop.md §3.4) or a whole model (a
   * wrong class). A text that is no model is told back whole. Only the last state is told, not every try. */
  def build(prose: String, write: Writer): Outcome = buildTyped(prose, (s, p, h, _) => write(s, p, h))

  /** the same, the writer told what its reply may be: a model of one of `classes`, or after a refuted one a patch to it
   * or a model */
  def buildTyped(prose: String, write: TypedWriter, classes: List[String] = Problem.classes): Outcome =
    @annotation.tailrec
    def go(history: String, tries: List[Try], last: Option[Problem]): Outcome =
      val text = write(system(classes), prose, history, shapes(last, classes))
      val t = attempt(text, prose, last)
      val all = tries :+ t
      if t.ok then Outcome.Built(t.problem.get, all)
      // a correction that changed nothing is asked for in the same words again: the reply would be the same
      else if all.size >= maxTries || last.nonEmpty && t.problem == last then Outcome.Unreadable(all)
      else
        val now = t.problem.orElse(last)
        go(retry(t, now), all, now)
    go("", Nil, None)

  /** the types a reply may be of: a model; after a refuted one, a patch to it first */
  def shapes(last: Option[Problem], classes: List[String] = Problem.classes): List[Ty] =
    val t = Problem.typed
    last.map(p => PatchLang.ty(t.ty, t.toVal(p))).toList :+ Problem.only(classes)

  private def retry(t: Try, model: Option[Problem]): String = model match
    case Some(p) =>
      val typed = Problem.typed
      "\nYour model is now:\n" + ModelJson.encode(p).render + "\nIt was refuted:\n" + t.errors.mkString("\n") + "\n" +
        t.analysis + "\nReply with a PATCH that fixes the refuted places, one JSON object:\n" + PatchLang.form + "\n" +
        PatchLang.shown(typed.ty, typed.toVal(p)) + "\nIf the class itself is wrong, write a whole new model instead."
    case None =>
      "\nYour model:\n" + t.text + "\nwas refuted:\n" + t.errors.mkString("\n") + "\n" + t.analysis +
        "\nWrite a corrected model."

  /** decode (a patch to the last model, or a whole model), then validate; the errors, and the analysis after them */
  def attempt(text: String, prose: String, last: Option[Problem] = None): Try =
    val read: Either[String, Problem] = (last, PatchLang.parse(text)) match
      case (Some(p), Some(j)) if PatchLang.isPatch(j) =>
        PatchLang.applyTo(p, PatchLang.complete(j)).left.map("patch: " + _)
      case _ => ModelJson.decode(text)
    read match
      case Left(why) => Try(text, None, List(s"[Unreadable] $why"), analyse(Nil, Some(why)))
      case Right(p) =>
        val issues = Validate.check(p, prose)
        Try(text, Some(p), issues.map(_.toString), analyse(issues, None))

  /** THE SMALL ANALYSIS of an error: its kind, the likely cause, what to change - worked out from the issues, so it is
   * exact and costs no tokens */
  def analyse(issues: List[Issue], unreadable: Option[String]): String =
    if unreadable.nonEmpty then
      "Analysis: the text is not a model of the schema; write one JSON object whose fields are exactly the class's fields."
    else if issues.isEmpty then "Analysis: nothing to fix."
    else
      val by = issues.groupBy(_.kind)
      val parts = List(
        by.get(IssueKind.Typed).map(is => s"${is.size} quantity(ies) have the wrong dimension: likely a unit left out or a wrong field; " +
          "write the unit the task gives."),
        by.get(IssueKind.Incomplete).map { is =>
          val missing = is.count(_.path == "prose"); val invented = is.size - missing
          (if missing > 0 then s"$missing stated value(s) are not in the model: put each in a field, or in \"unused\" with the reason it is not needed. " else "") +
            (if invented > 0 then s"$invented value(s) or name(s) in the model are not in the task: copy them from the task, do not compute them here." else "") },
        by.get(IssueKind.Inconsistent).map(is => s"${is.size} part(s) contradict each other (${is.map(_.path).distinct.take(3).mkString(", ")}): " +
          "check the names the parts refer to and the ranges."))
      "Analysis: " + parts.flatten.map(_.trim).mkString(" ")
