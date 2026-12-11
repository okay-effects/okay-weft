package weft.graph

import okay.datalog.{Atom, Eval, Parse}

/** RULES: logic puzzles and constraints as facts and rules (Datalog, okay-datalog), solved exactly. A small model writes
 * the facts and rules the problem states and one question; the machine derives every consequence, so a puzzle is not
 * reasoned through in a chain of thought that may slip. The source is the program, then a last line `?- atom.` (the
 * bindings that hold, as a list) or `?# atom.` (how many hold). */
object RulesSystem extends Subsystem:
  val language: Language = Language("rules",
    "logic and relations, exact: a small model WRITES facts and rules (Datalog) for the goal and a machine derives all that " +
      "follows — use it for who-is-where puzzles, ordering and constraints over a few named things, family or graph " +
      "reachability, counting what satisfies a condition; the goal states the facts and the question in words",
    Writing.Written(
      "You write a Datalog program that encodes the problem, and nothing else; a machine derives the answer. Syntax: a fact " +
        "`parent(tom, bob).`; a rule `ancestor(X, Z) :- parent(X, Y), ancestor(Y, Z).`; constants are lowercase words or numbers, " +
        "variables start with a capital; comparisons `X != Y`, `X < Y`; negation `not edge(X, Y)`. The LAST line is the question: " +
        "`?- ancestor(tom, X).` lists the values that hold, `?# ancestor(tom, X).` counts them. List every fact the problem states; " +
        "for a puzzle with a few candidates write `candidate(a). candidate(b).` and rules that rule candidates out. " +
        "Reply with the program in one code block."))

  private def split(source: String): Either[Refusal, (String, Atom, Boolean)] =
    val lines = source.linesIterator.map(_.trim).filter(_.nonEmpty).toVector
    lines.lastOption match
      case Some(q) if q.startsWith("?-") || q.startsWith("?#") =>
        Parse.atom(q.drop(2).trim.stripSuffix(".")).left.map(w => Refusal.Syntax(s"the question: $w"))
          .map(a => (lines.dropRight(1).mkString("\n"), a, q.startsWith("?#")))
      case _ => Left(Refusal.Syntax("the last line must be the question: `?- atom.` or `?# atom.`"))

  def check(source: String, inputs: Set[String]): Either[Refusal, Unit] =
    split(source).flatMap((p, _, _) => Parse.program(p).left.map(Refusal.Syntax(_))).map(_ => ())

  def run(r: Request): Either[Refusal, Answer] =
    val t0 = System.nanoTime()
    for
      s <- split(r.source)
      (text, goal, count) = s
      program <- Parse.program(text).left.map(Refusal.Syntax(_))
      result <- Eval.run(program).left.map(Refusal.Runtime(_))
    yield
      val rows = result.query(goal)
      def datum(v: String): Datum = v.toLongOption.map(n => Datum.Int(BigInt(n))).getOrElse(Datum.Str(v))
      val vars = goal.vars.distinct
      val value =
        if count then Datum.Int(BigInt(rows.size))
        else if vars.isEmpty then Datum.Bool(rows.nonEmpty)
        else if vars.size == 1 then
          val vs = rows.map(b => datum(b(vars.head))).distinct
          if vs.size == 1 then vs.head else Datum.Seq(vs)
        else Datum.Seq(rows.map(b => Datum.Str(vars.map(v => s"$v=${b(v)}").mkString(", "))))
      Answer(value, "", rows.size.toLong, (System.nanoTime() - t0) / 1_000_000, Device.Cpu)
