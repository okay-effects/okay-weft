package weft.steps

import okay.proof.{Formula, Sort}
import okay.proof.Formula.*

/** THE READING CHECKED: the one place the kernel cannot vouch for — whether the formulas say what the prose says. What
 * can be checked is: each condition quotes the prose; each number of the prose is used; and a second reading, made
 * without the first, says the same (the kernel compares them, and where they differ gives an example of it) */
object Reading:
  /** what one of two readings says and the other does not; an example that fits the other and breaks this */
  final case class Difference(says: String, byFirst: Boolean, example: Option[String])

  private def plain(s: String): String = s.toLowerCase.replaceAll(raw"[^\p{L}\p{N}]+", " ").trim
  private val number = raw"\d+(?:[.,]\d+)?".r

  /** what is wrong with a reading by itself, each in words for the one who made it */
  def faults(t: Task): List[String] =
    val prose = plain(t.text)
    val unquoted = t.givens.filterNot(g => plain(g.quote).nonEmpty && prose.contains(plain(g.quote)))
      .map(g => s"the quote \"${g.quote}\" is not in the task's text: quote its exact words " +
        "(for a condition only implied, the words that imply it)")
    val used = (t.givens.flatMap(g => List(g.quote, g.says)) :+ (t.ask match
      case Ask.Find(ns) => ""
      case Ask.Prove(s) => s
      case Ask.Decide(s) => s
      case Ask.Max(s) => s
      case Ask.Min(s) => s)).flatMap(number.findAllIn(_)).toSet
    val out = number.findAllIn(t.text).toList.distinct.filterNot(used)
    val unused = Option.when(out.nonEmpty)(s"the text's number(s) ${out.mkString(", ")} are in no condition")
    val form = Steps.of(t).left.toOption.map(why => s"a statement cannot be read: $why")
    unquoted ++ form ++ unused

  /** where two readings over the same unknowns differ; Left: one cannot be read */
  def compare(first: Task, second: Task, judge: Judge = Judge()): Either[String, List[Difference]] =
    val st = Statement(first.unknowns.map(_.name), if first.unknowns.forall(_.integer) then Sort.Int else Sort.Dec)
    def read(t: Task): Either[String, List[(String, Formula)]] =
      val rs = t.givens.map(g => st.read(g.says).map(g.says -> _))
      rs.collectFirst { case Left(w) => w }.toLeft(rs.collect { case Right(x) => x })
    for a <- read(first); b <- read(second); asks <- sameAsk(first.ask, second.ask, st, judge) yield
      val defs = st.definitions.flatMap(_.says)
      val ints = st.variables.zip(first.unknowns).collect { case (v, u) if u.integer => v }.toSet
      def missing(from: List[(String, Formula)], of: List[(String, Formula)], byFirst: Boolean) =
        val known = (from.map(_._2) ++ defs).map(judge.assume)
        of.filter((_, f) => judge.prove(f, known).isEmpty).map { (s, f) =>
          val e =
            Examples(st.variables, ints, st.definitions).find(Statement.not(f) :: from.map(_._2) ++ defs).headOption
          Difference(s, byFirst, e.map(m => st.variables.map(v => s"${v.name} = ${m(v)}").mkString(", ")))
        }
      asks ++ missing(b, a, byFirst = true) ++ missing(a, b, byFirst = false)

  private def sameAsk(a: Ask, b: Ask, st: Statement, judge: Judge): Either[String, List[Difference]] =
    def differ = List(Difference(s"the question is ${ask(a)}, not ${ask(b)}", byFirst = true, None))
    def eq(x: Either[String, Formula]) = x.map(f => if judge.prove(f, Nil).isDefined then Nil else differ)
    def both(p: String, q: String) =
      for x <- st.read(p); y <- st.read(q) yield And(Or(Statement.not(x), y), Or(Statement.not(y), x))
    (a, b) match
      case (Ask.Find(x), Ask.Find(y)) => Right(if x.toSet == y.toSet then Nil else differ)
      case (Ask.Prove(x), Ask.Prove(y)) => eq(both(x, y))
      case (Ask.Decide(x), Ask.Decide(y)) => eq(both(x, y))
      case (Ask.Max(x), Ask.Max(y)) => eq(st.read(s"$x = $y"))
      case (Ask.Min(x), Ask.Min(y)) => eq(st.read(s"$x = $y"))
      case _ => Right(differ)

  def ask(a: Ask): String = a match
    case Ask.Find(ns) => s"find ${ns.mkString(", ")}"
    case Ask.Prove(s) => s"prove $s"
    case Ask.Decide(s) => s"is it so that $s"
    case Ask.Max(s) => s"the largest $s"
    case Ask.Min(s) => s"the smallest $s"
