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

  private def numbers(s: String): Set[String] = number.findAllIn(s).toSet

  /** a condition that quotes a number no statement of its reading has: "at most 47 kg and 40 litres" read
   * as 40 of both */
  private def careless(gs: List[Given], elsewhere: Set[String]): List[(Given, Set[String])] =
    val said = gs.flatMap(g => numbers(g.says)).toSet ++ elsewhere
    gs.map(g => g -> (numbers(g.quote) -- said)).filter(_._2.nonEmpty)
  private def asked(a: Ask): Set[String] = a match
    case Ask.Find(_) => Set.empty
    case a => numbers(ask(a))

  /** said once to the one who made the reading; a number can be meant otherwise ("3 dozen" is 36), so it is no fault */
  def doubts(t: Task): List[String] = careless(t.givens, asked(t.ask)).map((g, ns) =>
    s"\"${g.quote}\" has ${ns.mkString(", ")}, which no statement has: is \"${g.says}\" what the words say?")

  /** AN OUTVOTED READING, its slips put right: where it quotes a number and lost it, and the settled reading has it,
   * the settled reading's conditions on the numbers of that quote stand instead. All else it says is still a doubt */
  def repaired(other: List[Given], settled: Task): List[Given] =
    val has = settled.givens.flatMap(g => numbers(g.says)).toSet
    val slips = careless(other, asked(settled.ask)).filter(_._2.exists(has))
    if slips.isEmpty then other
    else
      val about = slips.flatMap((g, _) => numbers(g.quote)).toSet
      other.filterNot(g => slips.exists(_._1 == g)) ++
        settled.givens.filter(g => numbers(g.says).exists(about) && numbers(g.quote).exists(about))

  /** where two readings over the same unknowns differ; Left: one cannot be read */
  def compare(first: Task, second: Task, judge: Judge = Judge()): Either[String, List[Difference]] =
    val st = Statement(first.unknowns.map(_.name), if first.unknowns.forall(_.integer) then Sort.Int else Sort.Dec)
    def read(t: Task): Either[String, List[(String, Formula)]] =
      val rs = t.givens.map(g => st.read(g.says).map(g.says -> _))
      rs.collectFirst { case Left(w) => w }.toLeft(rs.collect { case Right(x) => x })
    for
      a <- read(first)
      b <- read(second)
      asks <- sameAsk(first.ask, second.ask, st, judge, List(a, b).map(_.map(_._2)))
    yield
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

  /** the other question is this task's, given its conditions */
  def asksToo(t: Task, other: Ask): Boolean = compare(t, t.copy(ask = other)).exists(_.isEmpty)

  /** the same question, said in the names of either reading: "the largest s" is "the largest l*w" where s = l*w */
  private def sameAsk(a: Ask, b: Ask, st: Statement, judge: Judge,
      givens: List[List[Formula]]): Either[String, List[Difference]] =
    def differ = List(Difference(s"the question is ${ask(a)}, not ${ask(b)}", byFirst = true, None))
    def eq(x: Either[String, Formula]) = x.map(f =>
      def follows(g: List[Formula]) =
        judge.prove(f, (g ++ st.definitions.flatMap(_.says)).map(judge.assume), 2).isDefined
      if givens.exists(follows) then Nil else differ)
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
