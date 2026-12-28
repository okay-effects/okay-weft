package weft.steps

import okay.proof.{Fns, Formula, Linear, Sort, Term}
import okay.proof.Formula.*
import okay.proof.Term.V

/** THE READING CHECKED: the one place the kernel cannot vouch for — whether the formulas say what the prose says. What
 * can be checked is: each condition quotes the prose; each number of the prose is used; and a second reading, made
 * without the first, says the same (the kernel compares them, and where they differ gives an example of it) */
object Reading:
  /** what one of two readings says and the other does not; an example that fits the other and breaks this */
  final case class Difference(says: String, byFirst: Boolean, example: Option[String])

  private def plain(s: String): String = s.toLowerCase.replaceAll(raw"[^\p{L}\p{N}]+", " ").trim
  private val number = raw"\d+(?:[.,]\d+)?".r
  private val run = raw"[\d.,]*\d".r
  private val thousands = raw"(\d{1,3}(?:,\d{3})+)(\.\d+)?".r
  /** 9,300 is 9300 */
  private def figures(s: String): String = run.replaceAllIn(s, _.matched match
    case thousands(n, part) => n.replace(",", "") + Option(part).getOrElse("")
    case other => other)

  /** what is wrong with a reading by itself, each in words for the one who made it */
  def faults(t: Task): List[String] = unquoted(t) ++ unread(t)

  /** quotes the text does not have. A form only: what a condition says is judged by a second reading */
  def unquoted(t: Task): List[String] =
    t.givens.filterNot(g => quotes(t.text, g.quote))
      .map(g => s"the quote \"${g.quote}\" is not in the task's text: quote its exact words " +
        "(for a condition only implied, the words that imply it)")
  def quotes(text: String, quote: String): Boolean =
    plain(quote).nonEmpty && plain(text).contains(plain(quote))

  /** statements that are none, numbers of the text left out */
  def unread(t: Task): List[String] =
    val used = (t.givens.flatMap(g => List(g.quote, g.says)) :+ (t.ask match
      case Ask.Find(ns) => ""
      case Ask.Prove(s) => s
      case Ask.Decide(s) => s
      case Ask.Max(s) => s
      case Ask.Min(s) => s)).flatMap(s => number.findAllIn(figures(s))).toSet
    val out = number.findAllIn(figures(parts(t.text))).toList.distinct.filterNot(used)
    val unused = Option.when(out.nonEmpty)(s"the text's number(s) ${out.mkString(", ")} are in no condition")
    val form = Steps.of(t).left.toOption.map(why => s"a statement cannot be read: $why")
    // "no smaller one fits", said as a condition with a name of its own, is what is not read here
    form.toList ++ form.flatMap(_ => extreme(t)) ++ unused

  private val best =
    (raw"(?i)\b(?:find|determine|give|what(?:'s| is)|which is)\s+(?:me\s+)?the\s+(?:(smallest|least|lowest|fewest)|" +
      raw"(?:largest|greatest|biggest|highest))\s+(?:\w+\s+){0,4}?" +
      raw"(?:that|which|such|for which|with|leaving|divisible)\b").r
  /** "FIND THE SMALLEST n THAT ..." asked as "find n", and that nothing smaller fits written as a condition on n: it
   * says so of n itself, and nothing fits, or the wrong one */
  private def extreme(t: Task): Option[String] = t.ask match
    case Ask.Find(List(n)) =>
      best.findFirstMatchIn(sentences(t.text).last).map(m =>
        s"\"${m.matched}\" is what is asked, and no condition: ask for the " +
          s"${if m.group(1) != null then "min" else "max"} of $n, and leave out the condition that no other is better")
    case _ => None

  /** ("1 times the square" is the square: no number is lost) */
  private def numbers(s: String): Set[String] =
    number.findAllIn(figures(s).replaceAll(raw"\b1 times\b", "")).map(written).toSet
  /** "1/5 of it" is x/5: the 1 is in no statement, and none is missing (no look-around: Scala Native's regular
   * expressions refuse it) */
  private def parts(words: String): String = words.replaceAll(raw"(^|[^\d.,/])1\s?/\s?(\d)", "$1$2")
  /** $5.00 is 5 */
  private def written(n: String): String =
    if n.contains(".") then n.reverse.dropWhile(_ == '0').dropWhile(_ == '.').reverse else n
  private val percent = raw"(\d+(?:\.\d+)?)\s*(?:%|percent\b|per cent\b)".r
  /** 30% said as 0.3 of it, or as the 0.7 left, or as the 1.3 there is then */
  private def shares(quote: String, said: Set[String]): Set[String] =
    percent.findAllMatchIn(figures(quote)).map(_.group(1)).filter { n =>
      val share = BigDecimal(n) / 100
      List(share, 1 - share, 1 + share).exists(x => said(written(x.bigDecimal.toPlainString)))
    }.map(written).toSet

  /** a condition that quotes a number no statement of its reading has: "at most 47 kg and 40 litres" read
   * as 40 of both */
  private def careless(gs: List[Given], elsewhere: Set[String]): List[(Given, Set[String])] =
    val said = gs.flatMap(g => numbers(g.says)).toSet ++ elsewhere
    gs.map(g => g -> (numbers(parts(g.quote)) -- said -- shares(g.quote, said))).filter(_._2.nonEmpty)
  private def asked(a: Ask): Set[String] = a match
    case Ask.Find(_) => Set.empty
    case a => numbers(ask(a))

  /** said once to the one who made the reading; a number can be meant otherwise ("3 dozen" is 36), so it is no fault */
  def doubts(t: Task): List[String] = extreme(t).toList ++ several(t) ++ beyond(t) ++ negative(t) ++ shared(t) ++
    itself(t) ++ added(t) ++ empty(t) ++ careless(t.givens, asked(t.ask)).map((g, ns) =>
    s"\"${g.quote}\" has ${ns.mkString(", ")}, which no statement has: is \"${g.says}\" what the words say?") ++
    idle(t).map(v => s"$v is given a value in one statement and used in no other: does one of them mean $v and say " +
      "something else, or is one missing?")

  private val times = raw"(\d+) times".r
  /** "plus 1 times the square" read as `+ 1 + a^2`: a number that multiplies is added */
  private def added(t: Task): List[String] = t.givens.flatMap { g =>
    times.findAllMatchIn(g.quote).map(_.group(1)).toList.distinct.filter { k =>
      // on its own beside a "+", and nowhere a factor
      s"\\b$k\\b".r.findAllMatchIn(g.says).exists { m =>
        val (before, after) = (m.before.toString, m.after.toString.trim)
        val alone = "(?:[*/\\d.^(]\\s?|mod\\s)$".r.findFirstIn(before).isEmpty &&
          !after.headOption.exists(c => c.isLetterOrDigit || "*/(.^".contains(c))
        alone && (before.trim.endsWith("+") || after.startsWith("+"))
      } &&
      s"\\b$k\\s*[*(a-zA-Z]|\\*\\s*$k\\b".r.findFirstIn(g.says).isEmpty
    }.map(k => s"\"${g.quote}\" multiplies by $k (\"$k times ...\"), and \"${g.says}\" adds $k: is that what it says?")
  }

  /** "a1 = a1 + b/2", "c = c - c/2 - 6": a quantity before and after a change under one name. It falls out of the
   * equation, which says nothing of it then; or no amounts meet it, c being -12 ("a number is 6 less than twice itself"
   * is met by 6). A slip of the reading, that would be proved to be a task with no answer */
  private def itself(t: Task): List[String] =
    val st = Statement(t.unknowns.map(_.name), if t.unknowns.forall(_.integer) then Sort.Int else Sort.Dec)
    val judge = Judge()
    def met(e: Formula): Boolean =
      val amounts = e.free.toList.flatMap(v => st.read(s"${v.name} >= 0").toOption)
      engines(st, t, judge).follows(False, (e :: amounts ++ st.definitions.flatMap(_.says)).map(judge.assume)).isEmpty
    def slip(f: Formula): Option[String] = f match
      case e @ Eq(a, b) if a.free.intersect(b.free).nonEmpty =>
        val both = a.free.intersect(b.free)
        val out = Linear.comparison(e).exists((form, _, _) =>
          both.exists(v => !form.coeffs.keysIterator.exists(_.free.contains(v))))
        if out then Some("it falls out") else Option.when(!met(e))("no amounts from 0 up meet that")
      case _ => None
    val wrong = t.givens.flatMap(g =>
      st.read(g.says).toOption.toList.flatMap(Statement.parts).flatMap(slip).headOption.map(g -> _))
    wrong.map((g, why) => s"\"${g.says}\" has one quantity on both sides, and $why: is it called by one name before " +
      "and after it changes? A change is written c := c + 5, and moved(5, c -> a) where one gives to another")

  /** CONDITIONS THAT CONTRADICT EACH OTHER, the fewest that do: "a1 = a" at the start and "a = 48" at the end. Said
   * of the first reading alone, where a name can still be added: held to the names there are, the model left out
   * "30 in two days", and a task with no answer had one. Those that clash in whole numbers alone are asked about
   * apart (`pieces`) */
  def clash(t: Task): List[String] =
    if t.givens.length < 2 || !contradicts(t, t.givens) || pieces(t).nonEmpty then Nil
    else
      val fewest = t.givens.foldLeft(t.givens) { (kept, g) =>
        val less = kept.filterNot(_ eq g)
        if contradicts(t, less) then less else kept
      }
      List(s"no numbers meet these conditions together: ${fewest.map(g => s"\"${g.says}\"").mkString(", ")}. Is a " +
        "quantity called by one name before and after it changes, at the start and at the end? Then it needs a name " +
        "for each among the unknowns. If each says what its words say, leave them: the task has no answer then")

  private val forOne = (raw"(?i)\bhow (?:many|much)\b|\bwhich (?:whole )?number\b|" +
    raw"\bwhat (?:is|was) (?:the|this|that|my|his|her) (?:whole )?number\b").r

  /** "HOW MANY", "WHICH NUMBER" ASKS FOR ONE NUMBER, and the conditions allow several: the most is meant ("how many can
   * he buy"), or the least ("how many must he order"), or something the words imply is not said (a price is not 0) */
  private def several(t: Task): List[String] = t.ask match
    case Ask.Find(ns) if forOne.findFirstIn(sentences(t.text).last).isDefined =>
      val st = Statement(t.unknowns.map(_.name), if t.unknowns.forall(_.integer) then Sort.Int else Sort.Dec)
      val fs = t.givens.flatMap(g => st.read(g.says).toOption) ++ st.definitions.flatMap(_.says)
      val look = engines(st, t, Judge())
      val asked = st.variables.filter(v => ns.contains(v.name))
      val met = for
        one <- look.fits(fs).headOption
        // of a value that is no whole number its neighbours are not looked for
        if asked.nonEmpty && asked.forall(one(_).whole)
        same <- asked.map(v => st.read(s"${v.name} = ${one(v)}").toOption).reduce((x, y) =>
          for a <- x; b <- y yield And(a, b))
        two <- look.fits(Statement.not(same) :: fs).headOption
      yield List(one, two).map(m => st.variables.map(v => s"${v.name} = ${m(v)}").mkString(", "))
      met.toList.map(es => s"the text asks for one number, and these conditions allow more than one " +
        s"(${es.mkString("; or ")}): is the most that is possible meant (then ask: max), or the least that is enough " +
        "(ask: min), or is a condition missing that the words imply (a quantity that is not 0, a number " +
        "that is not negative)?")
    case _ => Nil

  private val amount = raw"(?i)\bhow (?:many|much|old|long|far|tall|heavy)\b".r
  private val chance = raw"(?i)\b(?:chances?|probability)\b".r
  /** AN ANSWER THAT CANNOT BE ONE: "how much more" comes to -6, a chance to 2400 % */
  def beyond(t: Task): List[String] = t.ask match
    case Ask.Find(List(n)) =>
      val question = sentences(t.text).last
      val st = Statement(t.unknowns.map(_.name), if t.unknowns.forall(_.integer) then Sort.Int else Sort.Dec)
      val fs = t.givens.flatMap(g => st.read(g.says).toOption) ++ st.definitions.flatMap(_.says)
      val value =
        for v <- st.variables.find(_.name == n); m <- engines(st, t, Judge()).fits(fs).headOption yield m(v)
      value.toList.flatMap { x =>
        if x.compare(Rat.zero) < 0 && amount.findFirstIn(question).isDefined then
          List(s"the text asks for an amount (how many, how much, how old), and by these " +
            s"conditions $n = $x, less than 0: does it ask of " +
            "other quantities (what they were before a change), or is one of the conditions the wrong way round?")
        else if x.compare(Rat(100)) > 0 && chance.findFirstIn(question).isDefined then
          List(s"by these conditions $n = $x, and a chance is at most 100 percent: is a division by 100 missing?")
        else Nil
      }
    case _ => Nil

  private val counted = raw"(?i)\b(?:how many|number of)\b".r
  /** A COUNT LESS THAN 0: of 41 guests 47 speak two languages where -9 speak one. Asked of the largest or smallest,
   * where the best there is may be reached so; nothing in the conditions forbade it */
  private def negative(t: Task): List[String] =
    val e = t.ask match
      case Ask.Max(s) => Some(s -> true)
      case Ask.Min(s) => Some(s -> false)
      case _ => None
    e.toList.flatMap { (says, most) =>
      val st = Statement(t.unknowns.map(_.name), if t.unknowns.forall(_.integer) then Sort.Int else Sort.Dec)
      val fs = t.givens.flatMap(g => st.read(g.says).toOption) ++ st.definitions.flatMap(_.says)
      val best = st.readTerm(says).toOption.flatMap(x => engines(st, t, Judge()).find(Question.Best(x, most, fs, None)))
      best.toList.flatMap(m => st.variables.zip(t.unknowns).collect {
        case (v, u) if (u.integer || counted.findFirstIn(u.meaning).isDefined) && m(v).compare(Rat.zero) < 0 =>
          s"${v.name} = ${m(v)}"
      }) match
        case Nil => Nil
        case below => List(s"these conditions allow ${below.mkString(", ")}: if that is a count of things, it cannot " +
              "be less than 0, and a condition must say so")
    }

  /** WHOLE NUMBERS WHERE A PART IS POSSIBLE: "how many hours" read as a count, and 36 = 7*t has no answer. Those that
   * would be no whole numbers were they let be; whether they may be is not told by the conditions: of guests there is
   * no answer indeed */
  def pieces(t: Task): List[Unknown] =
    val st = Statement(t.unknowns.map(_.name), Sort.Dec)
    val read = t.givens.filter(_.says.trim.nonEmpty).map(g => st.read(g.says))
    if !t.unknowns.exists(_.integer) || read.exists(_.isLeft) || !contradicts(t, t.givens) then Nil
    else
      val fs = read.flatMap(_.toOption) ++ st.definitions.flatMap(_.says)
      engines(st, parted(t, t.unknowns), Judge()).fits(fs).headOption.toList
        .flatMap(m => st.variables.zip(t.unknowns).collect { case (v, u) if u.integer && !m(v).whole => u })
  def parted(t: Task, us: List[Unknown]): Task =
    t.copy(unknowns = t.unknowns.map(u => if us.contains(u) then u.copy(integer = false) else u))

  /** ONE NAME FOR SEVERAL QUANTITIES: "t = 9" of the first pipe, "t = 12" of the second. Said where names can still be
   * added: a second reading keeps to those of the first */
  private def shared(t: Task): List[String] =
    val st = Statement(t.unknowns.map(_.name), if t.unknowns.forall(_.integer) then Sort.Int else Sort.Dec)
    val look = Examples(st.variables, Set.empty, Nil)
    t.givens.flatMap(g => st.read(g.says).toOption).flatMap(Statement.parts).collect {
      case Eq(v: V, x) if x.free.isEmpty => v.name -> look.value(x, Map.empty)
      case Eq(x, v: V) if x.free.isEmpty => v.name -> look.value(x, Map.empty)
    }.collect { case (n, Some(x)) => n -> x }.distinct.groupMap(_._1)(_._2).toList.sortBy(_._1)
      .filter(_._2.length > 1).map((n, xs) =>
        s"$n is said to be ${xs.mkString(" and ")}, and one quantity has one value: are these several quantities? " +
          "Then each needs a name of its own among the unknowns")

  def sentences(text: String): List[String] =
    val ends = "[.?!]\\s+".r.findAllMatchIn(text.trim).map(_.end).toList
    (0 :: ends).zip(ends :+ text.trim.length).map((a, b) => text.trim.substring(a, b).trim)

  /** THE SAME ANSWER, whatever each of the two says on the way to it: proved in each to be all that is possible. Asked
   * of the values by their names, or, where the names asked differ (one calls "what he has now" j, the other what he
   * had before), in their order. "The least n" and "n" are the same question where there is one n */
  def agree(a: Task, b: Task): Boolean =
    def values(t: Task): Option[(List[String], Set[List[String]])] =
      val names = t.ask match
        case Ask.Find(ns) => ns
        case Ask.Max(s) => List(s.trim)
        case Ask.Min(s) => List(s.trim)
        case _ => Nil
      names match
        case ns if ns.nonEmpty && ns.forall(n => t.unknowns.exists(_.name == n)) =>
          Steps.of(t.copy(others = Nil, asks = Nil)).toOption
            .map(_.solve(_ => (Move.Drop, ""), 1, plain = true).outcome).collect {
              case Outcome.Determined(Answer.Values(_, es, _, _)) =>
                ns -> es.map { e =>
                  val at = e.split(", ").map(_.split(" = ")).collect { case Array(n, v) => n -> v }.toMap
                  ns.map(at.getOrElse(_, "?"))
                }.toSet
            }.filterNot(_._2.exists(_.contains("?")))
        case _ => None
    values(a).exists((ns, x) =>
      values(b).exists { (ms, y) =>
        val named = ns.toSet == ms.toSet
        ns.length == ms.length && x == (if named then y.map(v => ns.map(n => v(ms.indexOf(n)))) else y)
      })

  private def engines(st: Statement, t: Task, judge: Judge): Engines =
    val integers = st.variables.zip(t.unknowns).collect { case (v, u) if u.integer => v }.toSet
    Engines.of(judge, st.variables, integers, st.definitions)

  /** a condition that holds whatever the numbers are says nothing of the task: "a - b = 2 -> a = b + 2" */
  private def empty(t: Task): List[String] =
    val st = Statement(t.unknowns.map(_.name), if t.unknowns.forall(_.integer) then Sort.Int else Sort.Dec)
    val judge = Judge()
    t.givens.filter { g =>
      g.says.contains("->") && st.read(g.says).exists(f =>
        engines(st, t, judge).follows(f, st.definitions.flatMap(_.says).map(judge.assume)).isDefined)
    }.map(g =>
      s"\"${g.says}\" is so whatever the numbers are, so it says nothing: what does \"${g.quote}\" say of them?")

  /** `v`, or (its fraction cleared) a number of it */
  private def is(t: Term, v: V): Boolean = t match
    case Term.Ap(fn, List(k, x)) if fn == Fns.mul || fn == Fns.dmul => k.free.isEmpty && x == v
    case x => x == v

  /** names worked out and then not used: "b1 = b - 4", and what follows goes on from b again */
  private def idle(t: Task): List[String] =
    val st = Statement(t.unknowns.map(_.name), if t.unknowns.forall(_.integer) then Sort.Int else Sort.Dec)
    def of(x: Either[String, Set[V]]) = x.toOption.map(_.map(_.name))
    val spoken = t.ask match
      case Ask.Find(ns) => Some(ns.toSet)
      case Ask.Max(s) => of(st.readTerm(s).map(_.free.toSet))
      case Ask.Min(s) => of(st.readTerm(s).map(_.free.toSet))
      case Ask.Prove(s) => of(st.read(s).map(_.free.toSet))
      case Ask.Decide(s) => of(st.read(s).map(_.free.toSet))
    spoken.toList.flatMap { asked =>
      val atoms = t.givens.flatMap(g => st.read(g.says).toOption).flatMap(Statement.parts)
      st.variables.filterNot(v => asked.contains(v.name) || Changes.is(v.name)).filter { v =>
        // "b1 >= 0" ties it to nothing
        atoms.filter(f => f.free.contains(v) && (f.free.size > 1 || f.isInstanceOf[Eq])) match
          case List(Eq(a, b)) => is(a, v) || is(b, v)
          case _ => false
      }.map(_.name)
    }

  /** a sum of money, called real, that is 23 times a count of chests and so on, is whole as they are. One unknown not
   * whole makes all the task's numbers fractions for the judge, and what holds of whole chests only is not provable */
  def whole(unknowns: List[Unknown], givens: List[Given]): List[Unknown] =
    val names = unknowns.map(_.name)
    val st = Statement(names, Sort.Int)
    val fs = givens.flatMap(g => st.read(g.says).toOption).flatMap(Statement.parts)
    def go(integer: Set[String]): Set[String] =
      val more = fs.flatMap {
        case Eq(a, b) => List(a -> b, b -> a).collect {
            case (v: V, t) if names.contains(v.name) && t.free.forall(x => integer(x.name)) => v.name
          }
        case _ => Nil
      }.filterNot(integer)
      if more.isEmpty then integer else go(integer ++ more)
    val are = go(unknowns.filter(_.integer).map(_.name).toSet)
    unknowns.map(u => u.copy(integer = are(u.name)))

  /** `less` says nothing that `more` does not say in the same words, and leaves something out */
  def within(t: Task, less: List[Given], more: List[Given]): Boolean =
    val st = Statement(t.unknowns.map(_.name), if t.unknowns.forall(_.integer) then Sort.Int else Sort.Dec)
    def said(gs: List[Given]) = gs.flatMap(g => st.read(g.says).toOption).flatMap(Statement.parts).toSet
    val (a, b) = (said(less), said(more))
    a.subsetOf(b) && a != b

  /** the conditions cannot all hold: so the task has no answer, or it is misread */
  def contradicts(t: Task, givens: List[Given], judge: Judge = Judge()): Boolean =
    val st = Statement(t.unknowns.map(_.name), if t.unknowns.forall(_.integer) then Sort.Int else Sort.Dec)
    val fs = givens.flatMap(g => st.read(g.says).toOption) ++ st.definitions.flatMap(_.says)
    engines(st, t, judge).follows(False, fs.map(judge.assume)).isDefined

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
      asks <- sameAsk(first, second, st, judge, List(a, b).map(_.map(_._2)))
    yield
      val defs = st.definitions.flatMap(_.says)
      def missing(from: List[(String, Formula)], of: List[(String, Formula)], byFirst: Boolean) =
        val known = (from.map(_._2) ++ defs).map(judge.assume)
        of.filter((_, f) => engines(st, first, judge).follows(f, known).isEmpty).map { (s, f) =>
          val e =
            engines(st, first, judge).fits(Statement.not(f) :: from.map(_._2) ++ defs).headOption
          Difference(s, byFirst, e.map(m => st.variables.map(v => s"${v.name} = ${m(v)}").mkString(", ")))
        }
      asks ++ missing(b, a, byFirst = true) ++ missing(a, b, byFirst = false)

  /** the other question is this task's, given its conditions; or has the same answer */
  def asksToo(t: Task, other: Ask): Boolean =
    val o = t.copy(ask = other)
    compare(t, o).exists(_.isEmpty) || agree(t, o)

  /** the same question, said in the names of either reading: "the largest s" is "the largest l*w" where s = l*w */
  private def sameAsk(first: Task, second: Task, st: Statement, judge: Judge,
      givens: List[List[Formula]]): Either[String, List[Difference]] =
    val (a, b) = (first.ask, second.ask)
    def differ = List(Difference(s"the question is ${ask(a)}, not ${ask(b)}", byFirst = true, None))
    def eq(x: Either[String, Formula]) = x.map(f =>
      def follows(g: List[Formula]) =
        engines(st, first, judge).follows(f, (g ++ st.definitions.flatMap(_.says)).map(judge.assume)).isDefined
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
