package weft.steps

import okay.proof.{Fn, Fns, Formula, Sort, Term}
import okay.proof.Formula.*
import okay.proof.Term.{Ap, D, I, V}

/** STATEMENTS AS TEXT: `x + y = 12`, `n mod 5 = 2`, `3 | n`, `x = 1 or x = 4`, `x > 2 -> y < 3`. Read into the kernel's
 * formulas, every negation pushed down to `=`. A task's numbers are all of one sort: integers, or rationals. A division
 * is cleared (both sides multiplied). By an unknown, the comparison says too that it is not 0: `a/p = b` is `p != 0 and
 * a = b*p`. It is said there and not taken as given: a step that divides by p would else prove that p is not 0.
 *
 * `n mod 5` is two new names with their definition (`n = 5q + r`, `0 ≤ r < 5`), `max(a, b)` one (`a ≤ m`, `b ≤ m`,
 * `m = a or m = b`): `definitions`, hypotheses that say
 * nothing about the task.
 *
 * NOTIONS, so that a formula is written here once and not by who reads the task: `between(b, a, c)`, `distinct(a, b,
 * c)`, `exactly 2 of (p, q, r)` (`at least`, `at most`), `p <-> q`, `groups(p, q, r; one, two, three)` (the
 * sizes of groups, and how many are in exactly 1, 2, 3 of them). What changes as the text goes on: `Changes` */
final class Statement(val names: List[String], val sort: Sort):
  import Statement.*

  val variables: List[V] = names.map(V(_, sort))
  private var defined = List.empty[Defined]
  def definitions: List[Defined] = defined.reverse

  /** the formula, or why the text is none */
  def read(text: String): Either[String, Formula] =
    try
      val p = Parser(tokens(said(text)))
      val f = p.statement()
      p.end()
      Right(f)
    catch case e: Unreadable => Left(s"\"$text\": ${e.getMessage}")

  /** a number's expression alone (`x + 2*y`): what a task asks the largest of */
  def readTerm(text: String): Either[String, Term] =
    try
      val p = Parser(tokens(text))
      val e = p.sum()
      p.end()
      if e.by.nonEmpty then fail(byUnknown)
      if e.den == 1 then Right(e.num) else Left(s"\"$text\": a fraction: ask for its multiple by ${e.den}")
    catch case e: Unreadable => Left(s"\"$text\": ${e.getMessage}")

  /** what is said of names in words — "a, b and c are positive integers", "x and y are different" — as comparisons */
  private def said(text: String): String =
    val name = names.sortBy(-_.length).map(java.util.regex.Pattern.quote).mkString(raw"\b(?:", "|", raw")\b")
    val list = s"$name(?:\\s*(?:,\\s*and|,|and)\\s+$name)*"
    val words = (s"($list)\\s+(?:is|are)\\s+(?:both\\s+|all\\s+|an?\\s+)?" +
      raw"(positive|non-?negative|different|distinct)?\s*(integers?|whole numbers?)?(\s*(?:$$|[).,;]|and\b|or\b))").r
    words.replaceAllIn(bars.replaceAllIn(text, "$1$2abs($3)"), m =>
      val ns = name.r.findAllIn(m.group(1)).toList
      val sign = Option(m.group(2)).toList.flatMap {
        case "positive" => ns.map(n => s"$n > 0")
        case "different" | "distinct" => ns.combinations(2).map(p => s"${p.head} != ${p.last}").toList
        case _ => ns.map(n => s"$n >= 0")
      }
      val whole = Option(m.group(3)).toList.flatMap(_ => ns.map(n => s"$n is an integer"))
      val all = sign ++ whole
      if all.isEmpty then java.util.regex.Matcher.quoteReplacement(m.matched) else
        all.mkString("(", " and ", ")") + m.group(4)
    )

  private def lit(n: BigInt): Term = if sort == Sort.Int then I(n) else D(BigDecimal(n))
  private def op(int: Fn, dec: Fn)(a: Term, b: Term): Term = (a, b) match
    case (I(x), I(y)) => I(if int == Fns.add then x + y else if int == Fns.sub then x - y else x * y)
    // exactly: Scala's own + and * of decimals round to 34 digits
    case (D(x), D(y)) =>
      val (p, q) = (x.bigDecimal, y.bigDecimal)
      val n = if dec == Fns.dadd then p.add(q) else if dec == Fns.dsub then p.subtract(q) else p.multiply(q)
      D(BigDecimal(n))
    case _ => Ap(if sort == Sort.Int then int else dec, List(a, b))
  private val add = op(Fns.add, Fns.dadd)
  private val sub = op(Fns.sub, Fns.dsub)
  private val mul = op(Fns.mul, Fns.dmul)

  /** `num / (den * by)`, `den > 0`, `by` unknowns multiplied. `within`: what was divided by inside of what it is
   * divided by (the a and b of `1/(1/a + 1/b)`), not 0 either; there is none where `by` is empty */
  private final case class E(num: Term, den: BigInt = 1, by: List[Term] = Nil, within: List[Term] = Nil):
    def over(d: BigInt, all: List[Term] = Nil): Term =
      all.diff(by).foldLeft(if d == den then num else mul(lit(d / den), num))(mul)
    def plain: Boolean = den == 1 && by.isEmpty
  private def times(a: E, b: E): E = 
    E(mul(a.num, b.num), a.den * b.den, a.by ++ b.by, a.within ++ b.within)
  private def join(a: E, b: E)(f: (Term, Term) => Term): E =
    val d = a.den / a.den.gcd(b.den) * b.den
    val all = a.by ++ b.by.diff(a.by)
    E(f(a.over(d, all), b.over(d, all)), d, all, a.within ++ b.within)
  /** both sides multiplied by what they are divided by; an order turns round where that is negative */
  private def cleared(a: E, b: E, turns: Boolean)(f: (Term, Term) => Formula): Formula =
    val e = join(a, b)((x, _) => x)
    val (x, y) = (a.over(e.den, e.by), b.over(e.den, e.by))
    def but(ps: List[Term], g: Formula) = ps.distinct.map(p => Not(Eq(p, lit(0))): Formula).foldRight(g)(And(_, _))
    if e.by.isEmpty then f(x, y)
    else if turns then
      val p = e.by.reduceLeft(mul)
      but(e.within, Or(And(Lt(lit(0), p), f(x, y)), And(Lt(p, lit(0)), f(y, x))))
    else but(e.within ++ e.by, f(x, y))
  private def number(e: E): Option[BigInt] = e.num match
    case I(n) if e.plain => Some(n)
    case D(n) if e.plain && n.isWhole => Some(n.toBigInt)
    case _ => None

  /** 0.5 is 5/10 */
  private def ratio(t: Term): Option[(BigInt, BigInt)] = t match
    case I(n) => Some(n -> 1)
    case D(x) =>
      val s = x.bigDecimal.scale.max(0)
      Some(BigInt(x.bigDecimal.movePointRight(s).toBigIntegerExact) -> BigInt(10).pow(s))
    case _ => None

  private def mod(of: E, by: E): Mod =
    if sort != Sort.Int then fail("a remainder is of integers, and this task has numbers that are not")
    val m = number(by).filter(_ > 0).getOrElse(fail("a remainder by something that is not a positive number"))
    if !of.plain then fail("a remainder of a fraction")
    defined.collectFirst { case x: Mod if x.of == of.num && x.by == m => x }.getOrElse {
      val k = defined.length + 1
      val made = Mod(of.num, m, V(s"q$k'", sort), V(s"r$k'", sort))
      defined ::= made
      made
    }

  /** the largest or smallest of some */
  private def pick(of: List[E], most: Boolean): Pick =
    if of.exists(!_.plain) then fail("a fraction inside max or min: multiply it out")
    val terms = of.map(_.num)
    defined.collectFirst { case x: Pick if x.of == terms && x.most == most => x }.getOrElse {
      val made = Pick(terms, most, V(s"m${defined.length + 1}'", sort))
      defined ::= made
      made
    }

  private final class Parser(ts: Vector[String]):
    private var i = 0
    private def peek: String = if i < ts.length then ts(i) else ""
    private def take(): String = { val t = peek; i += 1; t }
    private def skip(t: String): Boolean = if peek == t then { i += 1; true }
    else false
    private def need(t: String): Unit =
      if !skip(t) then fail(s"'$t' expected" + (if peek == "" then " at the end" else s" before '$peek'"))
    def end(): Unit = if i < ts.length then fail(s"not understood from '$peek' on")

    /** `a; b`: two statements, each whole: `x = 1 -> y = 2; x = 0 -> y = 3` */
    def statement(): Formula =
      val a = implication()
      if skip(";") && peek != "" && peek != ")" then And(a, statement()) else a
    private def implication(): Formula =
      val a = or()
      if skip("<->") then
        val b = or()
        if peek == "->" || peek == "<->" then fail("two arrows in one statement: put each in brackets")
        And(Or(not(a), b), Or(not(b), a))
      else if skip("->") then
        val b = or()
        if !skip("->") then Or(not(a), b)
        else
          // "x -> y and z -> w" is two statements; of longer ones it is not plain where the second begins
          b match
            case And(y, z) if spoken == 2 && peek != "" => And(Or(not(a), y), Or(not(z), last()))
            case _ => fail("two '->' in one statement: put each in brackets, (a -> b) and (c -> d)")
      else a
    private def last(): Formula =
      val f = or()
      if peek == "->" then fail("three '->' in one statement: put each in brackets, (a -> b) and (c -> d)") else f
    private def or(): Formula =
      val a = and()
      if skip("or") then Or(a, or()) else a
    private def and(): Formula =
      val a = atom()
      if skip("and") || !listed && skip(",") then
        val b = and()
        spoken += 1
        And(a, b)
      else { spoken = 1; a }
    /** how many statements the last "and" joined */
    private var spoken = 0
    /** in a list the comma parts its items, and is no "and" */
    private var listed = false
    private def within[A](list: Boolean)(read: => A): A =
      val was = listed
      listed = list
      try read finally listed = was
    private def items[A](read: => A): List[A] =
      need("(")
      val all = within(true) {
        var as = List(read)
        while skip(",") || skip(";") do as ::= read
        as.reverse
      }
      need(")")
      all
    private def notion(t: String): Boolean = peek == t && !names.contains(t)
    /** `2 of (p, q, r)` */
    private def many(): (Int, List[Formula]) =
      val n = number(sum()).filter(_.isValidInt).getOrElse(fail("a number expected: exactly 2 of (...)"))
      need("of")
      val ps = items(implication())
      if ps.length > 8 then fail("more than 8 statements in one list")
      (n.toInt, ps)
    private def least(k: Int, ps: List[Formula]): Formula =
      if k <= 0 then True
      else if k > ps.length then False
      else ps.combinations(k).map(_.reduceRight(And(_, _))).reduceRight(Or(_, _))

    private def atom(): Formula =
      if skip("not") then not(atom())
      else if notion("between") then
        i += 1
        items(sum()) match
          case List(x, a, b) =>
            def less(p: E, q: E) = cleared(p, q, turns = true)(Lt(_, _))
            Or(And(less(a, x), less(x, b)), And(less(b, x), less(x, a)))
          case _ => fail("between takes three: between(b, a, c), b between a and c")
      else if notion("distinct") then
        i += 1
        items(sum()).combinations(2).map(ps =>
          cleared(ps.head, ps.last, turns = false)((a, b) => not(Eq(a, b)))).toList match
          case Nil => fail("distinct takes two or more")
          case ps => ps.reduceRight(And(_, _))
      else if notion("groups") then
        i += 1
        groups()
      else if notion("exactly") then
        i += 1
        val (k, ps) = many()
        val all = ps.indices.toList.combinations(k.max(0)).map(on =>
          ps.indices.map(j => if on.contains(j) then ps(j) else not(ps(j))).reduceRight(And(_, _))).toList
        if k < 0 || all.isEmpty then False else all.reduceRight(Or(_, _))
      else if notion("at") then
        i += 1
        if skip("least") then { val (k, ps) = many(); least(k, ps) }
        else { need("most"); val (k, ps) = many(); not(least(k + 1, ps)) }
      else if peek == "(" then
        // a statement in brackets, or a number's expression that begins with one: the first that reads
        val at = i
        try
          need("(")
          val f = within(false)(statement())
          need(")")
          if after(peek) then f else fail("an expression")
        catch case inner: Unreadable =>
          // of the two ways it was read, the reason of the one that came farther: "'s' is not one of the unknowns",
          // not "')' expected"
          val far = i
          i = at
          try comparison() catch case outer: Unreadable => throw (if far > i then inner else outer)
      else comparison()
    private def after(t: String): Boolean = Set("", ")", "or", "and", ",", ";", "->", "<->")(t)

    private def equal(a: E, b: E): Formula = cleared(a, b, turns = false)(Eq(_, _))

    /** GROUPS THAT OVERLAP: their sizes, and how many are in exactly one of them, exactly two, … Such groups exist just
     * when the memberships add up, and no k groups together have more members than there are places for: who is in j
     * groups takes at most min(j, k) of the places (Gale and Ryser). So no part of them needs a name */
    private def groups(): Formula =
      def form = "groups takes the sizes, then how many are in exactly 1, 2, ... of them: groups(p, q; one, two)"
      def list(): List[E] =
        var es = List(sum())
        while skip(",") do es ::= sum()
        es.reverse
      need("(")
      val sizes = list()
      if !skip(";") then fail(form)
      val exactly = list()
      if !skip(")") || sizes.length != exactly.length || sizes.length < 2 then fail(form)
      if sizes.length > 5 then fail("more than 5 groups")
      if (sizes ++ exactly).exists(_.by.nonEmpty) then fail(byUnknown)
      def total(es: List[E]) = es.reduceLeft((a, b) => join(a, b)(add))
      def places(k: Int) = total(exactly.zipWithIndex.map((e, j) => E(mul(lit((j + 1).min(k)), e.num), e.den)))
      def atMost(a: E, b: E) = cleared(a, b, turns = true)(Le(_, _))
      (equal(total(sizes), places(sizes.length)) :: exactly.map(atMost(E(lit(0)), _)) :::
        (1 until sizes.length).toList.flatMap(k => sizes.combinations(k).map(s => atMost(total(s), places(k)))))
        .reduceRight(And(_, _))

    private def comparison(): Formula =
      val before = if i > 0 then ts(i - 1) else ""
      val first = sum()
      if skip("|") then
        val m = mod(sum(), first)
        return Eq(m.rest, lit(0))
      if skip("divisible") then
        need("by")
        return Eq(mod(first, sum()).rest, lit(0))
      if skip("integer") then
        // "n is an integer": nothing new where the unknowns are integers; elsewhere it cannot be said
        // (c/2 is one says that c is even)
        if first.by.nonEmpty then fail(byUnknown)
        return if sort == Sort.Int then
          if first.den == 1 then Eq(lit(0), lit(0)) else Eq(mod(E(first.num), E(lit(first.den))).rest, lit(0))
        else fail("'is an integer' cannot be said of a real number here")
      if Set("even", "odd")(peek) then
        val m = mod(first, E(lit(2)))
        return Eq(m.rest, lit(if take() == "even" then 0 else 1))
      var left = first
      var all = List.empty[Formula]
      while comparisons(peek) do
        val c = take()
        val right = sum()
        all ::= (c match
          case "=" => equal(left, right)
          case "!=" => cleared(left, right, turns = false)((a, b) => Not(Eq(a, b)))
          case "<" => cleared(left, right, turns = true)(Lt(_, _))
          case "<=" => cleared(left, right, turns = true)(Le(_, _))
          case ">" => cleared(right, left, turns = true)(Lt(_, _))
          case _ => cleared(right, left, turns = true)(Le(_, _)))
        left = right
      // "a <-> (s >= 1)", "c -> d = 0", "not c" of an a and a c that are 0 or 1. Not beside "and" or "or": who writes
      // "a and b >= 3" may mean both
      def alone = before match
        case "<->" => true
        case "->" => after(peek) && peek != "and" && peek != "or"
        case "not" => after(peek)
        case _ => false
      if all.isEmpty && (peek == "<->" || peek == "->" || alone) then
        first match
          case e @ E(v: V, _, _, _) if e.plain && variables.contains(v) => return Eq(v, lit(1))
          case _ => ()
      if all.isEmpty then fail("no comparison (=, <, <=, !=, |)" + (if peek == "" then "" else s" before '$peek'"))
      all.reverse.reduceRight(And(_, _))

    def sum(): E =
      var a = product()
      val whole = !modded
      while peek == "+" || peek == "-" do
        val o = take()
        val b = product()
        // read either way by those who write it: n^2 + (3*n mod 4), (n^2 + 3*n) mod 4
        if modded && whole then fail("what is the remainder of? Put it in brackets: (a + b) mod m, or a + (b mod m)")
        a = join(a, b)(if o == "+" then add else sub)
      a
    /** the product read last ended in a remainder, outside brackets */
    private var modded = false
    private def product(): E =
      var a = power()
      modded = false
      while true do
        if skip("*") then a = times(a, power())
        else if skip("/") then
          val b = power()
          a = number(b) match
            case Some(n) if n == 0 => fail("a division by 0")
            case Some(n) => E(if n < 0 then sub(lit(0), a.num) else a.num, a.den * n.abs, a.by, a.within)
            // by 7/36: times 36/7
            case None if b.num.free.isEmpty => ratio(b.num) match
                case Some((n, d)) if n != 0 && b.by.isEmpty =>
                  times(a, E(lit(if n < 0 then -b.den * d else b.den * d), n.abs))
                case _ => fail("a division by a fraction: multiply it out")
            case None => times(a, E(b.by.foldLeft(lit(b.den))(mul), 1, List(b.num), b.within ++ b.by))
        else if skip("mod") || skip("%") then { a = E(mod(a, power()).rest); modded = true }
        else if startsFactor(peek) then a = times(a, power()) // 2x, 3(a + b)
        else return a
      a
    private def startsFactor(t: String): Boolean = t == "(" || names.contains(t)
    private def power(): E =
      val a = unary()
      if skip("^") then
        val n =
          number(unary()).filter(n => n >= 1 && n <= 8).getOrElse(fail("a power that is not a number from 1 to 8"))
        (1 until n.toInt).foldLeft(a)((x, _) => times(x, a))
      else a
    private def unary(): E =
      if skip("-") then
        val e = unary()
        e.num match
          case I(n) => e.copy(num = I(-n))
          case D(n) => e.copy(num = D(-n))
          case t => e.copy(num = sub(lit(0), t))
      else if skip("(") then { val e = sum(); need(")"); e }
      else
        val t = take()
        if t.nonEmpty && t.head.isDigit then
          val d = BigDecimal(t)
          if sort == Sort.Dec then E(D(d))
          else if d.isWhole then E(I(d.toBigInt))
          else { val s = d.scale; E(I((d * BigDecimal(10).pow(s)).toBigInt), BigInt(10).pow(s)) }
        else if names.contains(t) then E(V(t, sort))
        else if (t == "max" || t == "min") && skip("(") then
          var of = List(sum())
          while skip(",") do of ::= sum()
          need(")")
          E(pick(of.reverse, t == "max").value)
        else if t == "abs" && skip("(") then
          val e = sum()
          need(")")
          if e.by.nonEmpty then fail(byUnknown)
          E(pick(List(E(e.num), E(sub(lit(0), e.num))), most = true).value, e.den)
        else if t == "" then fail("it ends too early")
        else fail(s"'$t' is not one of the unknowns (${names.mkString(", ")}): add the quantity to them, a name of " +
          "one word, or write the condition with their names, no words")

object Statement:
  /** a name made for what the language of formulas has no word for, and what is said of it */
  sealed trait Defined:
    def says: List[Formula]

  /** `value`: the largest (`most`) or the smallest of `of` */
  final case class Pick(of: List[Term], most: Boolean, value: V) extends Defined:
    def says: List[Formula] =
      of.map(t => if most then Le(t, value) else Le(value, t)) :+ of.map(Eq(value, _): Formula).reduceRight(Or(_, _))

  /** `of = by * times + rest`, `0 ≤ rest < by`: the names a remainder is written with */
  final case class Mod(of: Term, by: BigInt, times: V, rest: V) extends Defined:
    def says: List[Formula] = List(
      Eq(of, Ap(Fns.add, List(Ap(Fns.mul, List(I(by), times)), rest))),
      Le(I(0), rest),
      Lt(rest, I(by))
    )

  private final class Unreadable(why: String) extends RuntimeException(why, null, false, false)
  private def fail(why: String): Nothing = throw Unreadable(why)
  private val byUnknown = "a division by an unknown: multiply it out"
  private val comparisons = Set("=", "!=", "<", "<=", ">", ">=")

  /** `|x - y|`: bars in a pair, the first where a number begins; `3 | n` has one */
  private val bars = raw"(^|[-+*(=<>;,]|and|or|not)(\s*)\|([^|=<>]+)\|".r

  private val token =
    raw"\s*(\d+(?:\.\d+)?|[A-Za-z_][A-Za-z_0-9]*|<->|<=>|↔|->|=>|<=|>=|!=|<>|==|&&|\|\||[-+*/^%()=<>,;|≤≥≠·×−∧∨¬→∣])".r
  private val same = Map(
    "=>" -> "->",
    "<=>" -> "<->",
    "↔" -> "<->",
    "→" -> "->",
    "≤" -> "<=",
    "≥" -> ">=",
    "≠" -> "!=",
    "<>" -> "!=",
    "==" -> "=",
    "·" -> "*",
    "×" -> "*",
    "−" -> "-",
    "∧" -> "and",
    "&&" -> "and",
    "∨" -> "or",
    "||" -> "or",
    "¬" -> "not",
    "∣" -> "|"
  )
  private def tokens(text: String): Vector[String] =
    val out = Vector.newBuilder[String]
    var at = 0
    val s = text.trim.stripSuffix(".")
    while at < s.length do
      token.findPrefixMatchOf(s.substring(at)) match
        case Some(m) => { out += same.getOrElse(m.group(1), m.group(1)); at += m.end }
        case None if s.charAt(at) == '\'' || s.charAt(at) == '’' =>
          fail(s"\"${s.take(at + 2)}\" is words, no name: add the quantity to the unknowns, a name of one word, or " +
            "write the condition with their names and numbers alone")
        case None => fail(s"'${s.substring(at).trim.take(1)}' is not understood")
    // "n is even", "n is an integer"
    out.result().filterNot(Set("is", "an"))

  /** "for all x and y" said of a statement about any numbers says nothing more */
  def unquantified(text: String): String =
    text.trim.replaceFirst(raw"(?i)^for (?:all|any|every|each)\b[^,:]*[,:]\s*", "")
      .replaceFirst(raw"(?i),?\s+(?:is )?(?:always (?:true )?)?for (?:all|any|every|each)\b[^=<>|]*$$", "")

  /** the negation, pushed down: of `≤` it is `<` the other way */
  def not(f: Formula): Formula = f match
    case True => False
    case False => True
    case Le(a, b) => Lt(b, a)
    case Lt(a, b) => Le(b, a)
    case Not(g) => g
    case And(a, b) => Or(not(a), not(b))
    case Or(a, b) => And(not(a), not(b))
    case g => Not(g)

  /** the parts of `a or b or c` */
  def options(f: Formula): List[Formula] = f match
    case Or(a, b) => options(a) ++ options(b)
    case g => List(g)
  def parts(f: Formula): List[Formula] = f match
    case And(a, b) => parts(a) ++ parts(b)
    case g => List(g)

  /** a formula as one reads it; a remainder's names written as what they are */
  def show(f: Formula, defined: List[Defined] = Nil): String =
    def t(x: Term, level: Int): String = x match
      case v: V => defined.collectFirst {
          case m: Mod if m.rest == v => s"(${t(m.of, 0)} mod ${m.by})"
          case m: Mod if m.times == v => s"(${t(m.of, 0)} div ${m.by})"
          case p: Pick if p.value == v => s"${if p.most then "max" else "min"}(${p.of.map(t(_, 0)).mkString(", ")})"
        }.getOrElse(v.name)
      case Ap(fn, List(a, b)) =>
        val (sym, l) = fn.name match
          case "+" | "d+" => ("+", 1)
          case "-" | "d-" => ("-", 1)
          case _ => ("*", 2)
        val s = s"${t(a, l)}${if l == 1 then s" $sym " else sym}${t(b, l + (if sym == "-" then 1 else 0))}"
        if l < level then s"($s)" else s
      case other => other.toString
    def g(x: Formula, inside: Boolean): String = x match
      case Eq(a, b) => s"${t(a, 0)} = ${t(b, 0)}"
      case Lt(a, b) => s"${t(a, 0)} < ${t(b, 0)}"
      case Le(a, b) => s"${t(a, 0)} <= ${t(b, 0)}"
      case Not(Eq(a, b)) => s"${t(a, 0)} != ${t(b, 0)}"
      case Not(h) => s"not (${g(h, false)})"
      case And(a, b) => br(s"${g(a, true)} and ${g(b, true)}", inside)
      case Or(a, b) => br(s"${g(a, true)} or ${g(b, true)}", inside)
      case False => "a contradiction"
      case other => other.toString
    def br(s: String, inside: Boolean) = if inside then s"($s)" else s
    g(f, false)
