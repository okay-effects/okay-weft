package weft.graph.loop

import okay.calc.Dim

/** THE MODEL IS CHECKED BEFORE ANY HYPOTHESIS (specs/loop.md §4): the model of a task is written by a model and may be
 * wrong, so the first step can REFUTE it. Three kinds of check:
 *  - typed: a quantity has the dimension its place needs (a molar mass is mass per amount, a resistor is ohms);
 *  - complete against the prose: every number the prose states is held by the model or listed as unused with a reason, and
 *    every number the model holds is in the prose (or is one of the small implied ones);
 *  - consistent: the graph and the ranges agree (a job in `precedes` exists, no cycle, a cell is on the grid...). */
enum IssueKind:
  case Typed, Incomplete, Inconsistent

final case class Issue(kind: IssueKind, path: String, message: String):
  override def toString: String = s"[$kind] $path: $message"

object Validate:
  import IssueKind.*

  private val words = Map("one" -> 1, "two" -> 2, "three" -> 3, "four" -> 4, "five" -> 5, "six" -> 6, "seven" -> 7,
    "eight" -> 8, "nine" -> 9, "ten" -> 10, "twice" -> 2, "half" -> 0)   // half: only to be seen, not counted

  // a digit inside a name (R5, H2O, x1) is part of the name, not a number
  private val number = weft.graph.Around(raw"-?\d+(?:\.\d+)?".r, c => !(c < 128 && c.isLetter))

  /** WHAT A TEXT STATES, by type: plain numbers (a fraction `9/16` is the number 0.5625, `three` is 3) and the values of
   * the other atomic types, as keys (`ip:10.0.0.1`, `date:2026-12-18`); an address or a date is never read as numbers */
  final case class Scan(nums: Set[BigDecimal], opaque: Set[String])

  private def noDigit(c: Char) = c < '0' || c > '9'
  private def noNumber(c: Char) = noDigit(c) && c != '.'
  private val cidrRe = weft.graph.Around(raw"(\d{1,3}(?:\.\d{1,3}){3})/(\d{1,2})".r, noNumber, noDigit)
  private val ipRe = weft.graph.Around(raw"\d{1,3}(?:\.\d{1,3}){3}".r, noNumber, noNumber)
  private val dateRe = weft.graph.Around(raw"(\d{4})-(\d{1,2})-(\d{1,2})|(\d{1,2})\.(\d{1,2})\.(\d{4})".r, noDigit, noDigit)
  private val fracRe = weft.graph.Around(raw"(\d+)\s*/\s*(\d+)".r, noNumber, noDigit)

  def scan(text: String): Scan =
    var rest = text
    var opaque = Set.empty[String]
    var nums = Set.empty[BigDecimal]
    def take(re: weft.graph.Around)(f: scala.util.matching.Regex.Match => Unit): Unit =
      re.all(rest).foreach((m, _, _) => f(m)); rest = re.replace(rest, " ")
    take(cidrRe) { m => Ty.read(Ty.Cidr, m.matched).foreach { v => opaque += "ip:" + v.show.takeWhile(_ != '/'); nums += BigDecimal(m.group(2)) } }
    take(ipRe) { m => Ty.read(Ty.Ip, m.matched).foreach(v => opaque += "ip:" + v.show) }
    take(dateRe) { m => Ty.read(Ty.Date, m.matched).foreach(v => opaque += "date:" + v.show) }
    take(fracRe) { m =>
      val (a, b) = (BigDecimal(m.group(1)), BigDecimal(m.group(2)))
      if b != 0 then nums += norm((a / b).round(new java.math.MathContext(12))) }
    nums ++= number.all(rest).map((m, _, _) => norm(BigDecimal(m.matched)))
    nums ++= raw"[A-Za-z]+".r.findAllIn(rest.toLowerCase).flatMap(w => words.get(w).filter(_ > 0)).map(BigDecimal(_))
    Scan(nums, opaque)

  /** the numbers a text states, by value (`3`, `3.0` and `three` are one) */
  def numbers(text: String): Set[BigDecimal] = scan(text).nums

  /** a unit's power is no figure: "9.81 m/s^2" states 9.81 */
  private val power = raw"(m|s|м|с)\^-?\d".r
  private def units(text: String): String = power.replaceAllIn(text, m => m.group(1))

  private val thousands = raw"\b\d{1,3}(?:,\d{3})+\b".r

  private def shown(b: BigDecimal): String = b.bigDecimal.toPlainString   // 10000, not 1E+4
  private def norm(b: BigDecimal): BigDecimal = BigDecimal(b.bigDecimal.stripTrailingZeros)
  /** A BODY THROWN, NOTHING SAID OF GRAVITY: the Earth's is meant, no asker writes it (each such task was refused after
   * three tries). ONE PLACE NAMED, the Moon, Mars or Venus: its own is meant, known by the name as the Earth's is. Any
   * word of gravity, two places ("farther than on Earth" needs two values) or a place not of the list, and it must be
   * stated as ever; the solution says what g was taken */
  private val elsewhere = (raw"gravit|\bg\s*=|acceler|planet|orbit|asteroid|space|moon|lunar|mars|martian|venus|" +
    "jupiter|saturn|uranus|neptune|pluto|mercury|гравит|тяготен|тяжест|ускорен|планет|орбит|космос|лун|місяц|марс|" +
    "венер|юпитер|юпітер|сатурн|grawit|przyspiesz|ciążen|księżyc|wenus|jowisz").r
  private val word = raw"\p{L}+".r                       // `\b` knows no Cyrillic, so whole words are compared
  private val earth = raw"(?:earth|terrestrial|земл|земн|ziemi|ziemsk)\p{L}*".r
  private val places = List(
    raw"moon|lunar|лун(?:а|е|у|ы|ой|н\p{L}*)|місяц[іяю]|księżyc\p{L}*".r ->
      Set("1.6", "1.62", "1.622", "1.625", "1.63"),
    raw"mars|martian|марс\p{L}*|mars[ij]\p{L}*".r -> Set("3.7", "3.71", "3.72", "3.721", "3.73"),
    raw"venus|венер\p{L}*|wenus\p{L}*".r -> Set("8.87", "8.9"))
  /** the gravities a throw may be held with when the task gives none: of the one place it is about */
  private def known(prose: String): Set[String] =
    val said = word.findAllIn(prose).toSet
    def without(place: scala.util.matching.Regex) = word.replaceAllIn(prose, m => if place.matches(m.matched) then " " else m.matched)
    places.filter((place, _) => said.exists(place.matches)) match
      case Nil if elsewhere.findFirstIn(prose).isEmpty => Set("9.8", "9.81", "9.80665")
      case List((place, g)) if !said.exists(earth.matches) &&
        elsewhere.findFirstIn(without(place)).isEmpty => g
      case _ => Set.empty
  private def unsaid(p: Problem, m: Mention, prose: String): Boolean = p match
    case t: Projectile if m.path == "gravity" => known(prose).flatMap(g => Q.parse(s"$g m/s^2"))
      .exists(g => g.dim == t.gravity.dim && g.quantity.value == t.gravity.quantity.value)
    case _ => false

  private def small(b: BigDecimal) = b == 0 || b == 1   // implied: a coefficient 1, an unstated zero

  def check(p: Problem, prose: String): List[Issue] = typed(p) ++ complete(p, prose) ++ consistent(p) ++
    percents(p, prose) ++ roles(p, prose)

  // ---- a percent held as a fraction ---------------------------------------------------------------------------------

  private val percent = raw"(\d+(?:[.,]\d+)?)\s*(?:%|percent|per cent|процент)".r

  /** the values of a model that are fractions of one */
  private def rates(p: Problem): List[(String, Double)] = p match
    case n: Npv => List("rate" -> n.rate)
    case r: RealValue => List("nominalRate" -> r.nominalRate, "inflation" -> r.inflation)
    case b: Breakeven => List("taxRate" -> b.taxRate)
    case l: Loan => l.rates.zipWithIndex.map((r, i) => s"rates[$i].annualRate" -> r.annualRate)
    case m: MemoryHierarchy => m.levels.zipWithIndex.map((l, i) => s"levels[$i].hitRate" -> l.hitRate)
    case _ => Nil

  private val noneWords = Set("0", "no", "none", "not", "zero", "neither", "never", "without", "nor", "ни", "не", "нет",
    "жоден", "żaden", "żadne", "nie")
  private val modulo = raw"(?i)(?:\bmod(?:ulo)?\b|%)\s*(\d+)".r
  /** A number of the task in the wrong place: every number held is stated, and the answer is exact and wrong. "All three
   * show the recessive trait" was held as none of the three; "k mod 7" as a modulus of 3, one of the keys */
  private def roles(p: Problem, prose: String): List[Issue] = p match
    case h: Hashing =>
      val said = modulo.findAllMatchIn(prose).map(m => BigDecimal(m.group(1))).toSet
      ensure(said.isEmpty || said(BigDecimal(h.modulus)), "modulus",
        s"the task takes the rest by ${said.mkString(" and ")}, not by ${h.modulus}")
    case g: Genetics if g.count == 0 && !g.atLeast =>
      ensure(raw"\p{L}+|\d+".r.findAllIn(prose.toLowerCase).exists(noneWords), "count",
        "the task does not say that none of the offspring show it: count is how many do (all three: 3)")
    case _ => Nil

  /** "9%" held as 9 is 900% (a deposit of 5000 was worth 80000, said to be exact), "0.5%" held as 0.5 is 50%. A rate of
   * 100% or more must be stated as one */
  def percents(p: Problem, prose: String): List[Issue] =
    val stated = percent.findAllMatchIn(prose.toLowerCase).map(m => norm(BigDecimal(m.group(1).replace(',', '.')))).toSet
    rates(p).flatMap { (path, r) =>
      val x = norm(BigDecimal(r).abs)
      ensure(stated(norm(x * 100)) || x < 1 && !stated(x) || path.endsWith("hitRate") && x == 1, path,
        s"$r is ${norm(x * 100).bigDecimal.toPlainString}%: a rate is a fraction, 9% is written 0.09") }

  // ---- typed ------------------------------------------------------------------------------------------------------

  private def dimOf(unit: String): Option[Dim] =
    if Plain.isMoney(unit) || Solve.isPercent(unit) then Some(Dim.none) else Q.parse("1 " + unit).map(_.dim)
  private lazy val molar = Dim.mass / Dim.amount
  private lazy val ohm = dimOf("ohm").get
  private lazy val volt = dimOf("V").get
  private lazy val force = dimOf("N").get
  private lazy val pressure = dimOf("Pa").get

  private def want(path: String, q: Q, d: Dim, what: String): List[Issue] =
    if q.dim == d then Nil else List(Issue(Typed, path, s"'${q.text}' should be $what"))

  def typed(p: Problem): List[Issue] =
    val askIssue = p.ask.kind match
      case AskKind.Quantity(u, tol) =>
        (if dimOf(u).isEmpty then List(Issue(Typed, "ask.kind.unit", s"unit '$u' is not known")) else Nil) ++
          (if tol < 0 || tol >= 1 then List(Issue(Typed, "ask.kind.relTolerance",
            "the tolerance is a fraction in [0, 1)")) else Nil)
      case _ => Nil
    // the solvers read what is asked by its English words
    val (own, other) = p.ask.what.filter(_.isLetter).partition(_ < 0x80)
    val foreign = Option.when(other.length > 2 * own.length)(Issue(Typed, "ask.what",
      "say it in English: what is asked, names as the task writes them")).toList
    askIssue ++ foreign ++ (p match
      case r: Reaction =>
        r.species.zipWithIndex.flatMap((s, i) => want(s"species[$i].molarMass", s.molarMass, molar, "a mass per amount (g/mol)")) ++
          r.reagents.zipWithIndex.flatMap((g, i) =>
            if g.amount.dim == Dim.mass || g.amount.dim == Dim.amount then Nil
            else List(Issue(Typed, s"reagents[$i].amount", s"'${g.amount.text}' should be a mass or an amount of substance")))
      case c: Circuit => c.parts.zipWithIndex.flatMap((x, i) => x.kind match
        case PartKind.Resistor => want(s"parts[$i].value", x.value, ohm, "a resistance (ohm)")
        case PartKind.Source => want(s"parts[$i].value", x.value, volt, "a voltage (V)"))
      case s: Scheduling => s.jobs.zipWithIndex.flatMap((j, i) => want(s"jobs[$i].hours", j.hours, Dim.time, "a time"))
      case l: Loan => List(l.principal -> "principal", l.monthlyPayment -> "monthlyPayment").flatMap((q, n) =>
        want(n, q, Dim.none, "a plain amount of money"))
      case b: Beam =>
        List("length" -> b.length, "width" -> b.width, "height" -> b.height)
          .flatMap((n, q) => want(n, q, Dim.length, "a length")) ++
          want("load", b.load, force, "a force (N)") ++ want("modulus", b.modulus, pressure, "a modulus (Pa, GPa)")
      case p: Projectile => want("speed", p.speed, Dim.length / Dim.time, "a speed (m/s)") ++
        want("height", p.height, Dim.length, "a height (m)") ++
        want("gravity", p.gravity, Dim.length / (Dim.time * Dim.time), "an acceleration (m/s^2)")
      case m: MemoryHierarchy =>
        (m.levels.zipWithIndex.map((l, i) => s"levels[$i].time" -> l.time) :+ ("memoryTime" -> m.memoryTime))
          .flatMap((n, q) => want(n, q, Dim.time, "a time (ns)"))
      case _ => Nil)

  // ---- complete against the prose ---------------------------------------------------------------------------------

  /** a question of an extreme, in the languages people write in ("at least" and "at most" are conditions) */
  private val extreme = (raw"\b(?:largest|greatest|biggest|highest|smallest|lowest|fewest|maximum|maximal|" +
    raw"minimum|minimal|the most|the least)\b|(?:наибольш|наименьш|максимальн|минимальн|найбільш|найменш|мінімальн)\p{L}*|" +
    raw"(?:największ|najmniejsz|najwięcej|maksymaln|minimaln)\p{L}*").r

  def complete(p: Problem, written: String): List[Issue] =
    val held = p.mentions.filter(_.kind == MentionKind.Number)
    val heldScans = held.map(m => m -> scan(units(m.text)))
    val heldNums = heldScans.flatMap(_._2.nums).toSet
    val unusedScans = p.unused.map(u => scan(u.text))
    val unusedNums = unusedScans.flatMap(_.nums).toSet
    // "12,000" is one number when the model holds 12000, else it may be a list with no spaces ("101,102")
    val prose = thousands.replaceAllIn(units(written), m =>
      val whole = m.matched.replace(",", "")
      if heldNums(norm(BigDecimal(whole))) then whole else m.matched)
    val proseScan = scan(prose)
    val inProse = proseScan.nums
    val lower = prose.toLowerCase
    // small numbers said in a word of another language may be held; they are not asked for
    val inWords = Plain.said(prose)
    // "for 2 years", "through a year" held in months
    val inYears = raw"\p{L}+".r.findAllIn(lower).exists(w =>
      Set("year", "years", "annum", "лет", "рік", "lat", "lata")(w) ||
      List("год", "рок", "rok").exists(w.startsWith))

    // the coefficients of an equation the task does not write out are chemistry's: they are right when atoms balance
    val balances = p match { case r: Reaction => Formula.balanced(r); case _ => false }
    // a reagent there is plenty of: its mass is used by no formula
    val plenty = p match
      case r: Reaction => r.species.zipWithIndex.filter((s, _) => s.side == Side.Reactant &&
        !r.reagents.exists(_.species == s.name)).map((_, i) => s"species[$i]").toSet
      case _ => Set.empty[String]
    // "the last two digits" are the rest by 100
    val digits = p match
      case m: ModPow => raw"digits?\b|цифр|cyfr".r.findFirstIn(lower).nonEmpty && Set(1, 2, 3, 4, 5, 6)
        .exists(k => m.modulus == BigInt(10).pow(k))
      case _ => false

    val heldMonths = heldScans.filter(_._1.path.toLowerCase.contains("month")).flatMap(_._2.nums).toSet
    // the answer's tolerance the ask holds ("2% tolerance" as relTolerance 0.02): the prose's number is in the model
    // (loop39r beam-L1 was refused for it, though `ask` held it)
    val asked: Set[BigDecimal] = p.ask.kind match
      case AskKind.Quantity(_, t) => Set(norm(BigDecimal(t)), norm(BigDecimal(t) * 100))
      case _ => Set.empty
    def covered(n: BigDecimal) = heldNums(n) || unusedNums(n) || heldNums(norm(n / 100)) || asked(norm(n)) ||
      heldMonths(norm(n + 1)) || heldMonths(norm(n - 1)) || inYears && heldMonths(norm(n * 12))
    // how the answer is to be written ("2 significant digits") is no figure of the task: circuits were refused for it
    val figures = scan(raw"(?i)\b\d+ (significant|decimal) (digits?|figures?|places?)".r.replaceAllIn(prose, "")).nums
    val missing = figures.filterNot(n => small(n) || covered(n)).toList.sorted.map(n =>
      Issue(Incomplete, "prose", s"the prose states ${shown(n)} (a digit or a word), the model neither holds it nor lists it as unused"))
    // a fraction for a percent ("6%" held as 0.06) and a neighbouring month ("after month 6" held as 7) are the same fact said another way
    def said(m: Mention, n: BigDecimal): Boolean =
      small(n) || inProse(n) || inWords(n) || inProse(norm(n * 100)) ||
        m.path.toLowerCase.contains("month") && inYears && n % 12 == 0 && {
          val years = norm(n / 12); small(years) || inProse(years) || inWords(years) } ||
        balances && m.path.endsWith(".coefficient") || digits && m.path == "modulus" ||
        m.path.endsWith(".molarMass") && plenty(m.path.stripSuffix(".molarMass")) ||
        m.path == "parents" || m.path == "neighbours" || unsaid(p, m, lower) ||
        // a list's length is counted, not stated; "both" says two
        m.path.endsWith(".size") || (n == 2 && raw"\bboth\b".r.findFirstIn(lower).nonEmpty) ||
        (m.path.toLowerCase.contains("month") && (inProse(norm(n - 1)) || inProse(norm(n + 1))))
    val invented = heldScans.flatMap((m, sc) => sc.nums.filterNot(said(m, _)).map(n =>
      Issue(Incomplete, m.path, s"the model holds ${shown(n)}, the prose never states it"))).distinct
    val heldOpaque = heldScans.flatMap(_._2.opaque).toSet ++ unusedScans.flatMap(_.opaque)
    val opaqueMissing = (proseScan.opaque -- heldOpaque).toList.sorted.map(k =>
      Issue(Incomplete, "prose", s"the prose states ${k.dropWhile(_ != ':').drop(1)}, the model neither holds it nor lists it as unused"))
    // "how many hosts fit in a /28?": any address will do, and the solution tells none
    val anywhere = p match
      case s: Subnet => Solve.sizeOnly(s) && !proseScan.opaque.exists(_.startsWith("ip:"))
      case _ => false
    val opaqueInvented = heldScans.filterNot((m, _) => anywhere && m.path == "address").flatMap((m, sc) =>
      (sc.opaque -- proseScan.opaque).map(k =>
      Issue(Incomplete, m.path, s"the model holds ${k.dropWhile(_ != ':').drop(1)}, the prose never states it")))
    val names = p.mentions.filter(_.kind == MentionKind.Name).filterNot(m => lower.contains(m.text.toLowerCase))
      // hydrogen told by its word, held as H2
      .filterNot(m => balances && m.path.startsWith("species[")).map(m =>
      Issue(Incomplete, m.path, s"the name '${m.text}' is not in the prose"))
    // a percent the prose states may be dropped for the answer's tolerance or format, not as a figure of the task itself
    val tolerance = List("toleran", "precis", "significant", "digit", "format", "round", "error", "accura")
    val dropped = p.unused.filter(u => u.text.contains("%") && !tolerance.exists(w => u.why.toLowerCase.contains(w)))
      .map(u => Issue(Incomplete, "unused", s"'${u.text}' is a stated figure of the task, dropped: the model has no place for it, so it cannot answer this task"))
    // 36 guests, 22 of them, 12 of them, "the largest number who": counted as 595 sequences, the 22 and the 12 put aside
    val miscounted = p match
      case c: Counting =>
        val left = c.unused.filter(u => scan(u.text).nums.nonEmpty &&
          !tolerance.exists(w => u.why.toLowerCase.contains(w)))
        left.map(u =>
          Issue(Incomplete, "unused", s"'${u.text}' is a stated figure of the task, dropped: a count that leaves out " +
            "a condition is of something else, so this model cannot answer this task")) ++
          extreme.findFirstIn(lower).map(w => Issue(Incomplete, "ask", s"the task asks for the '$w': a count of " +
            "sequences is not that, so this model cannot answer this task"))
      case _ => Nil
    val vague = p.unused.filter(_.why.trim.length < 4).map(u => Issue(Incomplete, "unused", s"'${u.text}' is dropped without a reason"))
    missing ++ opaqueMissing ++ invented ++ opaqueInvented ++ names ++ vague ++ dropped ++ miscounted

  // ---- consistent -------------------------------------------------------------------------------------------------

  private def cyclic(nodes: Set[String], edges: List[(String, String)]): Boolean =
    var indeg = nodes.map(_ -> 0).toMap ++ edges.map(_._2).groupBy(identity).view.mapValues(_.size)
    var ready = indeg.filter(_._2 == 0).keys.toList
    var seen = 0
    while ready.nonEmpty do
      val n = ready.head; ready = ready.tail; seen += 1
      for (a, b) <- edges if a == n do
        indeg = indeg.updated(b, indeg(b) - 1)
        if indeg(b) == 0 then ready = b :: ready
    seen < nodes.size

  private def ensure(ok: Boolean, path: String, msg: String): List[Issue] = if ok then Nil else List(Issue(Inconsistent, path, msg))

  def consistent(p: Problem): List[Issue] = p match
    case r: Reaction =>
      val names = r.species.map(_.name).toSet
      r.reagents.zipWithIndex.flatMap((g, i) => ensure(names(g.species), s"reagents[$i].species", s"'${g.species}' is not a species of the reaction") ++
        ensure(g.purity > 0 && g.purity <= 1, s"reagents[$i].purity", "a purity is a fraction in (0, 1]")) ++
        r.yieldFraction.toList.flatMap(y => ensure(y > 0 && y <= 1, "yieldFraction", "a yield is a fraction in (0, 1]")) ++
        ensure(r.species.exists(_.side == Side.Reactant) && r.species.exists(_.side == Side.Product), "species", "a reaction has reactants and products") ++
        r.species.zipWithIndex.flatMap((s, i) => ensure(s.coefficient > 0, s"species[$i].coefficient", "a coefficient is positive"))
    case c: Circuit =>
      val degree = c.parts.flatMap(x => List(x.between.a, x.between.b)).groupBy(identity).view.mapValues(_.size)
      ensure(degree.contains(c.ground), "ground", s"the ground '${c.ground}' is not a node of the circuit") ++
        degree.collect { case (n, 1) => Issue(Inconsistent, "parts",
          s"node '$n' has one part: a loose end (the current must return: join it to the node where the " +
            s"circuit closes)") } ++
        c.parts.zipWithIndex.flatMap((x, i) => ensure(x.between.a != x.between.b, s"parts[$i]", s"${x.name} connects a node to itself")) ++
        ensure(c.parts.exists(_.kind == PartKind.Source), "parts", "a circuit has a source")
    case s: Scheduling =>
      val names = s.jobs.map(_.name).toSet
      s.precedes.zipWithIndex.flatMap((e, i) => ensure(names(e.first) && names(e.`then`), s"precedes[$i]", s"${e.first} -> ${e.`then`}: a job is not in the list")) ++
        ensure(!cyclic(names, s.precedes.map(e => (e.first, e.`then`))), "precedes", "the precedence has a cycle") ++
        ensure(s.workers >= 1, "workers", "there is at least one worker") ++
        ensure(names.size == s.jobs.size, "jobs", "two jobs have one name")
    case g: GridPaths =>
      def in(c: Cell) = c.row >= 0 && c.row < g.rows && c.col >= 0 && c.col < g.cols
      ensure(g.rows > 0 && g.cols > 0, "rows", "the grid has cells") ++
        List("start" -> g.start, "goal" -> g.goal).flatMap((n, c) => ensure(in(c), n, s"$n (${c.row},${c.col}) is outside the grid")) ++
        g.blocked.zipWithIndex.flatMap((c, i) => ensure(in(c), s"blocked[$i]", s"(${c.row},${c.col}) is outside the grid")) ++
        ensure(!g.blocked.contains(g.start) && !g.blocked.contains(g.goal), "blocked", "the start or the goal is blocked")
    case s: Statements =>
      val ps = s.people.toSet
      s.says.zipWithIndex.flatMap((x, i) => ensure(ps(x.speaker), s"says[$i].speaker", s"'${x.speaker}' is not one of the people") ++
        (x.statement match
          case Statement.IsKnight(q, _) => ensure(ps(q), s"says[$i].person", s"'$q' is not one of the people")
          case Statement.ExactlyKnights(n) => ensure(n >= 0 && n <= ps.size, s"says[$i].count", s"$n of ${ps.size} people"))) ++
        ensure(ps.size == s.people.size, "people", "two people have one name") ++
        ensure(s.liars.forall(n => n >= 0 && n <= ps.size), "liars", s"${s.liars.getOrElse(0)} of ${ps.size} people")
    case l: Loan =>
      ensure(l.months > 0, "months", "the loan lasts at least a month") ++
        ensure(l.rates.headOption.exists(_.fromMonth == 1), "rates", "the first rate holds from month 1") ++
        ensure(l.rates.map(_.fromMonth) == l.rates.map(_.fromMonth).sorted, "rates", "the rates are in order of month") ++
        l.rates.zipWithIndex.flatMap((r, i) => ensure(r.annualRate >= 0 && r.annualRate < 1, s"rates[$i].annualRate", "an annual rate is a fraction (0.05 for 5%)")) ++
        l.oneOffs.zipWithIndex.flatMap((o, i) => ensure(o.month >= 1 && o.month <= l.months, s"oneOffs[$i].month", "the month is inside the loan"))
    case h: Hashing =>
      ensure(h.size > 0 && h.modulus > 0, "size", "size and modulus are positive") ++
        ensure(h.keys.size <= h.size, "keys", "more keys than slots") ++
        (h.probe match { case ProbeRule.Linear(s) => ensure(s > 0, "probe.step", "the step is positive") })
    case c: Counting =>
      ensure(c.length > 0, "length", "the length is positive") ++ ensure(c.low <= c.high, "low", "low is above high") ++
        c.constraints.zipWithIndex.flatMap {
          case (Constraint.Each(a, b), i) => ensure(a <= b, s"constraints[$i]", "min is above max")
          case _ => Nil }
    case a: Assignment =>
      val (ps, is) = (a.people.toSet, a.items.toSet)
      ensure(ps.size == a.people.size && is.size == a.items.size, "people", "two people or two items have one name") ++
        ensure(ps.size == is.size, "items", s"${ps.size} people for ${is.size} items: one each needs as many") ++
        a.facts.zipWithIndex.flatMap((f, i) =>
          ensure(ps(f.person), s"facts[$i].person", s"'${f.person}' is not one of the people") ++
          ensure(is(f.item), s"facts[$i].item", s"'${f.item}' is not one of the items"))
    case s: Subnet =>
      ensure(s.prefix >= 0 && s.prefix <= 32, "prefix", "a prefix length is 0..32")
    case m: ModPow =>
      ensure(m.modulus > 0, "modulus", "the modulus is positive") ++
        ensure(m.exponent >= 0, "exponent", "the exponent is not negative")
    case _: Beam => Nil
    case p: Projectile =>
      ensure(p.angleDegrees >= 0 && p.angleDegrees <= 90, "angleDegrees", "an angle above the horizontal is 0..90")
    case p: Program =>
      weft.graph.Prog.parse(p.source).left.toOption.toList.map(e => Issue(Inconsistent, "python", s"does not parse: $e")) ++
        ensure(raw"\banswer\s*=".r.findFirstIn(p.code).nonEmpty, "python",
          "the program never sets `answer`: append the line `answer = <the name that holds what is asked>`")
    case m: MemoryHierarchy =>
      ensure(m.levels.nonEmpty, "levels", "at least one cache level") ++ m.levels.zipWithIndex.flatMap((l, i) =>
        ensure(l.hitRate >= 0 && l.hitRate <= 1, s"levels[$i].hitRate", "a hit rate is a fraction (0.95 for 95%)") ++
          // the memory written as a level too was paid twice, and the answer said to be exact
          ensure(l.hitRate != 0, s"levels[$i]", "a level that never hits is the memory itself: remove it, " +
            "`memoryTime` holds its time"))
    case g: Genetics =>
      ensure(g.count >= 0 && g.count <= g.offspring, "count", s"${g.count} of ${g.offspring} offspring") ++
        ensure(g.phenotype.nonEmpty, "phenotype", "the phenotype names at least one gene") ++
        // Aa x Aa, "show the recessive trait" held as A dominant and a recessive: exact and wrong
        ensure(g.phenotype.map(_.gene.toLowerCase).distinct.size == g.phenotype.size, "phenotype",
          "one gene is named twice (A and a are one gene): say of each gene once whether its trait is dominant or recessive") ++
        g.phenotype.zipWithIndex.flatMap((t, i) =>
          ensure(t.gene.length == 1 && g.parent1.toLowerCase.contains(t.gene.toLowerCase), s"phenotype[$i].gene",
            s"'${t.gene}' is not a gene letter of the parents"))
    case n: Npv =>
      ensure(n.flows.nonEmpty, "flows", "at least one flow") ++ ensure(n.rate > -1 && n.rate < 10, "rate", "a rate is a fraction (0.05 for 5%)")
    case r: RealValue =>
      ensure(r.years >= 0, "years", "the years are not negative") ++ ensure(r.nominalRate > -1 && r.nominalRate < 10, "nominalRate", "a rate is a fraction (0.05 for 5%)") ++
        ensure(r.inflation > -1 && r.inflation < 10, "inflation", "a rate is a fraction (0.05 for 5%)")
    case d: Dates =>
      ensure(d.count >= 0, "count", "a period is not negative: `back` says before") ++
        ensure(d.end.isEmpty || d.wanted == DateWanted.TimeBetween, "end",
          "`end` is a second date the task states, for the time between the two; else null") ++
        ensure(d.end.nonEmpty || d.wanted != DateWanted.TimeBetween, "end", "the time between two dates needs both")
    case g: Growth =>
      ensure(g.start > 0 && g.end > 0, "start", "start and end are positive") ++ ensure(g.years > 0, "years", "the years are positive")
    case e: Eoq =>
      ensure(e.demand > 0 && e.orderCost > 0 && e.holdingCost > 0, "demand", "demand and the costs are positive")
    case b: Breakeven =>
      ensure(b.price > b.variableCost, "price", "the price is above the variable cost") ++
        ensure(b.taxRate >= 0 && b.taxRate < 1, "taxRate", "a tax rate is a fraction (0.2 for 20%)")
    case e: Elasticity =>
      ensure(e.oldPrice > 0 && e.newPrice >= 0, "oldPrice", "prices are positive") ++ ensure(e.quantity >= 0, "quantity", "a quantity is not negative")
    case s: Stats =>
      ensure(s.values.nonEmpty, "values", "at least one value")
    case e: Equilibrium =>
      ensure(e.demandSlope + e.supplySlope != 0, "demandSlope", "demand and supply are not parallel") ++
        ensure(e.demandSlope >= 0 && e.supplySlope >= 0, "demandSlope", "slopes are written positive: Q = a - bP, Q = c + dP")
    case t: Table =>
      t.rows.zipWithIndex.flatMap((r, i) => ensure(r.size == t.columns.size, s"rows[$i]", s"${r.size} cells for ${t.columns.size} columns"))
    case o: Other =>
      val names = o.facts.map(_.name).toSet
      o.links.zipWithIndex.flatMap((l, i) => ensure(names(l.from) && names(l.to), s"links[$i]", s"${l.from} -> ${l.to}: a fact is not stated"))
