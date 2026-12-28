package weft.graph.loop

/** THE EXACT SOLVER of a model's class (specs/loop.md §5): for a class that has one, the hypothesis is the solver's one
 * result, and the model only chose the class and filled the fields. A solver is code, not a model: its answer is
 * PROVED by running, and its facts are the evidence the analysis reads. A class with no solver (`table`, `other`) says so.
 *
 * Conventions the solver fixes are written in its facts, so a wrong reading of the prose is visible. */
final case class Solution(answer: Val, facts: List[String])

object Solve:
  /** the end of a refusal that is a result: the task was solved, and more than one answer fits it */
  val undecided = "what is stated does not decide"
  /** more than one answer fits. It is the task's own doing only when nothing it states was left out of the model: "one
   * of them lies" was, and a puzzle with one answer was said to have none */
  private def open(fits: String, p: Problem): Either[String, Solution] = p.unused match
    case Nil => left(s"$fits: $undecided")
    case out => left(s"$fits, but this was left out of the model: ${out.map(_.text).mkString("; ")}")

  private def left(why: String): Either[String, Solution] = Left(why)

  /** the solver's answer in the type the question asks for (a number as a fraction, a percent, a decimal, an integer) */
  def coerce(ty: Ty, v: Val): Either[String, Val] = (ty, v.number) match
    case (Ty.Frac, Some(r)) => Right(Val.VFrac(r))
    case (Ty.Pct, Some(r)) => Right(Val.VPct(r))
    case (Ty.Dec, Some(r)) => Right(Val.VDec(r))
    case (Ty.Int, Some(r)) if r.d == 1 => Right(Val.VInt(r.n))
    case (Ty.Int, Some(r)) => Left(s"the answer ${v.show} is not a whole number")
    case (Ty.Text, _) => Right(Val.VText(v.show))
    case (t, _) if Val.tyOf(v) == t => Right(v)
    // an address asked as a block: the solver knows which address the question names (a broadcast), its type wins
    // (loop39q subnet-L2/L3: "Cidr" asked, so the exact answer was refused and a model's guess taken)
    case (Ty.Cidr, _) if v.isInstanceOf[Val.VIp] => Right(v)
    case (t, _) => Left(s"the answer ${v.show} is not ${t.name}")

  /** a solver that cannot compute (an empty model, a number out of range) refuses; it never throws */
  private def safely(p: Problem): Either[String, Solution] =
    try solve(p) catch case e: RuntimeException => Left(s"the model has no answer: ${e.getClass.getSimpleName}: ${e.getMessage}")

  def apply(p: Problem): Either[String, Solution] = safely(p).flatMap(sol => p.ask.kind match
    case AskKind.Typed(ty) => coerce(ty, sol.answer).map(a => sol.copy(answer = a))
    // a figure in percent is one already (`pct`); a chance is a fraction; any other number is no percent
    case AskKind.Quantity(u, _) if isPercent(u) => (sol.answer, p) match
      case (_: Val.VPct, _) => Right(sol)
      case (v, _: Genetics) => coerce(Ty.Pct, v).map(a => sol.copy(answer = a))
      case (v, _) => Left(s"the answer ${v.show} is no percent")
    case _ => Right(sol))

  private[loop] def isPercent(unit: String): Boolean = Set("%", "percent", "per cent", "percents")(unit.trim.toLowerCase)

  private def solve(p: Problem): Either[String, Solution] = p match
    case h: Hashing => hashing(h)
    case c: Counting => counting(c)
    case s: Statements => statements(s)
    case g: GridPaths => grid(g)
    case s: Scheduling => scheduling(s)
    case l: Loan => loan(l)
    case r: Reaction => reaction(r)
    case c: Circuit => circuit(c)
    case a: Assignment => assignment(a)
    case s: Subnet => subnet(s)
    case m: ModPow => modpow(m)
    case b: Beam => beam(b)
    case p: Projectile => projectile(p)
    case m: MemoryHierarchy => memory(m)
    case g: Genetics => genetics(g)
    case n: Npv => npv(n)
    case r: RealValue => realValue(r)
    case g: Growth => growth(g)
    case d: Dates => dates(d)
    case e: Eoq => eoq(e)
    case b: Breakeven => breakeven(b)
    case e: Elasticity => elasticity(e)
    case s: Stats => stats(s)
    case e: Equilibrium => equilibrium(e)
    case p: Program => program(p)
    case t: Table => table(t)
    case other => left(s"no exact solver for the class '${other.classId}'")

  // ---- hashing ------------------------------------------------------------------------------------------------------

  private def hashing(h: Hashing): Either[String, Solution] =
    val step = h.probe match { case ProbeRule.Linear(s) => s }
    val table = Array.fill[Option[Int]](h.size)(None)
    var facts = List.empty[String]
    var last = -1
    for k <- h.keys do
      var slot = Math.floorMod(k, h.modulus) % h.size
      var probes = 0
      while table(slot).nonEmpty && probes < h.size do { slot = (slot + step) % h.size; probes += 1 }
      if table(slot).nonEmpty then return left(s"the table is full at key $k")
      table(slot) = Some(k); last = slot
      facts :+= s"key $k -> slot $slot after $probes probe(s)"
    val asked = raw"\d+".r.findAllIn(h.ask.what).map(_.toInt).find(h.keys.contains)
    val slotOf = h.keys.zip(facts).toMap
    val key = asked.getOrElse(h.keys.last)
    // the key's own fact holds both numbers: its slot and its probes; the question says which
    val probes = raw"(?i)\b(probes|collisions)\b".r.findFirstIn(h.ask.what).isDefined
    val about = (if probes then raw"after (\d+)" else raw"slot (\d+)").r
    val chosen = about.findFirstMatchIn(slotOf(key)).get.group(1).toInt
    Right(Solution(Val.int(chosen), facts :+ "table: " + table.map(_.fold("_")(_.toString)).mkString(" ") +
      s"; the answer is the ${if probes then "number of probes" else "slot"} of the " +
      (if asked.isEmpty then "last key inserted" else s"key $key")))

  // ---- counting -----------------------------------------------------------------------------------------------------

  private def counting(c: Counting): Either[String, Solution] =
    val width = (c.high - c.low + 1).toDouble
    if width <= 0 then return left("the range is empty")
    if Math.pow(width, c.length) > 2e8 then return left("too many sequences to enumerate")
    val sum = c.constraints.collectFirst { case Constraint.SumIs(t) => t }
    val noEq = c.constraints.contains(Constraint.NoEqualNeighbours)
    val inc = c.constraints.collectFirst { case Constraint.Increasing(s) => s }
    val ranges = c.constraints.collect { case Constraint.Each(a, b) => (a, b) }
    def ok(v: Int) = v >= c.low && v <= c.high && ranges.forall((a, b) => v >= a && v <= b)
    def go(i: Int, prev: Int, total: Int): Long =
      if i == c.length then (if sum.forall(_ == total) then 1L else 0L)
      else (c.low to c.high).iterator.filter(ok).filter(v =>
        (i == 0 || !noEq || v != prev) && (i == 0 || inc.forall(strict => if strict then v > prev else v >= prev)) &&
          sum.forall(t => total + v <= t || c.low < 0)).map(v => go(i + 1, v, total + v)).sum
    Right(Solution(Val.int(go(0, 0, 0)), List(s"sequences of length ${c.length} over ${c.low}..${c.high}, enumerated")))

  // ---- statements (knights and knaves) ------------------------------------------------------------------------------

  private def statements(s: Statements): Either[String, Solution] =
    val n = s.people.size
    if n > 20 then return left("too many people")
    val idx = s.people.zipWithIndex.toMap
    val sols = (0 until (1 << n)).filter(mask => s.liars.forall(_ == n - Integer.bitCount(mask))).filter { mask =>
      def knight(p: String) = (mask >> idx(p) & 1) == 1
      val count = Integer.bitCount(mask)
      s.says.forall { x =>
        val truth = x.statement match
          case Statement.IsKnight(p, k) => knight(p) == k
          case Statement.ExactlyKnights(c) => count == c
        knight(x.speaker) == truth }
    }.toList
    sols match
      case List(m) =>
        val knights = s.people.filter(p => (m >> idx(p) & 1) == 1); val knaves = s.people.filterNot(knights.contains)
        val low = s.ask.what.toLowerCase
        // the first of the two kinds the question names, by any of its words; one it does not name is not guessed
        val liar = raw"\b(knaves?|liars?|lies|lie|lying|lied|dishonest)\b".r.findFirstMatchIn(low).map(_.start)
        val honest = raw"\b(knights?|truth\w*|honest)\b".r.findFirstMatchIn(low).map(_.start)
        if liar.isEmpty && honest.isEmpty then
          return left(s"cannot tell which of the two kinds '${s.ask.what}' asks for; " +
            s"knights ${knights.mkString(",")}; knaves ${knaves.mkString(",")}")
        val asksKnaves = liar.exists(l => honest.forall(l < _))
        val chosen = if asksKnaves then knaves else knights
        val counted = s.ask.kind == AskKind.Count || s.ask.kind == AskKind.Typed(Ty.Int)
        val answer = s.ask.kind match
          case AskKind.Count | AskKind.Typed(Ty.Int) => Val.int(chosen.size)
          case _ => Val.names(chosen)
        Right(Solution(answer, List(s"exactly one assignment fits every statement: knights ${knights.mkString(",")}; knaves ${knaves.mkString(",")}",
          s"the question asks for the ${if asksKnaves then "knaves" else "knights"}${if counted then ", counted" else ""}")))
      case Nil => left("no assignment fits the statements: the model contradicts itself")
      case more => open(s"${more.size} assignments fit the statements", s)

  // ---- grid paths ---------------------------------------------------------------------------------------------------

  private def grid(g: GridPaths): Either[String, Solution] =
    val blocked = g.blocked.toSet
    val maxTurns = g.rule match { case PathRule.MaxTurns(t) => t; case PathRule.Free => Int.MaxValue }
    // moves: right or down; a turn is a change of direction
    def go(r: Int, c: Int, dir: Int, turns: Int): Long =
      if r >= g.rows || c >= g.cols || blocked(Cell(r, c)) || turns > maxTurns then 0L
      else if r == g.goal.row && c == g.goal.col then 1L
      else go(r, c + 1, 0, turns + (if dir == 1 then 1 else 0)) + go(r + 1, c, 1, turns + (if dir == 0 then 1 else 0))
    Right(Solution(Val.int(go(g.start.row, g.start.col, -1, 0)),
      List("paths move right or down; a turn is a change of direction; the first move is not a turn")))

  // ---- scheduling ---------------------------------------------------------------------------------------------------

  private def scheduling(s: Scheduling): Either[String, Solution] =
    val n = s.jobs.size
    if n > 9 then return left("too many jobs for the exact search")
    val idx = s.jobs.map(_.name).zipWithIndex.toMap
    val dur = s.jobs.map(j => j.hours.quantity.value.toBigDecimal / 3600).toArray   // seconds -> hours
    val preds = Array.fill(n)(List.empty[Int])
    s.precedes.foreach(e => preds(idx(e.`then`)) ::= idx(e.first))
    var best: BigDecimal = null
    // list scheduling in every priority order reaches an optimal schedule
    def run(order: List[Int]): BigDecimal =
      val finish = Array.fill[BigDecimal](n)(null)
      val free = Array.fill[BigDecimal](s.workers)(BigDecimal(0))
      var pending = order
      while pending.nonEmpty do
        val j = pending.find(j => preds(j).forall(finish(_) != null)).get
        pending = pending.filterNot(_ == j)
        val ready = preds(j).map(finish(_)).foldLeft(BigDecimal(0))(_ max _)
        val w = free.indices.minBy(i => free(i))
        val start = free(w) max ready
        finish(j) = start + dur(j); free(w) = finish(j)
      finish.max
    (0 until n).toList.permutations.foreach { o =>
      val m = run(o); if best == null || m < best then best = m }
    Right(Solution(Val.dec(best), List(s"makespan in hours on ${s.workers} identical worker(s), best over every priority order")))

  // ---- loan ---------------------------------------------------------------------------------------------------------

  private def loan(l: Loan): Either[String, Solution] =
    // this solver gives a balance, or the equal monthly payment that ends the loan: a question about anything else (a
    // net present value, a real value) is another class
    val low = l.ask.what.toLowerCase
    val balance = raw"\b(balance|owe|owed|outstanding|remaining|debt|left)\b".r.findFirstIn(low).nonEmpty
    if !balance && raw"\b(payments?|instal?lments?|pay)\b".r.findFirstIn(low).nonEmpty then return payment(l)
    if !balance then
      return left(s"the question '${l.ask.what}' is not the balance of a loan: this class does not answer it")
    var bal = l.principal.quantity.value.toBigDecimal
    val pay = l.monthlyPayment.quantity.value.toBigDecimal
    var facts = List(s"interest each month = balance * annualRate / 12, then the payment; a one-off is taken before the payment unless it is after the regular one")
    for m <- 1 to l.months do
      val rate = BigDecimal(l.rates.filter(_.fromMonth <= m).lastOption.map(_.annualRate).getOrElse(0.0))
      bal = bal + bal * rate / 12
      l.oneOffs.filter(o => o.month == m && !o.afterRegular).foreach(o => bal -= o.amount.quantity.value.toBigDecimal)
      bal -= pay
      l.oneOffs.filter(o => o.month == m && o.afterRegular).foreach(o => bal -= o.amount.quantity.value.toBigDecimal)
    Right(Solution(Val.dec(bal.setScale(2, BigDecimal.RoundingMode.HALF_UP)), facts))

  /** the equal payment at the end of each month that pays a loan off in its months: P r / (1 - (1 + r)^-n) */
  private def payment(l: Loan): Either[String, Solution] =
    if l.monthlyPayment.quantity.value.toBigDecimal != 0 then left("the monthly payment is asked and given at once")
    else if l.rates.map(_.annualRate).distinct.size != 1 || l.oneOffs.nonEmpty then
      left("an equal monthly payment is computed for one rate and no extra payments")
    else
      val sum = l.principal.quantity.value.toBigDecimal
      val rate = BigDecimal(l.rates.head.annualRate) / 12
      val each =
        if rate == 0 then sum / l.months
        else { val grown = (1 + rate).pow(l.months); sum * rate * grown / (grown - 1) }
      def cents(x: BigDecimal) = x.setScale(2, BigDecimal.RoundingMode.HALF_UP)
      Right(Solution(Val.dec(cents(each)), List(s"equal payments at the end of each of ${l.months} months, interest " +
        s"each month = balance * annualRate / 12: ${cents(each)} a month, ${cents(each * l.months)} in all, " +
        s"${cents(each * l.months - sum)} of it interest")))

  // ---- reaction (limiting reagent) ----------------------------------------------------------------------------------

  private def reaction(r: Reaction): Either[String, Solution] =
    val bySpecies = r.species.map(s => s.name -> s).toMap
    val moles = r.reagents.map { g =>
      val sp = bySpecies.get(g.species)
      sp match
        case None => return left(s"'${g.species}' is not a species")
        case Some(s) =>
          val v = g.amount.quantity.value.toBigDecimal * BigDecimal(g.purity)
          val mol = if g.amount.dim == okay.calc.Dim.amount then v else v / s.molarMass.quantity.value.toBigDecimal
          (g.species, mol, s.coefficient)
    }
    if moles.isEmpty then return left("no reagent")
    val extents = moles.map((n, m, c) => (n, m / c))
    val (limiting, extent) = extents.minBy(_._2)
    val prod = r.species.filter(_.side == Side.Product).headOption.getOrElse(return left("no product"))
    val low = r.ask.what.toLowerCase
    // what the answer is in: grams or moles, or another unit of a mass or an amount; nothing else is computed here.
    // "How many atoms are in 12 g of carbon?", a count, was answered 12, its grams, and said to be solved
    val (inMol, unit) = r.ask.kind match
      case _ if raw"\b(?:molecule|atom|particle|ion|electron)s?\b".r.findFirstIn(low).nonEmpty =>
        return left("molecules or atoms are not counted here, only grams and moles")
      case _ if low.contains("limiting") => (false, BigDecimal(1))
      case AskKind.Quantity(u, _) => Q.parse(s"1 $u") match
        case Some(q) if q.dim == okay.calc.Dim.amount => (true, si(q))
        case Some(q) if q.dim == okay.calc.Dim.mass => (false, si(q) * 1000)
        case _ => return left(s"a reaction is solved in grams or moles, not in $u")
      case _ if raw"\bmol(?:e|es|s)?\b".r.findFirstIn(low).nonEmpty => (true, BigDecimal(1))
      case AskKind.Count | AskKind.Index(_) if raw"\b(?:g|grams?|mass|weight|weigh)\b".r.findFirstIn(low).isEmpty =>
        return left("a reaction is solved in grams or moles, not as a count")
      case _ => (false, BigDecimal(1))
    def show(mol: BigDecimal, sp: Species) =
      val out = if inMol then mol else mol * sp.molarMass.quantity.value.toBigDecimal * 1000   // kg/mol -> g
      Val.dec((out / unit).setScale(6, BigDecimal.RoundingMode.HALF_UP))
    val facts = extents.map((n, e) => s"$n would allow extent $e mol")
    val asked = r.species.find(sp => raw"\b${java.util.regex.Pattern.quote(sp.name)}\b".r.findFirstIn(r.ask.what).nonEmpty)
    if low.contains("limiting") then Right(Solution(Val.names(List(limiting)), facts))
    else if low.contains("left") || low.contains("excess") || low.contains("remain") then
      // what is left of the reagents that did not run out (the one the question names, else the first of them)
      val rest = moles.filter(_._1 != limiting).map((n, m, c) => (n, m - extent * c))
      val pick = asked.flatMap(a => rest.find(_._1 == a.name)).orElse(rest.headOption)
      pick match
        case Some((n, m)) => Right(Solution(show(m, bySpecies(n)), facts :+ s"limiting: $limiting; left over of $n"))
        case None => left("nothing is left over: one reagent only")
    else
      val target = asked.getOrElse(prod)
      val mol = target.side match
        case Side.Product => extent * target.coefficient * BigDecimal(r.yieldFraction.getOrElse(1.0))
        case Side.Reactant => extent * target.coefficient   // consumed
      Right(Solution(show(mol, target), facts :+ s"limiting: $limiting; ${target.name} " +
        s"(${if target.side == Side.Product then "formed" else "consumed"}, yield ${r.yieldFraction.getOrElse(1.0)})"))

  // ---- circuit (modified nodal analysis) ----------------------------------------------------------------------------

  /** the part a question names by its value ("through the 200 ohm resistor"), when only one part has it */
  private def valued(parts: List[Part], what: String): Option[Part] =
    raw"(?i)\d+(?:\.\d+)?\s*(?:k|M)?\s*(?:ohms?|Ω)".r.findAllIn(what).toList.distinct match
      case List(said) => Q.parse(said).flatMap(v => parts.filter(p => p.value.dim == v.dim &&
        p.value.quantity.value == v.quantity.value) match { case List(p) => Some(p); case _ => None })
      case _ => None

  /** every node voltage, resistor current and power, the source current; the question's own words pick the quantity
   * ("total current", "power in R5", "voltage at B", "current through R2", "equivalent resistance") */
  private def circuit(c: Circuit): Either[String, Solution] =
    val srcs = c.parts.filter(_.kind == PartKind.Source)
    val res = c.parts.filter(_.kind == PartKind.Resistor)
    if srcs.isEmpty then return Left("the circuit has no source")
    val nodes = c.parts.flatMap(p => List(p.between.a, p.between.b)).distinct.filterNot(_ == c.ground)
    val ni = nodes.zipWithIndex.toMap
    val n = nodes.size + srcs.size
    val a = Array.fill(n, n)(0.0); val b = Array.fill(n)(0.0)
    def v(p: Part) = p.value.quantity.value.toBigDecimal.toDouble
    res.foreach { r =>
      val g = 1.0 / v(r)
      List((r.between.a, r.between.b), (r.between.b, r.between.a)).foreach { (x, y) =>
        ni.get(x).foreach { i => a(i)(i) += g; ni.get(y).foreach(j => a(i)(j) -= g) } } }
    srcs.zipWithIndex.foreach { (s, k) =>
      val row = nodes.size + k
      ni.get(s.between.a).foreach { i => a(i)(row) += 1; a(row)(i) += 1 }    // current enters the source at its + end
      ni.get(s.between.b).foreach { j => a(j)(row) -= 1; a(row)(j) -= 1 }
      b(row) = v(s) }
    // Gauss elimination with partial pivoting
    for col <- 0 until n do
      val piv = (col until n).maxBy(r => Math.abs(a(r)(col)))
      if Math.abs(a(piv)(col)) < 1e-12 then return Left("the circuit equations are singular: a floating part or a loop of sources")
      val t = a(col); a(col) = a(piv); a(piv) = t
      val tb = b(col); b(col) = b(piv); b(piv) = tb
      for r <- col + 1 until n do
        val f = a(r)(col) / a(col)(col)
        for k <- col until n do a(r)(k) -= f * a(col)(k)
        b(r) -= f * b(col)
    val x = new Array[Double](n)
    for r <- (n - 1) to 0 by -1 do x(r) = (b(r) - (r + 1 until n).map(k => a(r)(k) * x(k)).sum) / a(r)(r)
    def volt(name: String): Double = ni.get(name).fold(0.0)(x(_))
    val drawn = -srcs.zipWithIndex.map((_, k) => x(nodes.size + k)).sum
    val facts = nodes.map(nm => s"V($nm) = ${volt(nm)} V") ++
      res.map(r => f"${r.name}: ${(volt(r.between.a) - volt(r.between.b)) / v(r)}%.6g A, ${Math.pow(volt(r.between.a) - volt(r.between.b), 2) / v(r)}%.6g W") ++
      List(s"current drawn from the source(s) = $drawn A")
    val what = c.ask.what
    val low = what.toLowerCase
    val part = res.find(r => raw"\b${java.util.regex.Pattern.quote(r.name)}\b".r.findFirstIn(what).nonEmpty)
      // "drawn from the source, with the 40 ohm one removed" asks of the source
      .orElse(Option.unless(List("total", "source", "drawn").exists(low.contains))(what).flatMap(valued(res, _)))
    val node = nodes.find(nm => raw"(?i)(node|at|of)\s+${java.util.regex.Pattern.quote(nm)}\b".r.findFirstIn(what).nonEmpty)
    // "what current flows?" names no part, and needs none where every resistor carries the same: one of them, or all in
    // a row. Where the currents differ it stays unanswered
    def through(r: Part) = Math.abs(volt(r.between.a) - volt(r.between.b)) / v(r)
    val alike = res.headOption.map(through).filter(i => res.forall(r => Math.abs(through(r) - i) <= 1e-9 * i) &&
      Math.abs(Math.abs(drawn) - i) <= 1e-9 * i)
    val answer: Option[Double] =
      if low.contains("equivalent") || (low.contains("resistance") && part.isEmpty) then Some(srcs.map(v).sum / drawn)
      else if low.contains("power") then part.map(r => Math.pow(volt(r.between.a) - volt(r.between.b), 2) / v(r))
        .orElse(Option.when(low.contains("total") || low.contains("source"))(srcs.map(v).sum * drawn))
      else if low.contains("current") then part.map(r => Math.abs(volt(r.between.a) - volt(r.between.b)) / v(r))
        .orElse(Option.when(low.contains("total") || low.contains("source") || low.contains("drawn"))(drawn))
        .orElse(alike.filter(_ => node.isEmpty))
      else if low.contains("voltage") || low.contains("potential") then node.map(volt)
        .orElse(part.map(r => Math.abs(volt(r.between.a) - volt(r.between.b))))
      else None
    answer match
      case Some(d) => Right(Solution(num(BigDecimal(d), c.ask), facts))
      case None => Left("cannot tell which quantity '" + what + "' asks; computed: " + facts.mkString("; "))

  // ---- assignment (one to one, facts "X is / is not the Y") ---------------------------------------------------------

  /** every one-to-one assignment the facts allow; the question names a person (their item is asked) or an item (who
   * holds it); the answer is proved when it is the same in every assignment that fits */
  private def assignment(a: Assignment): Either[String, Solution] =
    val n = a.people.size
    if n != a.items.size then return left(s"${n} people for ${a.items.size} items: not one to one")
    if n > 9 then return left("too many people for the exact search")
    val pi = a.people.zipWithIndex.toMap; val ii = a.items.zipWithIndex.toMap
    val fits = a.items.indices.toList.permutations.map(_.toArray).filter { perm =>   // perm(person) = item
      a.facts.forall(f => (perm(pi(f.person)) == ii(f.item)) == f.holds) }.toList
    def named(xs: List[String]) =
      xs.filter(x => raw"(?i)\b${java.util.regex.Pattern.quote(x)}\b".r.findFirstIn(a.ask.what).nonEmpty)
    val asked: Either[String, Array[Int] => String] = (named(a.people), named(a.items)) match
      case (List(p), _) => Right(perm => a.items(perm(pi(p))))
      case (Nil, List(x)) => Right(perm => a.people(perm.indexOf(ii(x))))
      case _ => Left(s"cannot tell whom or what '${a.ask.what}' asks about")
    asked.flatMap { pick =>
      fits.map(pick).distinct match
        case List(v) => Right(Solution(Val.names(List(v)), List(s"${fits.size} assignment(s) fit every fact; " +
          s"each gives $v")))
        case Nil => left("no assignment fits the facts: the model contradicts itself")
        case vs => open(s"the facts allow ${vs.mkString(", ")}", a)
    }

  // ---- IPv4 subnet --------------------------------------------------------------------------------------------------

  /** how many hosts there are: the prefix alone says it */
  private[loop] def sizeOnly(s: Subnet): Boolean =
    val low = s.ask.what.toLowerCase
    s.ask.kind == AskKind.Count || low.contains("how many") || low.contains("number of")

  private def subnet(s: Subnet): Either[String, Solution] =
    if s.prefix < 0 || s.prefix > 32 then return left(s"/${s.prefix} is not a prefix length")
    val mask = Ip4.mask(s.prefix)
    val network = s.address.bits & mask; val broadcast = network | (~mask & 0xFFFFFFFFL)
    val hosts = if s.prefix >= 31 then (1L << (32 - s.prefix)) else (1L << (32 - s.prefix)) - 2
    val facts = List(s"mask ${Ip4.show(mask)}, network ${Ip4.show(network)}, broadcast ${Ip4.show(broadcast)}, " +
      s"$hosts usable host(s)")
    val low = s.ask.what.toLowerCase
    // no address asked for: none is told, the one held may be no one's (`Validate`, a task of a prefix alone)
    if sizeOnly(s) then return Right(Solution(Val.int(hosts), List(s"mask ${Ip4.show(mask)}, $hosts usable host(s)")))
    val answer: Option[Val] =
      if low.contains("broadcast") then Some(Val.VIp(broadcast))
      else if low.contains("mask") then Some(Val.VIp(mask))
      else if low.contains("first") then Some(Val.VIp(network + 1))
      else if low.contains("last") then Some(Val.VIp(broadcast - 1))
      else if low.contains("network") || low.contains("subnet address") then Some(Val.VIp(network))
      else None
    answer.map(v => Right(Solution(v, facts))).getOrElse(left(s"cannot tell what '${s.ask.what}' asks; ${facts.head}"))

  // ---- a power modulo a number --------------------------------------------------------------------------------------

  private def modpow(m: ModPow): Either[String, Solution] =
    if m.modulus <= 0 then left("the modulus is not positive")
    else if m.exponent < 0 then left("a negative exponent")
    else Right(Solution(Val.VInt(m.base.modPow(m.exponent, m.modulus)),
      List(s"${m.base}^${m.exponent} mod ${m.modulus} by square-and-multiply")))

  // ---- the unit the question asks -----------------------------------------------------------------------------------

  /** a value in SI given in the unit the question asks (a quantity with a unit okay-calc knows): 0.0065 A asked in mA
   * is 6.5 — the hard set's circuits asked in A, V, W, so this did not show there; resistors-L1..L3 ask in mA */
  private def inAsk(si: BigDecimal, ask: Ask): BigDecimal = ask.kind match
    case AskKind.Quantity(u, _) =>
      Q.parse("1 " + u).map(_.quantity.value.toBigDecimal).filter(_ != 0).fold(si)(si / _)
    case _ => si
  private def si(q: Q): BigDecimal = q.quantity.value.toBigDecimal
  private def num(v: BigDecimal, ask: Ask): Val = Val.dec(inAsk(v, ask).round(new java.math.MathContext(9)))

  // ---- a table: totals by group, the largest group, a slice ---------------------------------------------------------

  /** The questions a table answers, read by the columns and values the question names: an aggregate (sum, mean, count, max, min)
   * of a numeric column, over the rows a slice picks (`product C`); the group (a text column) with the largest or smallest total;
   * the aggregate within that group (`the total of C in the region with the largest total`). A tie for the largest is refused. */
  private def table(t: Table): Either[String, Solution] =
    val low = t.ask.what.toLowerCase
    def word(w: String) = weft.graph.Around.word(java.util.regex.Pattern.quote(w.toLowerCase)).in(low)
    val cols = t.columns.zipWithIndex
    val numeric = cols.filter(_._1.numeric)
    val measure = numeric.find(c => word(c._1.name)).orElse(numeric.headOption)
      .getOrElse(return left("the table has no numeric column to compute with"))
    val texts = cols.filter(c => !c._1.numeric)
    def cell(r: List[Val], i: Int): String = r(i) match { case Val.VText(x) => x; case v => v.show }
    if t.rows.exists(_.size != t.columns.size) then return left("a row has not one cell per column")
    // a slice: a text column's name followed by one of its values ("product C")
    val named = texts.flatMap { (c, i) =>
      t.rows.map(cell(_, i)).distinct.filter(v => weft.graph.Around.word(
          Vector(c.name, v).map(x => java.util.regex.Pattern.quote(x.toLowerCase)).mkString(raw"\s+")).in(low))
        .map(v => i -> v) }
    // or the value alone, in its own letters ("the total of C"): it was passed over, and the total was of all rows
    val alone = texts.filterNot(c => named.exists(_._1 == c._2)).flatMap { (_, i) =>
      t.rows.map(cell(_, i)).distinct.filter(v => v.nonEmpty && !t.ask.what.startsWith(v + " ") &&
        weft.graph.Around.word(java.util.regex.Pattern.quote(v)).in(t.ask.what)).map(v => i -> v) }
    val filters = named ++ alone
    if filters.map(_._1).distinct.size != filters.size then return left("the question names two values of one column")
    // a condition no slice holds: an answer over all the rows would be another question's
    raw"\b(over|above|below|under|than|at least|at most|between|except|excluding|without|single|not)\b".r
      .findFirstIn(low).foreach(w => return left(s"the question has a condition ('$w') a slice of rows cannot tell"))
    val rowsFiltered = t.rows.filter(r => filters.forall((i, v) => cell(r, i) == v))
    val free = texts.filterNot(c => filters.exists(_._1 == c._2))
    // "In which city": the one column of names, whatever the table's own language calls it
    val groupCol = free.find(c => word(c._1.name)).orElse(Option.when(free.size == 1 && (word("which") || word("who") ||
      word("where")))(free.head))
    def value(r: List[Val]): BigDecimal = r(measure._2).number.map(_.toBigDecimal).getOrElse(BigDecimal(0))
    val facts = scala.collection.mutable.ListBuffer(s"the measure is '${measure._1.name}'") ++= filters.map((i, v) => s"slice: ${t.columns(i).name} = $v")
    val ranking = raw"\b(largest|biggest|highest|most|greatest|maximum|max|smallest|lowest|least|minimum|min|fewest)\b".r.findFirstIn(low)
    val wantsSmall = ranking.exists(w => Set("smallest", "lowest", "least", "minimum", "min", "fewest")(w))
    def topGroup(rows: List[List[Val]], gi: Int): Either[String, String] =
      val average = low.contains("average") || word("mean")
      if low.contains("how many") || word("count") || low.contains("number of") || low.contains("often") then
        return Left("groups are ranked by a total or an average, not by a count")
      val sums = rows.groupBy(cell(_, gi)).view.mapValues(rs =>
        if average then rs.map(value).sum / rs.size else rs.map(value).sum).toList
      if sums.isEmpty then return Left("no rows")
      val best = if wantsSmall then sums.minBy(_._2)._2 else sums.maxBy(_._2)._2
      sums.filter(_._2 == best) match
        case List((g, _)) => facts += s"totals by ${t.columns(gi).name}: ${sums.sortBy(_._1).map((g, v) => s"$g $v").mkString(", ")}"; Right(g)
        case ties => Left(s"${ties.map(_._1).mkString(", ")} tie for the ${if wantsSmall then "smallest" else "largest"} total")
    val aggregate = (rows: List[List[Val]]) =>
      val xs = rows.map(value)
      if low.contains("how many") || word("count") || word("number of") && !word("total") then Some(BigDecimal(rows.size))
      else if low.contains("average") || word("mean") then (if xs.isEmpty then None else Some(xs.sum / xs.size))
      else if (word("largest") || word("highest") || word("maximum") || word("max")) && groupCol.isEmpty then xs.maxOption
      else if (word("smallest") || word("lowest") || word("minimum") || word("min")) && groupCol.isEmpty then xs.minOption
      else if word("total") || word("sum") || word("add") || word("altogether") then Some(xs.sum)
      else None
    groupCol match
      case Some((gc, gi)) if ranking.isDefined && (low.contains("with the") ||
          raw"\b(in|within|for|of|from|inside) (the|that) ${java.util.regex.Pattern.quote(gc.name.toLowerCase)}\b".r
            .findFirstIn(low).isDefined) =>
        // the aggregate inside the group that has the largest (or smallest) total, the slice not counted in the ranking
        topGroup(t.rows, gi).flatMap { g =>
          facts += s"the $gc with the ${if wantsSmall then "smallest" else "largest"} total is $g"
          aggregate(rowsFiltered.filter(r => cell(r, gi) == g)).toRight("nothing to aggregate").map(v => Solution(Val.dec(v), facts.toList)) }
      case Some((_, gi)) if word("which") || word("who") || word("what") && ranking.isDefined =>
        topGroup(rowsFiltered, gi).map(g => Solution(Val.VText(g), facts.toList))
      case _ =>
        aggregate(rowsFiltered).toRight(s"cannot tell what '${t.ask.what}' asks of the table").map(v => Solution(Val.dec(v), facts.toList))

  // ---- closed forms of business, economics and statistics ---------------------------------------------------------------

  private def dnum(d: Double, ask: Ask): Val = Val.dec(BigDecimal(d).round(new java.math.MathContext(9)))
  /** a figure in percent (7.0 for 7%): as the number when the answer is asked as a number, as a percent value (0.07) when asked as `Pct` */
  private def pct(d: Double, ask: Ask, why: String*): Either[String, Solution] =
    if d.isNaN || d.isInfinite then left("the formula has no value for these numbers")
    else ask.kind match
      case AskKind.Typed(Ty.Pct) | AskKind.Quantity(Percent(), _) => Right(Solution(Val.VPct(okay.calc.Rational.of(BigDecimal(d / 100).round(new java.math.MathContext(9)))), why.toList))
      case _ => Right(Solution(dnum(d, ask), why.toList))
  private object Percent { def unapply(unit: String): Boolean = isPercent(unit) }
  private def percent(ask: Ask): Boolean = has(ask, "percent", "%") || (ask.kind match
    case AskKind.Typed(Ty.Pct) | AskKind.Quantity(Percent(), _) => true
    case _ => false)
  /** "purchasing-power" is "purchasing power" */
  private def has(ask: Ask, words: String*): Boolean = words.exists(ask.what.toLowerCase.replace('-', ' ').contains)
  private def one(d: Double, ask: Ask, why: String*): Either[String, Solution] =
    if d.isNaN || d.isInfinite then left("the formula has no value for these numbers") else Right(Solution(dnum(d, ask), why.toList))

  private def npv(n: Npv): Either[String, Solution] =
    if n.rate <= -1 then return left("a discount rate of -100% or less")
    val pv = n.flows.zipWithIndex.map((f, i) => f / Math.pow(1 + n.rate, i + 1))
    val value = -n.outlay + pv.sum
    if has(n.ask, "net present", "npv") then one(value, n.ask, s"NPV = -outlay + sum of flow_t / (1 + r)^t = ${value}")
    else if has(n.ask, "present value") then one(pv.sum, n.ask, s"present value of the flows = ${pv.sum}")
    else left(s"cannot tell what '${n.ask.what}' asks of a project")

  private def realValue(r: RealValue): Either[String, Solution] =
    val nominal = r.principal * Math.pow(1 + r.nominalRate, r.years)
    val real = nominal / Math.pow(1 + r.inflation, r.years)
    val realRate = (1 + r.nominalRate) / (1 + r.inflation) - 1
    if has(r.ask, "real rate", "real interest", "real yearly", "real annual") then
      pct(realRate * 100, r.ask, s"real rate = (1 + nominal) / (1 + inflation) - 1 = $realRate")
    else if has(r.ask, "nominal") && !has(r.ask, "purchasing", "today", "real") then
      one(nominal, r.ask, s"nominal value after ${r.years} years = $nominal")
    else if has(r.ask, "purchasing power", "today's money", "worth", "adjusted") ||
      has(r.ask, "real") && has(r.ask, "value", "amount", "sum") then
      one(real, r.ask, s"nominal after ${r.years} years $nominal, deflated by (1 + inflation)^years = $real")
    else left(s"cannot tell what '${r.ask.what}' asks of a deposit")

  private def dates(d: Dates): Either[String, Solution] =
    import java.time.temporal.ChronoUnit
    import java.time.{DayOfWeek, LocalDate}
    def weekday(x: LocalDate) = x.getDayOfWeek.toString.toLowerCase.capitalize
    def rest(x: LocalDate) = x.getDayOfWeek == DayOfWeek.SATURDAY || x.getDayOfWeek == DayOfWeek.SUNDAY
    def many(n: Long, what: String) = s"$n $what${if n == 1 then "" else "s"}"
    (d.wanted, d.end) match
      case (DateWanted.TimeBetween, None) => left("the time between two dates needs both")
      case (DateWanted.TimeBetween, Some(end)) =>
        val (a, b) = if d.start.isAfter(end) then (end, d.start) else (d.start, end)
        val days = ChronoUnit.DAYS.between(a, b)
        val why = List(s"from $a to $b: ${many(days, "day")} (${days + 1} when both the first and the last day count)")
        def parts(whole: Long, unit: String, reached: LocalDate) = ChronoUnit.DAYS.between(reached, b) match
          case 0 => Val.int(whole)
          case n => Val.VText(s"${many(whole, unit)} and ${many(n, "day")}")
        Right(Solution(d.span match
          case Span.Days => Val.int(days)
          case Span.Weeks => parts(days / 7, "week", a.plusDays(days / 7 * 7))
          case Span.Months => val n = ChronoUnit.MONTHS.between(a, b); parts(n, "month", a.plusMonths(n))
          case Span.Years => val n = ChronoUnit.YEARS.between(a, b); parts(n, "year", a.plusYears(n))
          case Span.Workdays => return left("working days between two dates: the holidays are not known")
          , why))
      case (_, Some(_)) => left("two dates are held, and a date or a weekday is asked: which one is not said")
      case (wanted, None) =>
        val n = if d.back then -d.count.toLong else d.count.toLong
        val at = d.span match
          case Span.Days => d.start.plusDays(n)
          case Span.Weeks => d.start.plusWeeks(n)
          case Span.Months => d.start.plusMonths(n)
          case Span.Years => d.start.plusYears(n)
          case Span.Workdays =>
            if d.count > 10000 then return left("too many working days")
            var (x, more) = (d.start, d.count)
            while more > 0 do { x = x.plusDays(if d.back then -1 else 1); if !rest(x) then more -= 1 }
            x
        val unit = d.span.toString.toLowerCase.stripSuffix("s")
        val why = s"${d.start} ${if d.back then "minus" else "plus"} ${many(d.count, unit)} is $at, a ${weekday(at)}" +
          (if d.count > 0 && d.span != Span.Workdays then
            s" (${at.minusDays(if d.back then -1 else 1)} when the first day is counted as day one)" else "") +
          (if d.span == Span.Workdays then "; Saturdays and Sundays left out, holidays not known" else "")
        Right(Solution(if wanted == DateWanted.TheWeekday then Val.VText(weekday(at)) else Val.VDate(at), List(why)))

  private def growth(g: Growth): Either[String, Solution] =
    if g.start <= 0 || g.end <= 0 || g.years <= 0 then return left("start, end and years must be positive")
    val rate = Math.pow(g.end / g.start, 1 / g.years) - 1
    val whole = has(g.ask, "total", "overall", "absolute", "whole")
    if has(g.ask, "double", "doubl") then one(Math.log(2) / Math.log(1 + rate), g.ask, s"yearly rate $rate; years to double = ln 2 / ln(1 + rate)")
    else if has(g.ask, "increase", "difference", "absolute") && !percent(g.ask) && (whole ||
      !has(g.ask, "rate", "yearly", "annual", "per year", "a year", "each year")) then
        one(g.end - g.start, g.ask, s"end - start = ${g.end - g.start}")
    else if whole && (percent(g.ask) || has(g.ask, "growth")) then
      pct((g.end / g.start - 1) * 100, g.ask, "total growth in percent")
    else if has(g.ask, "growth rate", "cagr", "rate", "yearly", "annual", "per year", "a year", "each year") then
      pct(rate * 100, g.ask, s"CAGR = (end/start)^(1/years) - 1 = $rate (asked in percent)")
    else left(s"cannot tell what '${g.ask.what}' asks of a growth")

  private def eoq(e: Eoq): Either[String, Solution] =
    if e.demand <= 0 || e.orderCost <= 0 || e.holdingCost <= 0 then return left("demand and costs must be positive")
    val q = Math.sqrt(2 * e.demand * e.orderCost / e.holdingCost)
    val total = e.demand / q * e.orderCost + q / 2 * e.holdingCost
    // "the quantity that minimises the cost" and "the cost at that quantity" name both: the first named is asked
    val low = e.ask.what.toLowerCase
    def first(words: String*) = words.map(low.indexOf).filter(_ >= 0).minOption.getOrElse(Int.MaxValue)
    val (cost, units) = (first("cost"), first("quantity", "eoq", "units", "how many", "size"))
    if has(e.ask, "number of orders", "how many orders", "orders per", "orders a year", "orders each") then
      one(e.demand / q, e.ask, s"Q* = $q; orders a year = demand / Q*")
    else if cost < units then one(total, e.ask, s"Q* = $q; ordering + holding at Q* = $total")
    else if units < Int.MaxValue then one(q, e.ask, s"Q* = sqrt(2 D S / H) = $q")
    else left(s"cannot tell what '${e.ask.what}' asks of an order policy")

  private def breakeven(b: Breakeven): Either[String, Solution] =
    val margin = b.price - b.variableCost
    if margin <= 0 then return left("the price does not cover the variable cost")
    if b.taxRate < 0 || b.taxRate >= 1 then return left("a tax rate is a fraction below 1")
    val pretax = b.targetProfit / (1 - b.taxRate)
    val units = (b.fixedCosts + pretax) / margin
    if has(b.ask, "revenue", "sales value", "turnover") && !has(b.ask, "units", "how many") then
      one(units * b.price, b.ask, s"$units units")
    else one(units, b.ask,
      s"units = (fixed + target / (1 - tax)) / (price - variable) = ${(b.fixedCosts + pretax) / margin}")

  private def elasticity(e: Elasticity): Either[String, Solution] =
    if e.oldPrice == 0 then return left("the old price is zero")
    val dp = (e.newPrice - e.oldPrice) / e.oldPrice
    val q1 = e.quantity * (1 + e.elasticity * dp)
    val rev = (e.newPrice * q1) / (e.oldPrice * e.quantity) - 1
    val change = percent(e.ask) || has(e.ask, "change")
    if has(e.ask, "new quantity") then one(q1, e.ask, s"quantity = q0 (1 + elasticity * change of price) = $q1")
    else if has(e.ask, "revenue") && (!change || has(e.ask, "new revenue")) then
      one(e.newPrice * q1, e.ask, s"revenue = ${e.newPrice} * $q1")
    else if has(e.ask, "quantity", "demand") && !has(e.ask, "revenue") && percent(e.ask) then
      pct(e.elasticity * dp * 100, e.ask, "percent change of quantity = elasticity * percent change of price")
    else if has(e.ask, "quantity") && !has(e.ask, "revenue") && change then
      left("a change of the quantity in units or in percent: the question does not say which")
    else if has(e.ask, "revenue") && !percent(e.ask) then
      left("a change of revenue in money or in percent: the question does not say which")
    else if has(e.ask, "revenue") then pct(rev * 100, e.ask, s"quantity $q1; revenue changes by ${rev * 100} percent")
    else if has(e.ask, "quantity") then one(q1, e.ask, s"quantity = q0 (1 + elasticity * percent change of price) = $q1")
    else left(s"cannot tell what '${e.ask.what}' asks of a demand")

  private def stats(s: Stats): Either[String, Solution] =
    val xs = s.values.sorted; val n = xs.size
    if n == 0 then return left("no values")
    val mean = xs.sum / n
    val median = if n % 2 == 1 then xs(n / 2) else (xs(n / 2 - 1) + xs(n / 2)) / 2
    def variance(d: Int) = xs.map(x => (x - mean) * (x - mean)).sum / d
    val low = s.ask.what.toLowerCase
    val sample = low.contains("sample") || low.contains("n - 1") || low.contains("n-1")
    val pop = low.contains("population")
    def sd = if n < 2 && !pop then Double.NaN else Math.sqrt(variance(if pop then n else n - 1))
    if low.contains("standard deviation") then one(sd, s.ask, s"mean $mean; ${if pop then "population" else "sample"} standard deviation $sd")
    else if low.contains("variance") then one(if n < 2 && !pop then Double.NaN else variance(if pop then n else n - 1), s.ask, s"mean $mean")
    else if low.contains("median") then one(median, s.ask, s"the middle of the sorted values $median")
    else if low.contains("mean") || low.contains("average") then one(mean, s.ask, s"sum / n = $mean")
    else if low.contains("range") then one(xs.last - xs.head, s.ask, "max - min")
    else if low.contains("sum") || low.contains("total") then one(xs.sum, s.ask, "the sum")
    else if low.contains("max") then one(xs.last, s.ask, "the largest")
    else if low.contains("min") then one(xs.head, s.ask, "the smallest")
    else left(s"cannot tell what '${s.ask.what}' asks of the values")

  private def equilibrium(e: Equilibrium): Either[String, Solution] =
    // buyers pay P + tax where P is the sellers' price: a - b (P + t) = c + d P
    val denom = e.demandSlope + e.supplySlope
    if denom == 0 then return left("demand and supply are parallel")
    val sellers = (e.demandIntercept - e.demandSlope * e.tax - e.supplyIntercept) / denom
    val buyers = sellers + e.tax
    val qty = e.supplyIntercept + e.supplySlope * sellers
    val low = e.ask.what.toLowerCase
    if low.contains("tax revenue") then one(e.tax * qty, e.ask, s"tax revenue = tax * quantity $qty")
    else if low.contains("quantity") then
      one(qty, e.ask, s"sellers receive $sellers, buyers pay $buyers, quantity $qty")
    else if low.contains("price") && low.contains("buyer") && low.contains("seller") then
      left("the question names the buyers' price and the sellers': which one is asked?")
    else if low.contains("price") && (low.contains("seller") || low.contains("receive")) then one(sellers, e.ask, s"sellers receive $sellers")
    else if low.contains("price") then one(buyers, e.ask, s"buyers pay $buyers (sellers receive $sellers)")
    else if low.contains("tax") && (low.contains("revenue") || low.contains("total")) then one(e.tax * qty, e.ask, s"tax revenue = tax * quantity")
    else left(s"cannot tell what '${e.ask.what}' asks of a market")

  // ---- a beam -------------------------------------------------------------------------------------------------------

  /** simply supported, a point load P at mid-span, a rectangular section b x h: I = b h^3 / 12, the deflection at
   * mid-span P L^3 / (48 E I), the moment P L / 4, the bending stress M (h / 2) / I */
  private def beam(b: Beam): Either[String, Solution] =
    val (l, p, w, h, e) = (si(b.length), si(b.load), si(b.width), si(b.height), si(b.modulus))
    if Seq(l, w, h, e).exists(_ <= 0) then return left("a length, a side or the modulus is not positive")
    val i = w * h.pow(3) / 12
    val deflection = p * l.pow(3) / (48 * e * i); val moment = p * l / 4; val stress = moment * (h / 2) / i
    val facts = List(s"I = b h^3 / 12 = $i m^4", s"deflection at mid-span = P L^3 / (48 E I) = $deflection m",
      s"moment = P L / 4 = $moment N m", s"stress = M (h/2) / I = $stress Pa")
    val low = b.ask.what.toLowerCase
    val v =
      if low.contains("deflect") || low.contains("sag") then Some(deflection)
      else if low.contains("stress") then Some(stress)
      else if low.contains("moment") then Some(moment)
      else None
    v.map(x => Right(Solution(num(x, b.ask), facts))).getOrElse(left(s"cannot tell what '${b.ask.what}' asks"))

  // ---- a projectile -------------------------------------------------------------------------------------------------

  private def projectile(p: Projectile): Either[String, Solution] =
    val (v, h0, g) = (si(p.speed).toDouble, si(p.height).toDouble, si(p.gravity).toDouble)
    if g <= 0 || v < 0 || h0 < 0 then return left("speed, height or gravity out of range")
    val th = Math.toRadians(p.angleDegrees)
    val (vx, vy) = (v * Math.cos(th), v * Math.sin(th))
    val top = h0 + vy * vy / (2 * g)
    val flight = (vy + Math.sqrt(vy * vy + 2 * g * h0)) / g
    val range = vx * flight
    val facts = List(s"with g = ${p.gravity.text} and no air", f"vx = $vx%.6g m/s, vy = $vy%.6g m/s",
      f"highest point $top%.6g m above the ground (launch at $h0 m)", f"lands after $flight%.6g s, $range%.6g m away")
    val low = p.ask.what.toLowerCase
    val x =
      if low.contains("height") || low.contains("highest") then
        Some(if low.contains("above the launch") || low.contains("above launch") then top - h0 else top)
      else if low.contains("distance") || low.contains("range") || low.contains("how far") then Some(range)
      else if low.contains("time") || low.contains("how long") then Some(flight)
      else None
    x.map(d => Right(Solution(num(BigDecimal(d), p.ask), facts)))
      .getOrElse(left(s"cannot tell what '${p.ask.what}' asks"))

  // ---- a memory hierarchy -------------------------------------------------------------------------------------------

  /** each level's time paid whenever it is accessed, a miss goes on: AMAT = t1 + m1 (t2 + m2 (... + memory)) */
  private def memory(m: MemoryHierarchy): Either[String, Solution] =
    if m.levels.isEmpty then return left("no cache level")
    if m.levels.exists(l => l.hitRate < 0 || l.hitRate > 1) then return left("a hit rate is not a fraction")
    val amat = m.levels.foldRight(si(m.memoryTime))((l, below) => si(l.time) + BigDecimal(1 - l.hitRate) * below)
    Right(Solution(num(amat, m.ask), List(s"AMAT = t1 + miss1 (t2 + miss2 (... + memory)) = $amat s")))

  // ---- genetics -----------------------------------------------------------------------------------------------------

  /** the program run exactly (`Prog`, within its step budget): `answer` is the answer, what it printed the evidence */
  private def program(p: Program): Either[String, Solution] =
    import weft.graph.Prog as P
    def value(v: P.V): Either[String, Val] = v match
      case P.I(n) => Right(Val.VInt(n))
      case P.Q(n, d) => Right(Val.VFrac(okay.calc.Rational(n, d)))
      case P.F(x) => Right(Val.dec(BigDecimal(x)))
      case P.B(b) => Right(Val.VBool(b))
      case P.S(s) => Right(Val.VText(s))
      case P.NoneV => Left("the program's answer is None")
      case other => Right(Val.VText(other.toString))
    P.run(p.source).left.map("the program fails: " + _).flatMap(d => value(d.value).map(a =>
      Solution(a, List(s"the program ran exactly; answer = ${a.show}") ++
        Option(d.printed.trim).filter(_.nonEmpty).map(o => s"it printed: ${o.take(200)}"))))

  /** per gene the chance of the phenotype from the two parents' alleles (independent genes, complete dominance), their
   * product for one child, then a binomial over the offspring: exactly `count`, or at least */
  private def genetics(g: Genetics): Either[String, Solution] =
    def alleles(geno: String, gene: String): Option[List[Char]] =
      val xs = geno.filter(c => c.toLower == gene.head.toLower).toList
      Option.when(xs.size == 2)(xs)
    val per = g.phenotype.map { t =>
      if t.gene.length != 1 then return left(s"'${t.gene}' is not a gene's letter")
      (alleles(g.parent1, t.gene), alleles(g.parent2, t.gene)) match
        case (Some(a), Some(b)) =>
          val pairs = for x <- a; y <- b yield (x, y)
          val dom = pairs.count((x, y) => x.isUpper || y.isUpper)
          (t, BigDecimal(if t.dominant then dom else pairs.size - dom) / pairs.size)
        case _ => return left(s"a parent does not have two alleles of ${t.gene}")
    }
    if per.isEmpty then return left("no phenotype asked")
    val p = per.map(_._2).product
    if g.count < 0 || g.count > g.offspring then return left(s"${g.count} of ${g.offspring} offspring")
    def choose(n: Int, k: Int): BigDecimal = (1 to k).foldLeft(BigDecimal(1))((acc, i) => acc * (n - k + i) / i)
    def exactly(k: Int) = choose(g.offspring, k) * p.pow(k) * (1 - p).pow(g.offspring - k)
    val prob = if g.atLeast then (g.count to g.offspring).map(exactly).sum else exactly(g.count)
    Right(Solution(Val.dec(prob.round(new java.math.MathContext(12))),
      per.map((t, q) => s"${t.gene}: ${if t.dominant then "dominant" else "recessive"} with chance $q") ++
        List(s"one child: $p", s"${if g.atLeast then "at least" else "exactly"} ${g.count} of ${g.offspring}")))
