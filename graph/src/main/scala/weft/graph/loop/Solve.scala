package weft.graph.loop

/** THE EXACT SOLVER of a model's class (specs/loop.md §5): for a class that has one, the hypothesis is the solver's one
 * result, and the model only chose the class and filled the fields. A solver is code, not a model: its answer is
 * PROVED by running, and its facts are the evidence the analysis reads. A class with no solver (`table`, `other`) says so.
 *
 * Conventions the solver fixes are written in its facts, so a wrong reading of the prose is visible. */
final case class Solution(answer: Val, facts: List[String])

object Solve:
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
    case (t, _) => Left(s"the answer ${v.show} is not ${t.name}")

  def apply(p: Problem): Either[String, Solution] = solve(p).flatMap(sol => p.ask.kind match
    case AskKind.Typed(ty) => coerce(ty, sol.answer).map(a => sol.copy(answer = a))
    case _ => Right(sol))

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
    val chosen = asked.flatMap(k => raw"slot (\d+)".r.findFirstMatchIn(slotOf(k)).map(_.group(1).toInt)).getOrElse(last)
    Right(Solution(Val.int(chosen), facts :+ "table: " + table.map(_.fold("_")(_.toString)).mkString(" ") +
      "; the answer is the slot of the last key inserted"))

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
    val sols = (0 until (1 << n)).filter { mask =>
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
        val asksKnaves = low.contains("knave") && !low.contains("knight") || low.indexOf("knave") >= 0 && low.indexOf("knave") < low.indexOf("knight")
        val chosen = if asksKnaves then knaves else knights
        val answer = s.ask.kind match
          case AskKind.Count => Val.int(chosen.size)
          case _ => Val.names(chosen)
        Right(Solution(answer, List(s"exactly one assignment fits every statement: knights ${knights.mkString(",")}; knaves ${knaves.mkString(",")}",
          s"the question asks for the ${if asksKnaves then "knaves" else "knights"}${if s.ask.kind == AskKind.Count then ", counted" else ""}")))
      case Nil => left("no assignment fits the statements: the model contradicts itself")
      case more => left(s"${more.size} assignments fit the statements: the model does not decide")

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
    s.precedes.foreach((a, b) => preds(idx(b)) ::= idx(a))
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
    val inMol = r.ask.kind match { case AskKind.Quantity("mol", _) => true; case _ => false }
    def show(mol: BigDecimal, sp: Species) =
      val out = if inMol then mol else mol * sp.molarMass.quantity.value.toBigDecimal * 1000   // kg/mol -> g
      Val.dec(out.setScale(6, BigDecimal.RoundingMode.HALF_UP))
    val low = r.ask.what.toLowerCase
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

  /** every node voltage, resistor current and power, the source current; the question's own words pick the quantity
   * ("total current", "power in R5", "voltage at B", "current through R2", "equivalent resistance") */
  private def circuit(c: Circuit): Either[String, Solution] =
    val srcs = c.parts.filter(_.kind == PartKind.Source)
    val res = c.parts.filter(_.kind == PartKind.Resistor)
    if srcs.isEmpty then return Left("the circuit has no source")
    val nodes = c.parts.flatMap(p => List(p.between._1, p.between._2)).distinct.filterNot(_ == c.ground)
    val ni = nodes.zipWithIndex.toMap
    val n = nodes.size + srcs.size
    val a = Array.fill(n, n)(0.0); val b = Array.fill(n)(0.0)
    def v(p: Part) = p.value.quantity.value.toBigDecimal.toDouble
    res.foreach { r =>
      val g = 1.0 / v(r)
      List((r.between._1, r.between._2), (r.between._2, r.between._1)).foreach { (x, y) =>
        ni.get(x).foreach { i => a(i)(i) += g; ni.get(y).foreach(j => a(i)(j) -= g) } } }
    srcs.zipWithIndex.foreach { (s, k) =>
      val row = nodes.size + k
      ni.get(s.between._1).foreach { i => a(i)(row) += 1; a(row)(i) += 1 }    // current enters the source at its + end
      ni.get(s.between._2).foreach { j => a(j)(row) -= 1; a(row)(j) -= 1 }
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
      res.map(r => f"${r.name}: ${(volt(r.between._1) - volt(r.between._2)) / v(r)}%.6g A, ${Math.pow(volt(r.between._1) - volt(r.between._2), 2) / v(r)}%.6g W") ++
      List(s"current drawn from the source(s) = $drawn A")
    val what = c.ask.what
    val low = what.toLowerCase
    val part = res.find(r => raw"\b${java.util.regex.Pattern.quote(r.name)}\b".r.findFirstIn(what).nonEmpty)
    val node = nodes.find(nm => raw"(?i)(node|at|of)\s+${java.util.regex.Pattern.quote(nm)}\b".r.findFirstIn(what).nonEmpty)
    val answer: Option[Double] =
      if low.contains("equivalent") || (low.contains("resistance") && part.isEmpty) then Some(srcs.map(v).sum / drawn)
      else if low.contains("power") then part.map(r => Math.pow(volt(r.between._1) - volt(r.between._2), 2) / v(r))
        .orElse(Option.when(low.contains("total") || low.contains("source"))(srcs.map(v).sum * drawn))
      else if low.contains("current") then part.map(r => Math.abs(volt(r.between._1) - volt(r.between._2)) / v(r))
        .orElse(Option.when(low.contains("total") || low.contains("source") || low.contains("drawn"))(drawn))
      else if low.contains("voltage") || low.contains("potential") then node.map(volt)
        .orElse(part.map(r => Math.abs(volt(r.between._1) - volt(r.between._2))))
      else None
    answer match
      case Some(d) => Right(Solution(Val.dec(BigDecimal(d).round(new java.math.MathContext(9))), facts))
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
        case vs => left(s"the facts allow ${vs.mkString(", ")}: the model does not decide")
    }

  // ---- IPv4 subnet --------------------------------------------------------------------------------------------------

  private def subnet(s: Subnet): Either[String, Solution] =
    if s.prefix < 0 || s.prefix > 32 then return left(s"/${s.prefix} is not a prefix length")
    val mask = Ip4.mask(s.prefix)
    val network = s.address & mask; val broadcast = network | (~mask & 0xFFFFFFFFL)
    val hosts = if s.prefix >= 31 then (1L << (32 - s.prefix)) else (1L << (32 - s.prefix)) - 2
    val facts = List(s"mask ${Ip4.show(mask)}, network ${Ip4.show(network)}, broadcast ${Ip4.show(broadcast)}, " +
      s"$hosts usable host(s)")
    val low = s.ask.what.toLowerCase
    val answer: Option[Val] =
      if s.ask.kind == AskKind.Count || low.contains("how many") || low.contains("number of") then Some(Val.int(hosts))
      else if low.contains("broadcast") then Some(Val.VIp(broadcast))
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
