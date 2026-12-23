package weft.graph.loop

/** A CHEMICAL FORMULA READ INTO ATOMS: "Ca(OH)2" is Ca 1, O 2, H 2. What an equation's coefficients are checked by when
 * the task does not write them: atoms of each element on both sides, exactly */
object Formula:
  private val elements = ("H He Li Be B C N O F Ne Na Mg Al Si P S Cl Ar K Ca Sc Ti V Cr Mn Fe Co Ni Cu Zn Ga Ge As Se Br " +
    "Kr Rb Sr Y Zr Nb Mo Tc Ru Rh Pd Ag Cd In Sn Sb Te I Xe Cs Ba La Ce Pr Nd Pm Sm Eu Gd Tb Dy Ho Er Tm Yb Lu Hf Ta W Re " +
    "Os Ir Pt Au Hg Tl Pb Bi Po At Rn Fr Ra Ac Th Pa U").split(' ').toSet

  def atoms(formula: String): Option[Map[String, Int]] =
    val s = formula.map(c => if c >= '₀' && c <= '₉' then ('0' + (c - '₀')).toChar else c)
    var at = 0
    def count(): Int =
      val from = at
      while at < s.length && s(at).isDigit do at += 1
      if at == from then 1 else s.substring(from, at).toIntOption.getOrElse(0)
    def add(a: Map[String, Int], b: Map[String, Int], by: Int) =
      b.foldLeft(a) { case (m, (e, n)) => m.updated(e, m.getOrElse(e, 0) + n * by) }
    def group(inside: Boolean): Option[Map[String, Int]] =
      var sum = Map.empty[String, Int]; var ok = true; var closed = false
      while ok && !closed && at < s.length do
        if s(at) == '(' then
          at += 1
          group(true) match
            case Some(g) => sum = add(sum, g, count())
            case None => ok = false
        else if s(at) == ')' && inside then { at += 1; closed = true }
        else if s(at).isUpper then
          val two = s.substring(at, (at + 2).min(s.length))
          val e = if two.length == 2 && two(1).isLower then two else two.take(1)
          at += e.length
          if elements(e) then sum = add(sum, Map(e -> 1), count()) else ok = false
        else ok = false
      Option.when(ok && closed == inside && sum.nonEmpty)(sum)
    group(false)

  def balanced(r: Reaction): Boolean =
    val read = r.species.map(s => atoms(s.name).map(a => (s, a)))
    read.nonEmpty && read.forall(_.nonEmpty) && {
      def side(of: Side) = read.flatten.filter(_._1.side == of).flatMap((s, a) =>
        a.toList.map((e, n) => e -> BigDecimal(n) * s.coefficient)).groupMapReduce(_._1)(_._2)(_ + _)
      side(Side.Reactant) == side(Side.Product) }
