package weft.graph

import Prog.*

import scala.collection.immutable.VectorMap

/** THE LIBRARY OF THE PROGRAM LANGUAGE: the builtins a computation needs, `math`, `itertools`, `functools`, `Fraction`,
 * and the methods of strings, lists, dicts and sets. Exact where the values are (ints of any size, fractions). */
final class Lib(m: Machine):
  private def err(s: String) = throw Error(s)
  private def int(v: V): BigInt = v match
    case I(i) => i; case B(b) => if b then 1 else 0; case F(f) if f == scala.math.rint(f) => BigInt(f.toLong)
    case x => err(s"${m.typeName(x)} is not an integer")
  private def dbl(v: V): Double = v match
    case I(i) => i.toDouble; case F(f) => f; case B(b) => if b then 1 else 0; case Q(n, d) => n.toDouble / d.toDouble
    case x => err(s"${m.typeName(x)} is not a number")
  /** a sum of floats as Python (3.12 on) makes it: the rounding lost at each step kept and added at the end
   * (Neumaier) */
  private def total(xs: Vector[Double]): Double =
    var sum = 0.0
    var lost = 0.0
    xs.foreach { x =>
      val t = sum + x
      lost += (if scala.math.abs(sum) >= scala.math.abs(x) then (sum - t) + x else (x - t) + sum)
      sum = t }
    if lost.isNaN || lost.isInfinite then sum else sum + lost
  private def b(name: String)(f: List[V] => V): (String, V) = name -> Builtin(name, f)
  private def seq(v: V): Vector[V] = m.iterate(v).toVector
  private def lst(xs: Iterable[V]): V = L(xs.toVector)
  private def kws(a: List[V]): (List[V], Map[String, V]) = a.lastOption match { case Some(Kw(m)) => (a.init, m); case _ => (a, Map.empty) }
  private def key(f: Option[V]): V => V = f.filter(_ != NoneV).fold((x: V) => x)(g => (x: V) => m.apply(g, List(x)))
  private def order(a: V, b: V): Int = if m.compare("<", a, b) then -1 else if m.compare(">", a, b) then 1 else 0
  private def mk(n: BigInt, d: BigInt): V =
    if d == 0 then err("division by zero")
    val g = n.gcd(d); val s = if d < 0 then -1 else 1; Q(s * n / g, s * d / g)
  private def isqrt(n: BigInt): BigInt =
    if n < 0 then err("isqrt of a negative") else if n < 2 then n
    else { var x = n; var y = (x + 1) / 2; while y < x do { x = y; y = (x + n / x) / 2 }; x }
  private def fact(n: BigInt): BigInt =
    if n < 0 || n > 5000 then err("factorial out of range") else (BigInt(1) to n).foldLeft(BigInt(1))(_ * _)
  private def comb(n: BigInt, k: BigInt): BigInt =
    if k < 0 || k > n then BigInt(0) else { val kk = k.min(n - k); (BigInt(0) until kk).foldLeft(BigInt(1))((r, i) => r * (n - i) / (i + 1)) }
  private def limit(n: BigInt): Unit = if n > 3_000_000 then err("too many items")
  private def perms(xs: Vector[V], r: Int): Vector[V] =
    limit(xs.indices.take(r).foldLeft(BigInt(1))((a, i) => a * (xs.length - i)))
    def go(rest: Vector[Int], k: Int): Vector[Vector[Int]] =
      if k == 0 then Vector(Vector.empty) else rest.flatMap(i => go(rest.filterNot(_ == i), k - 1).map(i +: _))
    go(xs.indices.toVector, r).map(is => L(is.map(xs), true))
  private def combs(xs: Vector[V], r: Int): Vector[V] =
    limit(comb(xs.length, r))
    xs.indices.combinations(r).map(is => L(is.map(xs).toVector, true)).toVector
  private def product(ps: Vector[Vector[V]]): Vector[V] =
    limit(ps.foldLeft(BigInt(1))((a, p) => a * p.length))
    ps.foldLeft(Vector(Vector.empty[V]))((acc, p) => acc.flatMap(a => p.map(a :+ _))).map(L(_, true))

  val times: ProgTime = ProgTime(m)
  /** a module by its name */
  def module(n: String): Option[V] =
    if times.modules.contains(n) then Some(Module(n)) else all.get(n).filter(_.isInstanceOf[Module])

  val mathLib: Map[String, V] = Map(
    "pi" -> F(scala.math.Pi), "e" -> F(scala.math.E), "inf" -> F(Double.PositiveInfinity), "tau" -> F(2 * scala.math.Pi),
    b("sqrt")(a => { val x = dbl(a.head); if x < 0 then err("math domain error") else F(scala.math.sqrt(x)) }),
    b("isqrt")(a => I(isqrt(int(a.head)))),
    b("sin")(a => F(scala.math.sin(dbl(a.head)))), b("cos")(a => F(scala.math.cos(dbl(a.head)))),
    b("tan")(a => F(scala.math.tan(dbl(a.head)))), b("asin")(a => F(scala.math.asin(dbl(a.head)))),
    b("acos")(a => F(scala.math.acos(dbl(a.head)))), b("atan")(a => F(scala.math.atan(dbl(a.head)))),
    b("atan2")(a => F(scala.math.atan2(dbl(a.head), dbl(a(1))))), b("sinh")(a => F(scala.math.sinh(dbl(a.head)))),
    b("cosh")(a => F(scala.math.cosh(dbl(a.head)))), b("tanh")(a => F(scala.math.tanh(dbl(a.head)))),
    b("exp")(a => F(scala.math.exp(dbl(a.head)))),
    b("log")(a => { val x = dbl(a.head); if x <= 0 then err("math domain error") else F(if a.length > 1 then scala.math.log(x) / scala.math.log(dbl(a(1))) else scala.math.log(x)) }),
    b("log10")(a => F(scala.math.log10(dbl(a.head)))), b("log2")(a => F(scala.math.log(dbl(a.head)) / scala.math.log(2))),
    b("floor")(a => a.head match { case I(i) => I(i); case Q(n, d) => I(n / d - (if (n % d != 0 && n < 0) 1 else 0)); case x => I(BigDecimal(scala.math.floor(dbl(x))).toBigInt) }),
    b("ceil")(a => a.head match { case I(i) => I(i); case x => I(BigDecimal(scala.math.ceil(dbl(x))).toBigInt) }),
    b("trunc")(a => I(BigDecimal(dbl(a.head)).toBigInt)), b("fabs")(a => F(scala.math.abs(dbl(a.head)))),
    b("pow")(a => F(scala.math.pow(dbl(a.head), dbl(a(1))))), b("hypot")(a => F(scala.math.hypot(dbl(a.head), dbl(a(1))))),
    b("radians")(a => F(scala.math.toRadians(dbl(a.head)))), b("degrees")(a => F(scala.math.toDegrees(dbl(a.head)))),
    b("factorial")(a => I(fact(int(a.head)))), b("comb")(a => I(comb(int(a.head), int(a(1))))),
    b("perm")(a => { val n = int(a.head); val k = if a.length > 1 then int(a(1)) else n; I(fact(n) / fact(n - k)) }),
    b("gcd")(a => I(a.map(int).foldLeft(BigInt(0))(_.gcd(_)))),
    b("lcm")(a => I(a.map(int).foldLeft(BigInt(1))((x, y) => if y == 0 then BigInt(0) else x * y / x.gcd(y)).abs)),
    b("isclose")(a => B(scala.math.abs(dbl(a.head) - dbl(a(1))) <= 1e-9 * scala.math.max(scala.math.abs(dbl(a.head)), scala.math.abs(dbl(a(1)))))),
    b("fsum")(a => F(seq(a.head).map(dbl).sum)), b("prod")(a => seq(a.head).foldLeft(I(1): V)((x, y) => m.binary("*", x, y))))

  private def round(a: List[V]): V = a match
    case List(F(f)) => I(BigDecimal(f).setScale(0, BigDecimal.RoundingMode.HALF_EVEN).toBigInt)
    case List(x @ (I(_) | B(_))) => I(int(x))
    case List(x) => I(BigDecimal(dbl(x)).setScale(0, BigDecimal.RoundingMode.HALF_EVEN).toBigInt)
    case List(x, n) => val k = int(n).toInt
      x match { case I(i) if k >= 0 => I(i); case _ =>
        F(BigDecimal.exact(dbl(x)).setScale(k, BigDecimal.RoundingMode.HALF_EVEN).toDouble) }
    case _ => err("round takes one or two arguments")

  private def groups(digits: String): String = digits.reverse.grouped(3).mkString(",").reverse

  /** Python's format spec for a number or text: `[<>^][width][,][.precision][dfgeEs%]` */
  def format(v: V, spec: String): String = v match
    case At(d, _) if spec.contains('%') => times.write(d, spec)
    case _ => formatted(v, spec)
  private def formatted(v: V, spec: String): String =
    val m = """([<>^])?(0)?(\d+)?(,)?(?:\.(\d+))?([dfgeEs%])?""".r.unapplySeq(spec).getOrElse(err(s"unsupported format `$spec`"))
    val List(align, zero, width, comma, prec, kind) = m
    val p = Option(prec).map(_.toInt)
    def sci(x: Double, digits: Int): String =
      if x == 0 then "0" + (if digits > 0 then "." + "0" * digits else "") + "e+00"
      else
        val bd = new java.math.BigDecimal(x).round(new java.math.MathContext(digits + 1, java.math.RoundingMode.HALF_EVEN))
        val exp = bd.precision - bd.scale - 1
        val ds = bd.unscaledValue.abs.toString.padTo(digits + 1, '0')
        (if x < 0 then "-" else "") + ds.head + (if digits > 0 then "." + ds.tail else "") +
          "e" + (if exp < 0 then "-" else "+") + (if math.abs(exp) < 10 then "0" else "") + math.abs(exp)
    def fixed(x: Double, digits: Int): String = new java.math.BigDecimal(x).setScale(digits, java.math.RoundingMode.HALF_EVEN).toPlainString
    val body = Option(kind).getOrElse(if p.isDefined then "g" else "s") match
      case "s" => Prog.show(v)
      case "d" => int(v).toString
      case "f" => fixed(dbl(v), p.getOrElse(6))
      case "%" => fixed(dbl(v) * 100, p.getOrElse(6)) + "%"
      case "e" | "E" => sci(dbl(v), p.getOrElse(6))
      case "g" =>
        val x = dbl(v); val sig = scala.math.max(1, p.getOrElse(6))
        if x == 0 then "0"
        else
          val bd = new java.math.BigDecimal(x).round(new java.math.MathContext(sig, java.math.RoundingMode.HALF_EVEN))
          val exp = bd.precision - bd.scale - 1
          if exp < -4 || exp >= sig then
            val mant = sci(x, sig - 1).split("e"); mant(0).replaceAll(""""\.?0+$""", "") + "e" + mant(1)
          else
            val t = bd.toPlainString
            if t.contains('.') then t.replaceAll(""""\.?0+$""", "") else t
    val grouped = if comma != null then
      val neg = body.startsWith("-"); val u = body.stripPrefix("-"); val (ip, fp) = u.span(_ != '.')
      (if neg then "-" else "") + groups(ip) + fp
    else body
    val w = Option(width).map(_.toInt).getOrElse(0)
    if grouped.length >= w then grouped
    else if zero != null && align == null then
      val neg = grouped.startsWith("-"); (if neg then "-" else "") + "0" * (w - grouped.length) + grouped.stripPrefix("-")
    else (Option(align).getOrElse(if v.isInstanceOf[S] then "<" else ">")) match
      case "<" => grouped + " " * (w - grouped.length)
      case "^" => val l = (w - grouped.length) / 2; " " * l + grouped + " " * (w - grouped.length - l)
      case _ => " " * (w - grouped.length) + grouped

  /** `'%d items at %.2f' % (n, x)`: the common conversions of the printf style */
  def printf(f: String, args: List[V]): String =
    val spec = """%([-+0-9,]*)(?:\.(\d+))?([dfgesi%])""".r
    var rest = args
    spec.replaceAllIn(f, mt =>
      val kind = mt.group(3)
      if kind == "%" then "%"
      else
        val a = rest.headOption.getOrElse(err("not enough arguments for the format")); rest = rest.drop(1)
        val sp = (if mt.group(2) != null then "." + mt.group(2) else "") + (if kind == "i" then "d" else kind)
        java.util.regex.Matcher.quoteReplacement(format(a, mt.group(1).filter(_.isDigit).mkString + sp)))

  val all: Map[String, V] = Map(
    "math" -> Module("math"), "itertools" -> Module("itertools"), "functools" -> Module("functools"),
    "fractions" -> Module("fractions"), "statistics" -> Module("statistics"), "collections" -> Module("collections"),
    // collections: a dict with a default made by the factory (`defaultdict(int)`), a count of each item (`Counter`)
    b("defaultdict")(a => D(a.headOption.fold(VectorMap.empty[V, V]: Map[V, V])(f =>
      (VectorMap.empty[V, V]: Map[V, V]).withDefault(_ => m.apply(f, Nil))))),
    b("Counter")(a => D((
      if a.isEmpty then VectorMap.empty[V, V]
      else
        val xs = seq(a.head)
        val n = xs.groupBy(identity)
        xs.distinct.map(k => k -> (I(n(k).length): V)).to(VectorMap))
      .withDefaultValue(I(0)))),
    b("print")(a0 =>
      val (a, o) = kws(a0)
      def said(key: String, else_ : String) = o.get(key).filter(_ != NoneV).fold(else_)(Prog.show)
      m.print(a.map(Prog.show).mkString(said("sep", " ")), said("end", "\n"))
      NoneV),
    b("len")(a => a.head match
      case L(x, _) => I(x.length); case S(s) => I(s.length); case D(d) => I(d.size); case St(s) => I(s.size)
      case x => err(s"len of ${m.typeName(x)}")),
    b("range")(a =>
      val (lo, hi, st) = a match
        case List(h) => (BigInt(0), int(h), BigInt(1)); case List(l, h) => (int(l), int(h), BigInt(1))
        case List(l, h, s) => (int(l), int(h), int(s)); case _ => err("range takes 1 to 3 arguments")
      if st == 0 then err("range step is zero")
      val n = if st > 0 then (hi - lo + st - 1) / st else (lo - hi - st - 1) / (-st)
      limit(n)
      L(Vector.tabulate(scala.math.max(0, n.toInt))(i => I(lo + st * i)))),
    b("sum")(a0 =>
      val (a, _) = kws(a0)
      val xs = seq(a.head)
      val from = a.lift(1).getOrElse(I(0))
      if xs.exists(_.isInstanceOf[F]) && (from +: xs).forall { case _: F | _: I | _: B => true; case _ => false }
      then F(total((from +: xs).map(dbl)))
      else xs.foldLeft(from)((x, y) => m.binary("+", x, y))),
    b("min")(a0 => { val (a, o) = kws(a0); val k = key(o.get("key")); (if a.length == 1 then seq(a.head) else a.toVector).reduceOption((x, y) => if order(k(y), k(x)) < 0 then y else x).getOrElse(err("min of nothing")) }),
    b("max")(a0 => { val (a, o) = kws(a0); val k = key(o.get("key")); (if a.length == 1 then seq(a.head) else a.toVector).reduceOption((x, y) => if order(k(y), k(x)) > 0 then y else x).getOrElse(err("max of nothing")) }),
    b("abs")(a => a.head match { case I(i) => I(i.abs); case F(f) => F(scala.math.abs(f)); case Q(n, d) => Q(n.abs, d); case Took(us) => Took(us.abs); case x => I(int(x).abs) }),
    b("__fmt")(a => S(format(a.head, a(1) match { case S(t) => t; case _ => "" }))), b("format")(a => S(format(a.head, a.lift(1).map { case S(t) => t; case _ => "" }.getOrElse("")))), b("round")(round), b("divmod")(a => L(Vector(m.binary("//", a.head, a(1)), m.binary("%", a.head, a(1))), true)),
    b("pow")(a => if a.length == 3 then I(int(a.head).modPow(int(a(1)), int(a(2)))) else m.binary("**", a.head, a(1))),
    b("int")(a => if a.isEmpty then I(0) else a.head match
      case S(s) => (if a.length > 1 then scala.util.Try(BigInt(s.trim, int(a(1)).toInt)) else scala.util.Try(BigInt(s.trim))).toOption.map(I(_)).getOrElse(err(s"invalid int `$s`"))
      case F(f) => I(BigDecimal(f).toBigInt); case Q(n, d) => I(n / d); case x => I(int(x))),
    b("float")(a => if a.isEmpty then F(0) else a.head match { case S(s) => F(s.trim.toDouble); case x => F(dbl(x)) }),
    b("str")(a => S(a.headOption.fold("")(Prog.show))), b("bool")(a => B(m.truthy(a.head))),
    b("list")(a => if a.isEmpty then L(Vector.empty) else lst(seq(a.head))),
    b("tuple")(a => if a.isEmpty then L(Vector.empty, true) else L(seq(a.head), true)),
    b("set")(a => St(if a.isEmpty then Set.empty else seq(a.head).toSet)),
    b("dict")(a => if a.isEmpty then D(VectorMap.empty) else a.head match
      case D(d) => D(d)
      case x => D(seq(x).map(p => seq(p)).map(p => p(0) -> p(1)).to(VectorMap))),
    b("sorted")(a0 => { val (a, o) = kws(a0); val k = key(o.get("key").orElse(a.lift(1))); val r = o.get("reverse").exists(m.truthy); val s = seq(a.head).sortWith((x, y) => order(k(x), k(y)) < 0); lst(if r then s.reverse else s) }),
    b("reversed")(a => lst(seq(a.head).reverse)),
    b("enumerate")(a => { val st = a.lift(1).map(int).getOrElse(BigInt(0)); lst(seq(a.head).zipWithIndex.map((x, i) => L(Vector(I(st + i), x), true))) }),
    b("zip")(a => lst(a.map(seq).transpose.map(r => L(r.toVector, true)))),
    b("map")(a => lst(seq(a(1)).map(x => m.apply(a.head, List(x))))),
    b("filter")(a => lst(seq(a(1)).filter(x => if a.head == NoneV then m.truthy(x) else m.truthy(m.apply(a.head, List(x)))))),
    b("any")(a => B(seq(a.head).exists(m.truthy))), b("all")(a => B(seq(a.head).forall(m.truthy))),
    b("ord")(a => a.head match { case S(s) if s.length == 1 => I(s.head.toInt); case _ => err("ord takes one character") }),
    b("chr")(a => S(int(a.head).toInt.toChar.toString)),
    b("bin")(a => S((if int(a.head) < 0 then "-0b" else "0b") + int(a.head).abs.toString(2))),
    b("hex")(a => S((if int(a.head) < 0 then "-0x" else "0x") + int(a.head).abs.toString(16))),
    b("isinstance")(a => B(true)),
    b("gcd")(a => I(a.map(int).foldLeft(BigInt(0))(_.gcd(_)))),
    b("Fraction")(a => a match
      case List(I(n)) => mk(n, 1); case List(S(s)) => s.split('/') match
        case Array(n, d) => mk(BigInt(n.trim), BigInt(d.trim)); case Array(n) => scala.util.Try(mk(BigInt(n.trim), 1)).getOrElse(F(n.toDouble) match { case F(f) => val bd = BigDecimal(s.trim); mk(bd.bigDecimal.unscaledValue, BigInt(10).pow(bd.scale.max(0))) })
        case _ => err("bad Fraction")
      case List(x, y) => mk(int(x), int(y))
      case List(Q(n, d)) => Q(n, d)
      case List(F(f)) => val bd = BigDecimal(f); mk(bd.bigDecimal.unscaledValue, BigInt(10).pow(bd.scale.max(0)))
      case _ => err("bad Fraction")),
    // itertools
    b("permutations")(a => lst(perms(seq(a.head), a.lift(1).map(x => int(x).toInt).getOrElse(seq(a.head).length)))),
    b("combinations")(a => lst(combs(seq(a.head), int(a(1)).toInt))),
    b("product")(a => { val (xs, kw) = kws(a); val times = kw.get("repeat").map(v => int(v).toInt).getOrElse(1)
      lst(product(Vector.fill(times)(xs.map(seq).toVector).flatten)) }),
    b("accumulate")(a => lst(seq(a.head).scanLeft(Option.empty[V])((acc, x) => Some(acc.fold(x)(p => m.binary("+", p, x)))).flatten)),
    b("reduce")(a => { val xs = seq(a(1)); val init = a.lift(2); val start = init.getOrElse(xs.headOption.getOrElse(err("reduce of nothing"))); (if init.isDefined then xs else xs.drop(1)).foldLeft(start)((x, y) => m.apply(a.head, List(x, y))) }),
    // statistics
    b("mean")(a => F(seq(a.head).map(dbl).sum / seq(a.head).length)),
    b("median")(a => { val s = seq(a.head).map(dbl).sorted; val n = s.length; F(if n % 2 == 1 then s(n / 2) else (s(n / 2 - 1) + s(n / 2)) / 2) }),
    b("pstdev")(a => { val s = seq(a.head).map(dbl); val mu = s.sum / s.length; F(scala.math.sqrt(s.map(x => (x - mu) * (x - mu)).sum / s.length)) }),
    b("stdev")(a => { val s = seq(a.head).map(dbl); val mu = s.sum / s.length; F(scala.math.sqrt(s.map(x => (x - mu) * (x - mu)).sum / (s.length - 1))) }))

  /** a method of a string, list, dict, set or number */
  def bound(x: V, n: String): Option[V] =
    def f(g: List[V] => V): Option[V] = Some(Builtin(n, g))
    x match
      case S(s) => n match
        case "split" => f(a => lst((if a.isEmpty then s.trim.split("\\s+").toVector.filter(_.nonEmpty) else s.split(java.util.regex.Pattern.quote(Prog.show(a.head)), -1).toVector).map(S(_))))
        case "join" => f(a => S(seq(a.head).map(Prog.show).mkString(s)))
        case "strip" => f(_ => S(s.trim)); case "lower" => f(_ => S(s.toLowerCase)); case "upper" => f(_ => S(s.toUpperCase))
        case "startswith" => f(a => B(s.startsWith(Prog.show(a.head)))); case "endswith" => f(a => B(s.endsWith(Prog.show(a.head))))
        case "replace" => f(a => S(s.replace(Prog.show(a.head), Prog.show(a(1)))))
        case "count" => f(a => I(Prog.show(a.head).r.findAllMatchIn(s).length))
        case "find" => f(a => I(s.indexOf(Prog.show(a.head)))); case "index" => f(a => I(s.indexOf(Prog.show(a.head))))
        case "isdigit" => f(_ => B(s.nonEmpty && s.forall(_.isDigit))); case "isalpha" => f(_ => B(s.nonEmpty && s.forall(_.isLetter)))
        case "zfill" => f(a => S(s.reverse.padTo(int(a.head).toInt, '0').reverse))
        case _ => None
      case L(xs, _) => n match
        case "count" => f(a => I(xs.count(m.equal(_, a.head)))); case "index" => f(a => { val i = xs.indexWhere(m.equal(_, a.head)); if i < 0 then err("not in list") else I(i) })
        case "copy" => f(_ => x)
        case _ => None
      case D(d) => n match
        case "get" => f(a => d.getOrElse(a.head, a.lift(1).getOrElse(NoneV)))
        case "keys" => f(_ => lst(d.keys)); case "values" => f(_ => lst(d.values))
        case "items" => f(_ => lst(d.map((k, v) => L(Vector(k, v), true)))); case "copy" => f(_ => x)
        case "most_common" => f(a => { val s = d.toVector.sortWith((p, q) => order(p._2, q._2) > 0).map((k, v) => L(Vector(k, v), true))
          lst(a.headOption.fold(s)(k => s.take(int(k).toInt))) })
        case _ => None
      case St(s) => n match
        case "union" => f(a => St(s ++ seq(a.head))); case "intersection" => f(a => St(s.intersect(seq(a.head).toSet)))
        case "difference" => f(a => St(s -- seq(a.head))); case "issubset" => f(a => B(s.subsetOf(seq(a.head).toSet)))
        case "copy" => f(_ => x)
        case _ => None
      case I(i) => n match
        case "bit_length" => f(_ => I(i.abs.bitLength)); case "bit_count" => f(_ => I(i.abs.bitCount))
        case _ => None
      case _ => times.method(x, n).flatMap(f)
