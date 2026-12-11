package weft.graph

/** IPv4 ARITHMETIC, EXACT: the goal is a call over addresses — `broadcast(10.253.49.106/23)`, `hosts($net)`,
 * `contains(192.168.0.0/16, $ip)`, `netmask(/26)` — and the machine answers in the usual notation. A model that reads
 * "Host 10.254.210.216/26, what is the broadcast address?" only has to name the call; the bits are not its job. */
object NetSystem extends Subsystem:
  val language: Language = Language("net",
    "IPv4 address arithmetic, exact: network, broadcast, netmask, wildcard, first and last usable host, number of hosts or " +
      "addresses, prefix of a mask, whether a net contains an address, how many subnets; a small model WRITES the call for the " +
      "goal and a machine computes it (the goal says WHAT is asked, with the address, e.g. \"the broadcast address of 10.1.2.3/23\"); " +
      "never do address bit arithmetic by \"model\"; schema text for an address, number for a count",
    Writing.Written(
      "You write one call of a small IPv4 language, and nothing else; a machine computes it. Calls: network(x) broadcast(x) " +
        "netmask(x) wildcard(x) first(x) last(x) (first and last usable host) hosts(x) (usable hosts) size(x) (all addresses) " +
        "prefix(mask) contains(net, ip) (1 or 0) subnets(net, newlen) (how many). An argument is an address a.b.c.d, a network " +
        "a.b.c.d/len, a bare prefix /len, a number, a known variable, or another call. Examples:\n" +
        "broadcast(10.253.49.106/23)\nhosts(192.168.1.0/24)\nnetmask(/26)\ncontains(10.0.0.0/8, 10.200.1.1)\n" +
        "Reply with the call in one code block."))

  private enum V:
    case Ip(a: Long)
    case Cidr(a: Long, len: Int)
    case Num(n: BigInt)

  private val token = """\$?[A-Za-z_][A-Za-z0-9_]*|\d+\.\d+\.\d+\.\d+(?:/\d+)?|/\d+|\d+|[(),]""".r
  private val mask32 = 0xFFFFFFFFL

  private def mask(len: Int): Long = if len == 0 then 0L else (mask32 << (32 - len)) & mask32
  private def dotted(a: Long): String = s"${(a >> 24) & 255}.${(a >> 16) & 255}.${(a >> 8) & 255}.${a & 255}"
  private def ipOf(s: String): Either[String, Long] =
    val ps = s.split("\\.")
    if ps.length != 4 || !ps.forall(p => p.nonEmpty && p.forall(_.isDigit) && p.toInt <= 255) then Left(s"`$s` is not an IPv4 address")
    else Right(ps.foldLeft(0L)((a, p) => (a << 8) | p.toLong))
  private def literal(t: String): Either[String, V] =
    if t.startsWith("/") then Right(V.Cidr(0, t.drop(1).toInt)).filterOrElse(_ => t.drop(1).toInt <= 32, s"prefix length ${t.drop(1)} is over 32")
    else t.split("/", 2) match
      case Array(a, l) => ipOf(a).flatMap(x => if l.toInt > 32 then Left(s"prefix length $l is over 32") else Right(V.Cidr(x, l.toInt)))
      case Array(a) => ipOf(a).map(V.Ip(_))
      case _ => Left(s"cannot read `$t`")

  private def fromDatum(d: Datum): Option[V] = d match
    case Datum.Str(s) => literal(s.trim).toOption
    case Datum.Int(v) => Some(V.Num(v))
    case _ => None

  private def parse(source: String, vars: Map[String, V]): Either[String, V] =
    val ts = token.findAllIn(source).toVector
    var i = 0
    def peek = ts.lift(i)
    def take() = { val t = ts.lift(i).getOrElse(sys.error("the expression ends too early")); i += 1; t }
    def value(): V =
      val t = take()
      if t.head == '$' then vars.getOrElse(t.drop(1), sys.error(s"no value for $t"))
      else if t.head.isLetter || t.head == '_' then
        if take() != "(" then sys.error(s"`(` expected after $t")
        val args = Vector.newBuilder[V]
        if !peek.contains(")") then
          args += value()
          while peek.contains(",") do { take(); args += value() }
        if take() != ")" then sys.error("`)` expected")
        apply(t, args.result())
      else if t.forall(_.isDigit) then V.Num(BigInt(t))
      else literal(t).fold(sys.error, identity)
    scala.util.Try { val v = value(); if i != ts.size then sys.error(s"left over: ${ts.drop(i).mkString(" ")}"); v }
      .toEither.left.map(_.getMessage)

  private def apply(f: String, args: Vector[V]): V =
    def cidr(v: V): (Long, Int) = v match
      case V.Cidr(a, l) => (a, l)
      case _ => sys.error(s"$f needs a network a.b.c.d/len")
    def ip(v: V): Long = v match
      case V.Ip(a) => a
      case V.Cidr(a, 32) => a
      case _ => sys.error(s"$f needs an address a.b.c.d")
    (f, args) match
      case ("network", Vector(c)) => val (a, l) = cidr(c); V.Ip(a & mask(l))
      case ("broadcast", Vector(c)) => val (a, l) = cidr(c); V.Ip((a & mask(l)) | (~mask(l) & mask32))
      case ("netmask", Vector(c)) => V.Ip(mask(cidr(c)._2))
      case ("wildcard", Vector(c)) => V.Ip(~mask(cidr(c)._2) & mask32)
      case ("first", Vector(c)) =>
        val (a, l) = cidr(c); val n = a & mask(l)
        V.Ip(if l >= 31 then n else n + 1)
      case ("last", Vector(c)) =>
        val (a, l) = cidr(c); val b = (a & mask(l)) | (~mask(l) & mask32)
        V.Ip(if l >= 31 then b else b - 1)
      case ("size", Vector(c)) => V.Num(BigInt(1) << (32 - cidr(c)._2))
      case ("hosts", Vector(c)) =>
        val l = cidr(c)._2
        V.Num(if l == 32 then BigInt(1) else if l == 31 then BigInt(2) else (BigInt(1) << (32 - l)) - 2)
      case ("prefix", Vector(m)) =>
        val x = ip(m); val ones = java.lang.Long.bitCount(x)
        if x != mask(ones) then sys.error(s"${dotted(x)} is not a netmask") else V.Num(BigInt(ones))
      case ("contains", Vector(c, a)) => val (n, l) = cidr(c); V.Num(if (ip(a) & mask(l)) == (n & mask(l)) then 1 else 0)
      case ("subnets", Vector(c, V.Num(nl))) =>
        val l = cidr(c)._2
        if nl < l || nl > 32 then sys.error(s"a /$nl does not fit in a /$l") else V.Num(BigInt(1) << (nl.toInt - l))
      case (g, as) => sys.error(s"unknown call $g with ${as.size} arguments")

  private def vars(inputs: Map[String, Datum]): Map[String, V] = inputs.flatMap((k, d) => fromDatum(d).map(k -> _))

  def check(source: String, inputs: Set[String]): Either[Refusal, Unit] =
    // evaluate with a stand-in for every id: a /24 address that every call accepts
    parse(source, inputs.map(_ -> V.Cidr(0x0A000001L, 24)).toMap).left.map(Refusal.Syntax(_)).map(_ => ())

  def run(r: Request): Either[Refusal, Answer] =
    val t0 = System.nanoTime()
    parse(r.source, vars(r.inputs)).left.map(Refusal.Runtime(_)).map { v =>
      val d = v match
        case V.Ip(a) => Datum.Str(dotted(a))
        case V.Cidr(a, l) => Datum.Str(s"${dotted(a)}/$l")
        case V.Num(n) => Datum.Int(n)
      Answer(d, "", 1, (System.nanoTime() - t0) / 1_000_000, Device.Cpu) }
