package weft.graph

import Prog.*

import java.time.{DateTimeException, LocalDate, LocalDateTime, YearMonth}
import java.time.temporal.ChronoUnit
import scala.math.BigDecimal.RoundingMode

/** DATES IN THE PROGRAM LANGUAGE: Python's `datetime` (`date`, `datetime`, `timedelta`) and what `calendar` says of a
 * month. A model asked for a date writes these, whatever it was told may be imported. No time zones. */
private[graph] final class ProgTime(m: Machine):
  private def err(s: String) = throw Error(s)
  private val Day = BigInt(86_400_000_000L)
  private val Second = BigInt(1_000_000)

  private def int(v: V): Int = v match
    case I(i) if i.isValidInt => i.toInt
    case B(b) => if b then 1 else 0
    case x => err(s"${m.typeName(x)} is not a whole number of a date")
  private def text(v: V): String = v match { case S(s) => s; case x => err(s"${m.typeName(x)} is not a text") }
  private def dated[A](f: => A): A = try f catch case e: DateTimeException => err(e.getMessage)
  private def at(v: LocalDateTime, date: Boolean): V =
    if v.getYear < 1 || v.getYear > 9999 then err("date value out of range") else At(v, date)
  private def day(d: LocalDate): V = at(d.atStartOfDay, true)

  /** the arguments by the names Python gives them, in its order */
  private def named(what: String, names: String*)(args: List[V]): Map[String, V] =
    val (pos, kw) = args.lastOption match { case Some(Kw(k)) => (args.init, k); case _ => (args, Map.empty[String, V]) }
    if pos.size > names.size then err(s"$what takes ${names.size} arguments at most")
    kw.keys.find(!names.contains(_)).foreach(k => err(s"$what has no argument `$k`"))
    names.zip(pos).toMap ++ kw
  private def builtin(name: String)(f: List[V] => V): (String, V) = name -> Builtin(name, f)

  private val units = List("days" -> Day, "seconds" -> Second, "microseconds" -> BigInt(1), "milliseconds" -> BigInt(1000),
    "minutes" -> Second * 60, "hours" -> Second * 3600, "weeks" -> Day * 7)
  private val timedelta = Cls("timedelta", args =>
    val given_ = named("timedelta", units.map(_._1)*)(args)
    Took(units.map((n, u) => given_.get(n).fold(BigDecimal(0)) {
      case F(f) => BigDecimal.exact(f) * BigDecimal(u)
      case v => BigDecimal(BigInt(int(v)) * u)
    }).sum.setScale(0, RoundingMode.HALF_EVEN).toBigInt), Map.empty)

  private val date: Cls = Cls("date", args =>
    val a = named("date", "year", "month", "day")(args)
    def of(n: String) = int(a.getOrElse(n, err(s"date() misses `$n`")))
    day(dated(LocalDate.of(of("year"), of("month"), of("day")))), Map(
    builtin("today")(_ => day(Now.local.toLocalDate)),
    builtin("fromisoformat")(a => day(dated(LocalDate.parse(text(a.head)))))))

  private val parts = List("hour", "minute", "second", "microsecond")
  private val datetime: Cls = Cls("datetime", args =>
    val a = named("datetime", List("year", "month", "day") ++ parts*)(args)
    def of(n: String) = int(a.getOrElse(n, err(s"datetime() misses `$n`")))
    def or0(n: String) = a.get(n).fold(0)(int)
    at(dated(LocalDateTime.of(of("year"), of("month"), of("day"), or0("hour"), or0("minute"), or0("second"),
      or0("microsecond") * 1000)), false), Map(
    builtin("now")(a => if a.isEmpty then At(Now.local, false) else err("time zones are not known here")),
    builtin("today")(_ => At(Now.local, false)),
    builtin("fromisoformat")(a =>
      val s = text(a.head).replace(' ', 'T')
      at(dated(if s.contains('T') then LocalDateTime.parse(s) else LocalDate.parse(s).atStartOfDay), false)),
    builtin("strptime")(a => at(read(text(a.head), text(a(1))), false)),
    builtin("combine")(a => a match
      case List(At(d, _), At(t, _)) => at(d.toLocalDate.atTime(t.toLocalTime), false)
      case _ => err("combine takes a date and a time"))))

  private def month(a: List[V]) = dated(YearMonth.of(int(a.head), int(a(1))))
  /** what a module has */
  val modules: Map[String, Map[String, V]] = Map(
    "datetime" -> Map("date" -> date, "datetime" -> datetime, "timedelta" -> timedelta),
    "calendar" -> Map(
      builtin("isleap")(a => B(java.time.Year.isLeap(int(a.head).toLong))),
      builtin("monthrange")(a =>
        val ym = month(a)
        L(Vector(I(ym.atDay(1).getDayOfWeek.getValue - 1), I(ym.lengthOfMonth)), true)),
      "day_name" -> L(ProgTime.days.map(S(_))), "month_name" -> L(("" +: ProgTime.months).map(S(_)))))

  /** what a value holds, by name */
  def field(v: V, n: String): Option[V] = v match
    case At(d, date) => n match
      case "year" => Some(I(d.getYear)); case "month" => Some(I(d.getMonthValue)); case "day" => Some(I(d.getDayOfMonth))
      case "hour" if !date => Some(I(d.getHour)); case "minute" if !date => Some(I(d.getMinute))
      case "second" if !date => Some(I(d.getSecond)); case "microsecond" if !date => Some(I(d.getNano / 1000))
      case _ => None
    case Took(us) => n match
      case "days" => Some(I(days(us))); case "seconds" => Some(I(us.mod(Day) / Second))
      case "microseconds" => Some(I(us.mod(Second)))
      case _ => None
    case Cls(_, _, has) => has.get(n)
    case _ => None

  def method(v: V, n: String): Option[List[V] => V] = v match
    case At(d, date) => n match
      case "weekday" => Some(_ => I(d.getDayOfWeek.getValue - 1))
      case "isoweekday" => Some(_ => I(d.getDayOfWeek.getValue))
      case "isoformat" => Some(_ => S(ProgTime.show(d, date).replace(' ', 'T')))
      case "strftime" => Some(a => S(write(d, text(a.head))))
      case "toordinal" => Some(_ => I(d.toLocalDate.toEpochDay + 719163))
      case "date" if !date => Some(_ => day(d.toLocalDate))
      case "replace" => Some { args =>
        val a = named("replace", List("year", "month", "day") ++ (if date then Nil else parts)*)(args)
        def of(n: String, was: Int) = a.get(n).fold(was)(int)
        at(dated(LocalDateTime.of(of("year", d.getYear), of("month", d.getMonthValue), of("day", d.getDayOfMonth),
          of("hour", d.getHour), of("minute", d.getMinute), of("second", d.getSecond),
          of("microsecond", d.getNano / 1000) * 1000)), date) }
      case _ => None
    case Took(us) if n == "total_seconds" => Some(_ => F((BigDecimal(us) / 1000000).toDouble))
    case _ => None

  /** whether an operation is of dates at all */
  def takes(a: V, b: V): Boolean = isTime(a) || isTime(b)
  private def isTime(v: V) = v match { case _: At | _: Took => true; case _ => false }

  private def days(us: BigInt): BigInt = floor(us, Day)
  private def floor(a: BigInt, b: BigInt): BigInt =
    if b == 0 then err("division by zero")
    val (q, r) = a /% b
    if r != 0 && (r < 0) != (b < 0) then q - 1 else q
  /** the nearest whole, a half to the even one, as Python divides a timedelta */
  private def near(a: BigInt, b: BigInt): BigInt =
    val q = floor(a, b); val twice = ((a - q * b) * 2).abs.compare(b.abs)
    if twice > 0 || twice == 0 && q.testBit(0) then q + 1 else q

  def binary(op: String, a: V, b: V): V = (op, a, b) match
    case ("+", At(d, date), Took(us)) => moved(d, date, us)
    case ("+", Took(us), At(d, date)) => moved(d, date, us)
    case ("-", At(d, date), Took(us)) => moved(d, date, -us)
    case ("-", At(x, p), At(y, q)) if p == q => Took(BigInt(ChronoUnit.MICROS.between(y, x)))
    case ("+", Took(x), Took(y)) => Took(x + y)
    case ("-", Took(x), Took(y)) => Took(x - y)
    case ("*", Took(x), I(k)) => Took(x * k)
    case ("*", I(k), Took(x)) => Took(x * k)
    case ("*", Took(x), F(k)) => Took((BigDecimal(x) * BigDecimal.exact(k)).setScale(0, RoundingMode.HALF_EVEN).toBigInt)
    case ("*", F(_), Took(_)) => binary(op, b, a)
    case ("/", Took(x), Took(y)) => if y == 0 then err("division by zero") else F(x.toDouble / y.toDouble)
    case ("//", Took(x), Took(y)) => I(floor(x, y))
    case ("%", Took(x), Took(y)) => Took(x - y * floor(x, y))
    case ("//", Took(x), I(k)) => Took(floor(x, k))
    case ("/", Took(x), I(k)) => if k == 0 then err("division by zero") else Took(near(x, k))
    case _ => err(s"`$op` is not defined for ${m.typeName(a)} and ${m.typeName(b)}")

  /** a date moves by whole days, the rest of the period left out, as in Python */
  private def moved(d: LocalDateTime, date: Boolean, us: BigInt): V =
    val by = if date then days(us) * Day else us
    if (by / Day).abs > 4_000_000 then err("date value out of range")
    at(d.plusDays((by / Day).toLong).plusNanos((by % Day).toLong * 1000), date)

  def compare(a: V, b: V): Int = (a, b) match
    case (At(x, p), At(y, q)) if p == q => x.compareTo(y)
    case (Took(x), Took(y)) => x.compare(y)
    case _ => err(s"${m.typeName(a)} and ${m.typeName(b)} are not compared")

  // --- the text of a date, by Python's marks

  def write(d: LocalDateTime, marks: String): String =
    def two(n: Int) = f"$n%02d"
    val twelve = (d.getHour + 11) % 12 + 1
    val out = StringBuilder()
    var i = 0
    while i < marks.length do
      if marks(i) == '%' && i + 1 < marks.length then
        val short = marks(i + 1) == '-' && i + 2 < marks.length
        def num(n: Int) = if short then n.toString else two(n)
        out ++= (marks(if short then i + 2 else i + 1) match
          case 'Y' => d.getYear.toString; case 'y' => two(d.getYear % 100); case 'm' => num(d.getMonthValue)
          case 'd' => num(d.getDayOfMonth); case 'H' => num(d.getHour); case 'I' => num(twelve)
          case 'M' => num(d.getMinute); case 'S' => num(d.getSecond); case 'p' => if d.getHour < 12 then "AM" else "PM"
          case 'B' => ProgTime.months(d.getMonthValue - 1); case 'b' => ProgTime.months(d.getMonthValue - 1).take(3)
          case 'A' => ProgTime.days(d.getDayOfWeek.getValue - 1)
          case 'a' => ProgTime.days(d.getDayOfWeek.getValue - 1).take(3)
          case 'j' => if short then d.getDayOfYear.toString else f"${d.getDayOfYear}%03d"
          case 'F' => d.toLocalDate.toString; case '%' => "%"
          case c => err(s"the mark `%$c` of a date is not known here"))
        i += (if short then 3 else 2)
      else { out += marks(i); i += 1 }
    out.toString

  private def read(s: String, marks: String): LocalDateTime =
    val got = scala.collection.mutable.Map.empty[Char, Int]
    def no = err(s"'$s' does not match '$marks'")
    var (i, k) = (0, 0)
    def digits(most: Int): Int =
      val t = s.drop(k).take(most).takeWhile(_.isDigit)
      if t.isEmpty then no else { k += t.length; t.toInt }
    /** the longest name first: "June" is not "Jun" and an "e" */
    def name(of: Vector[String]): Int =
      val low = s.drop(k).toLowerCase
      of.zipWithIndex.flatMap((n, j) => List(n.toLowerCase, n.toLowerCase.take(3)).map(_ -> j))
        .filter((n, _) => low.startsWith(n)).maxByOption(_._1.length).fold(no) { (n, j) => k += n.length; j + 1 }
    while i < marks.length do
      if marks(i) == '%' && i + 1 < marks.length then
        marks(i + 1) match
          case 'Y' => got('Y') = digits(4)
          case 'y' => val y = digits(2); got('Y') = if y < 69 then 2000 + y else 1900 + y
          case c @ ('m' | 'd' | 'H' | 'I' | 'M' | 'S') => got(c) = digits(2)
          case 'B' | 'b' => got('m') = name(ProgTime.months)
          case 'A' | 'a' => name(ProgTime.days)
          case 'p' => got('p') = name(Vector("AM ", "PM ").map(_.trim))
          case c => err(s"the mark `%$c` of a date is not known here")
        i += 2
      else if marks(i).isWhitespace then { while k < s.length && s(k).isWhitespace do k += 1; i += 1 }
      else if k < s.length && s(k) == marks(i) then { k += 1; i += 1 }
      else no
    if k != s.length then no
    val hour = got.get('I').fold(got.getOrElse('H', 0))(h => h % 12 + (if got.get('p').contains(2) then 12 else 0))
    dated(LocalDateTime.of(got.getOrElse('Y', 1900), got.getOrElse('m', 1), got.getOrElse('d', 1), hour,
      got.getOrElse('M', 0), got.getOrElse('S', 0)))

private[graph] object ProgTime:
  val days = Vector("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
  val months = Vector("January", "February", "March", "April", "May", "June", "July", "August", "September", "October",
    "November", "December")

  private def clock(h: BigInt, m: Int, s: Int, us: Int, hours: String): String =
    hours.format(h.toInt) + f":$m%02d:$s%02d" + (if us == 0 then "" else f".$us%06d")

  def show(d: LocalDateTime, date: Boolean): String =
    f"${d.getYear}%04d-${d.getMonthValue}%02d-${d.getDayOfMonth}%02d" +
      (if date then "" else " " + clock(d.getHour, d.getMinute, d.getSecond, d.getNano / 1000, "%02d"))

  def show(us: BigInt): String =
    val (days, rest, second, micro) = split(us)
    (if days == 0 then "" else s"$days day${if days.abs == 1 then "" else "s"}, ") +
      clock(rest / 60, rest % 60, second, micro, "%d")

  /** days, minutes of the day, seconds of the minute, microseconds of the second: only the days may be negative */
  private def split(us: BigInt): (BigInt, Int, Int, Int) =
    val day = BigInt(86_400_000_000L)
    val rest = us.mod(day)
    ((us - rest) / day, (rest / 60_000_000).toInt, (rest / 1_000_000 % 60).toInt, (rest % 1_000_000).toInt)

  /** as Python shows it inside a list */
  def inner(d: LocalDateTime, date: Boolean): String =
    val day = List(d.getYear, d.getMonthValue, d.getDayOfMonth)
    if date then day.mkString("datetime.date(", ", ", ")")
    else
      val (s, us) = (d.getSecond, d.getNano / 1000)
      (day ++ List(d.getHour, d.getMinute) ++ Option.when(s != 0 || us != 0)(s) ++ Option.when(us != 0)(us))
        .mkString("datetime.datetime(", ", ", ")")
  def inner(us: BigInt): String =
    val (days, rest, second, micro) = split(us)
    val all = List("days" -> days, "seconds" -> BigInt(rest * 60 + second), "microseconds" -> BigInt(micro))
      .collect { case (n, v) if v != 0 => s"$n=$v" }
    s"datetime.timedelta(${if all.isEmpty then "0" else all.mkString(", ")})"
