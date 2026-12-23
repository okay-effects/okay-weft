package weft.abilities

import okay.effects.json.Json

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardOpenOption}
import java.time.{LocalDate, ZoneOffset}

/** ONE USE, as it is counted (specs/abilities.md §4.2): which calculator, how it was asked, how it ended, how long it
 * took, by which client. Never a word of the message.
 *
 * `calculator` is empty for a message as a whole: that it was looked at, and what came of it. */
final case class Use(calculator: String, how: Use.How, end: Use.End, millis: Long,
    at: Long = System.currentTimeMillis, client: String = "")

object Use:
  enum How:
    /** a message looked at before the model answers it */
    case Message
    /** for all a message asks; for a part of it */
    case Whole, Part
    /** by the model itself, in the middle of its answer (or by an MCP client) */
    case Asked
  enum End:
    /** of a message: it needs no calculator; it was answered whole; something was computed for the model */
    case Nothing, Answer, Findings
    /** of a calculator: it gave the result; it refused and a program computed instead; nothing was computed */
    case Answered, Program, Refused

  def json(u: Use): Json = Json.obj("at" -> Json.num(u.at), "calculator" -> Json.Str(u.calculator),
    "how" -> Json.Str(u.how.toString.toLowerCase), "end" -> Json.Str(u.end.toString.toLowerCase),
    "millis" -> Json.num(u.millis), "client" -> Json.Str(u.client))
  def read(line: String): Option[Use] = scala.util.Try {
    val j = Json.fromText(line)
    def number(key: String) = j(key) match { case Json.Num(n) => n.toLong; case other => sys.error(other.render) }
    for
      how <- How.values.find(_.toString.equalsIgnoreCase(j("how").string))
      end <- End.values.find(_.toString.equalsIgnoreCase(j("end").string))
    yield Use(j("calculator").string, how, end, number("millis"), number("at"), j("client").string)
  }.toOption.flatten

/** THE USES KEPT, a line each in `usage.jsonl` beside the calculators. Only what was added is read again */
final class Usage(root: Path):
  private val file = root.resolve("usage.jsonl")
  private var upTo = 0L
  private var known = Vector.empty[Use]

  def add(u: Use): Unit = synchronized {
    Files.createDirectories(root)
    Files.write(file, (Use.json(u).render + "\n").getBytes(UTF_8), StandardOpenOption.CREATE, StandardOpenOption.APPEND)
    ()
  }

  def all: Vector[Use] = synchronized {
    val size = if Files.exists(file) then Files.size(file) else 0L
    if size < upTo then { upTo = 0; known = Vector.empty }
    if size > upTo then
      val in = java.io.RandomAccessFile(file.toFile, "r")
      val added = new Array[Byte]((size - upTo).toInt)
      try { in.seek(upTo); in.readFully(added) } finally in.close()
      // a line another process is still writing is read the next time
      val whole = added.lastIndexOf('\n'.toByte) + 1
      known = known ++ String(added, 0, whole, UTF_8).linesIterator.flatMap(Use.read)
      upTo += whole
    known
  }

object Usage:
  /** days told one by one */
  val days = 30

  /** how far this machine's clock is from UTC, now */
  private def offset(now: Long): Long =
    math.round((weft.graph.Now.local.toEpochSecond(ZoneOffset.UTC) * 1000 - now) / 60000.0) * 60000
  private def day(at: Long, offset: Long): LocalDate =
    LocalDate.ofEpochDay(Math.floorDiv(at + offset, 24L * 60 * 60 * 1000))

  private def median(xs: Vector[Long]): Long = if xs.isEmpty then 0 else xs.sorted.apply(xs.size / 2)
  private def count(us: Vector[Use])(is: Use => Boolean) = Json.num(us.count(is).toLong)
  private def daily(us: Vector[Use], today: LocalDate, offset: Long): Json =
    val by = us.groupBy(u => day(u.at, offset)).map((d, xs) => d -> xs.size)
    Json.Arr((days - 1 to 0 by -1).toVector.map(n => Json.num(by.getOrElse(today.minusDays(n), 0).toLong)))

  /** the uses of one calculator: how often, how they ended, the usual time, the last, each of the last days, by whom */
  def of(us: Vector[Use], now: Long = System.currentTimeMillis): Json =
    val shift = offset(now)
    Json.obj("uses" -> Json.num(us.size.toLong),
      "answered" -> count(us)(_.end == Use.End.Answered), "program" -> count(us)(_.end == Use.End.Program),
      "refused" -> count(us)(_.end == Use.End.Refused), "whole" -> count(us)(_.how == Use.How.Whole),
      "part" -> count(us)(_.how == Use.How.Part), "asked" -> count(us)(_.how == Use.How.Asked),
      "millis" -> Json.num(median(us.map(_.millis))), "last" -> Json.num(us.map(_.at).maxOption.getOrElse(0L)),
      "days" -> daily(us, day(now, shift), shift), "clients" -> clients(us))

  /** the messages looked at: how many needed nothing, were answered whole, had something computed; what a look cost */
  def messages(all: Vector[Use], now: Long = System.currentTimeMillis): Json =
    val us = all.filter(_.how == Use.How.Message)
    val shift = offset(now)
    def times(end: Use.End) = Json.num(median(us.filter(_.end == end).map(_.millis)))
    Json.obj("looked" -> Json.num(us.size.toLong), "nothing" -> count(us)(_.end == Use.End.Nothing),
      "answer" -> count(us)(_.end == Use.End.Answer), "findings" -> count(us)(_.end == Use.End.Findings),
      "nothing_millis" -> times(Use.End.Nothing), "answer_millis" -> times(Use.End.Answer),
      "findings_millis" -> times(Use.End.Findings), "since" -> Json.num(us.map(_.at).minOption.getOrElse(0L)),
      "days" -> daily(us, day(now, shift), shift), "clients" -> clients(us))

  /** the products asked from, an agent's session left out, the most frequent first */
  private def clients(us: Vector[Use]): Json = Json.Arr(us.groupBy(_.client.takeWhile(_ != '@')).toVector
    .sortBy((name, xs) => (-xs.size, name)).take(8)
    .map((name, xs) => Json.obj("client" -> Json.Str(name), "uses" -> Json.num(xs.size.toLong))))
