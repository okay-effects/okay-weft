package weft.graph

import okay.effects.json.Json

/** A BOOK AS A SUBSYSTEM (SPEC §17.14): its laws, compiled into a program (okay-prolog), joined and computed by a
 * machine. Nothing of it is known here but its name: a gateway serves a book as an addition to a model,
 * `<model>+<book>`, the model there only reads the question and is asked of the conditions. So the goal is a question
 * in words, and what comes back is a number the book's laws give, with the steps and what was taken to be so, or a
 * REFUSAL: the book does not tell, or tells several values. A model's own words are never taken for the book's.
 *
 * THE BOOKS ARE A SHELF apart from any model, and which of them a question is of the gateway chooses (`+books`): here
 * one instrument stands for all of them, and `about` tells who writes the question what they are of.
 *
 * `ask`: the question to the reply's text, for whoever answers it (a gateway, a test) */
final class BookSystem(val book: String, ask: String => String, about: Vector[(String, String)] = Vector.empty)
    extends Subsystem:
  import BookSystem.*

  val language: Language = Language(name,
    (if about.isEmpty then s"the laws of the book \"$book\", joined and computed exactly by a machine: use it for " +
        s"one quantity of a situation that $book speaks of"
      else s"the laws of a shelf of books (${about.map((n, a) => s"$n: ${a.take(600)}").mkString("; ")}), joined and " +
        "computed exactly by a machine; the right book is found by the question: use it for one quantity of a " +
        "situation that one of them speaks of") +
      ", rather than recalling a formula; the goal is the WHOLE question in words: " +
      "what happens, every given number with its unit, and the one quantity asked for; an earlier result is $id with " +
      "its unit after it; the result is a number in SI units (m, kg, s, N, J, W, V), convert it in a later calc; it " +
      "fails when the book does not tell",
    Writing.Words)

  def check(source: String, inputs: Set[String]): Either[Refusal, Unit] =
    val unknown = id.findAllMatchIn(source).map(_.group(1)).toVector.distinct.filterNot(inputs)
    if unknown.nonEmpty then Left(Refusal.Syntax(s"no value for ${unknown.map("$" + _).mkString(", ")}"))
    else if source.split("\\s+").count(_.exists(_.isLetter)) < 3 then
      Left(Refusal.Syntax("a question in words was expected, with what happens and what is asked"))
    else Right(())

  def run(r: Request): Either[Refusal, Answer] =
    val from = System.nanoTime()
    check(r.source, r.inputs.keySet).flatMap { _ =>
      val question = id.replaceAllIn(r.source, m =>
        java.util.regex.Matcher.quoteReplacement(Datum.show(r.inputs(m.group(1)))))
      scala.util.Try(ask(question)).toEither
        .left.map(e => Refusal.Runtime(s"the book could not be asked: ${e.getMessage}"))
        .flatMap(read)
        .map((value, told) => Answer(value, told, 1, (System.nanoTime() - from) / 1_000_000, Device.Cpu)) }

object BookSystem:
  /** what a plan's `how` and the controller's `do` call it */
  val name: String = "book"
  private val id = """\$([a-z][a-z0-9_]*)""".r

  /** THE GATEWAY'S WORDS, as its door to books writes them: what the book does not tell is marked so before anything
   * else, and is refused whatever follows; the book's answer is its first sentence, with the reasons below */
  private val own = """(?s)^\s*> \*Not from the book [“"][^”"]*[”"](?: \((.*?)\))?: [^\n]*""".r.unanchored
  private val one = ("""^\s*\*\*The ([^*\n]+?) is (-?[0-9.]+)(/[0-9]+)?(?:\*10\^(-?[0-9]+))?""" +
    """(?: ((?:[^,*\n]|\*[^*\n])+?))?(?:, that is (?:[^*\n]|\*[^*\n])*)?\.\*\*""").r.unanchored
  private val several =
    """^\s*\*\*The program gives more than one value for the ((?:[^*\n]|\*[^*\n])+)\.\*\*""".r.unanchored

  def read(reply: String): Either[Refusal, (Datum, String)] = reply match
    case own(why) => Left(Refusal.Unsupported("the book does not tell it" + Option(why).fold("")(w => s": $w")))
    case several(what) =>
      Left(Refusal.Runtime(s"the book gives more than one value for the $what; say more of what happens"))
    case one(_, n, over, power, unit) =>
      val number = BigDecimal(n) / Option(over).fold(BigDecimal(1))(d => BigDecimal(d.drop(1))) *
        BigDecimal(10).pow(Option(power).fold(0)(_.toInt))
      val value = if number.isWhole && number.abs < BigDecimal(10).pow(15) then Datum.Int(number.toBigInt)
        else Datum.Num(number.toDouble)
      val told = reply.linesIterator.map(_.trim).filter(_.nonEmpty).mkString("\n").replace("**", "")
      Right(value -> (Option(unit).fold("")(u => s"in $u. ") + told))
    case _ => Left(Refusal.Runtime(s"the reply is not one a book gives: ${reply.trim.take(120)}"))

  /** books of a gateway, asked by the name it serves them under. What they do not tell the model there would go on to
   * answer by itself, which is not wanted: one token of it is enough to see that */
  def at(endpoint: String, model: String, about: Vector[(String, String)] = Vector.empty): BookSystem =
    val chat = new Chat(endpoint, model)
    BookSystem(model.drop(model.indexOf('+') + 1), q => chat.ask("Answer by the book.", q, 1)._1, about)

  /** what stands on a gateway's shelf (`GET /v1/books`), each book with what it is about */
  def shelf(reply: String): Vector[(String, String)] =
    Json.fromText(reply)("data").list.toVector.map(b => b("id").string -> b("about").string)

  /** `ORCH_BOOKS="<endpoint>"`: every book of that gateway's shelf, read by the model it has loaded;
   * `ORCH_BOOKS="<endpoint> <model>+<book>+…"`: these books, or this model to read them (`+books`: the shelf). None, an
   * empty shelf, a gateway that does not answer: there is no such instrument */
  def configured: Option[BookSystem] = sys.env.get("ORCH_BOOKS").flatMap(of(_, e => Post.get(e + "/v1/books")))
  def of(setting: String, get: String => String): Option[BookSystem] =
    setting.trim.split("\\s+") match
      case Array(e) if e.nonEmpty => of(s"$e +$Shelf", get)
      case Array(e, m) if m.contains('+') =>
        val all = scala.util.Try(shelf(get(e))).fold({ why =>
          System.err.println(s"no books: the shelf of $e could not be read: ${why.getMessage}")
          Vector.empty[(String, String)] }, identity)
        val names = m.split('+').drop(1).toSet
        val here = if names(Shelf) then all else all.filter((n, _) => names(n))
        Option.when(here.nonEmpty)(at(e, m, here))
      case _ => None
  private val Shelf = "books"
