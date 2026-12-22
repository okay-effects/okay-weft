package weft.organs.engines

import okay.calc.{Expr, Rational}
import okay.frames.{Choice, Hole, Space}
import weft.organs.{Case, Organ}

/** ARITHMETIC ON THE NUMBERS A TEXT WRITES: which operation, what on the left, what on the right. The reading is the
 * model's; the value is okay-calc's, exact */
object Sums:
  val operations: Vector[String] = Vector("add", "subtract", "multiply", "divide")
  private val signs = Map("add" -> "+", "subtract" -> "-", "multiply" -> "*", "divide" -> "/")
  private val commutative = Set("add", "multiply")

  final case class Term(op: String, left: Int, right: Int)

  object Term:
    /** one meaning, one term: the operands of a commutative operation in order of size */
    def of(op: String, left: Int, right: Int): Term =
      if commutative(op) && left > right then Term(op, right, left) else Term(op, left, right)

  def numbers(text: String): Vector[String] = "\\d+".r.findAllIn(text).toVector.distinct

  object Meanings extends Space[Unit, Term]:
    def name = "sums"
    def next(data: Unit, text: String, chosen: Vector[Choice]) = chosen.size match
      case 0 => Some(Hole("operation", operations))
      case 1 => Some(Hole("first number", numbers(text)))
      case 2 => Some(Hole("second number", numbers(text).filterNot(_ == chosen(1).option)))
      case _ => None
    def assemble(data: Unit, chosen: Vector[Choice]) = chosen.map(_.option) match
      case Vector(op, l, r) => for a <- l.toIntOption; b <- r.toIntOption yield Term.of(op, a, b)
      case _ => None
    def path(data: Unit, t: Term) =
      Vector(Choice("operation", t.op), Choice("first number", t.left.toString),
        Choice("second number", t.right.toString))
    def say(data: Unit, t: Term, language: String) = s"${t.left} ${signs(t.op)} ${t.right}"
    def parse(data: Unit, words: String, language: String) = words match
      case s"$l $sign $r" =>
        for op <- signs.collectFirst { case (op, `sign`) => op }; a <- l.toIntOption; b <- r.toIntOption
        yield Term.of(op, a, b)
      case _ => None

  def answer(data: Unit, t: Term): Either[String, Rational] =
    Expr.parse(Meanings.say(data, t, "en")).flatMap(Expr.eval(_, Map.empty)).map(_._1)

  val organ: Organ[Unit, Term, Rational] = Organ("sums", "1", Meanings, answer)

  /** how each operation is asked: {a} and {b} stand for the left and the right operand of the term */
  private val phrasings: Vector[(String, String)] = Vector(
    "add" -> "What is {a} plus {b}?",
    "add" -> "I had {a} coins and got {b} more. How many now?",
    "add" -> "Сколько будет, если к {a} прибавить {b}?",
    "subtract" -> "What is left if you take {b} away from {a}?",
    "subtract" -> "How much more is {a} than {b}?",
    "subtract" -> "Из {a} вычли {b}. Сколько осталось?",
    "multiply" -> "What do {a} tickets cost at {b} each?",
    "multiply" -> "What is {a} times {b}?",
    "multiply" -> "Сколько всего ног у {a} столов по {b} ножек?",
    "divide" -> "Split {a} sweets equally among {b} children. How many each?",
    "divide" -> "How many times does {b} go into {a}?",
    "divide" -> "Раздели {a} на {b}.")

  /** `n` questions with their meanings, the phrasings in turn; the same `seed`, the same questions */
  def cases(n: Int, seed: Int): Vector[Case[Unit, Term, Rational]] =
    val random = scala.util.Random(seed)
    Vector.tabulate(n) { i =>
      val (op, words) = phrasings(i % phrasings.size)
      val b = 2 + random.nextInt(19)
      val a = b * (2 + random.nextInt(9)) + (if op == "divide" then 0 else 1 + random.nextInt(b))
      val term = Term.of(op, a, b)
      val text = words.replace("{a}", a.toString).replace("{b}", b.toString)
      Case((), text, term, answer((), term).fold(e => sys.error(e), identity))
    }
