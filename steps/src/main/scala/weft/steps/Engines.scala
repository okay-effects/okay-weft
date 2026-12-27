package weft.steps

import okay.proof.{Fns, Formula, Sort, Term}
import okay.proof.Formula.*
import okay.proof.Kernel.Thm
import okay.proof.Term.{D, I, V}

/** WHAT AN ENGINE CAN BE ASKED; the type is that of what it finds */
enum Question[A]:
  /** does `goal` follow from `known`: a proof, or an example against it */
  case Follows(goal: Formula, known: List[Thm]) extends Question[Found]

  /** every value `asked` can have under `known`, as one disjunction proved to be all of them */
  case Every(asked: List[V], known: List[Thm]) extends Question[Thm]

  /** up to `most` examples in which all the facts hold; one at least */
  case Fits(facts: List[Formula], most: Int = 1) extends Question[List[Map[V, Rat]]]

  /** the example in which `of` is the largest, or the smallest, as far as is seen; `from`: one known already */
  case Best(of: Term, larger: Boolean, facts: List[Formula], from: Option[Map[V, Rat]] = None)
      extends Question[Map[V, Rat]]

  /** solutions in real numbers no fraction is, each unknown within an interval */
  case Roots(facts: List[Formula]) extends Question[List[Map[V, Real.Span]]]

enum Found:
  case Proved(thm: Thm)
  case Against(example: Map[V, Rat])

/** AN ENGINE: looks for an answer to the questions it knows. None: it does not know the question, or found nothing;
 * that says nothing of the task. It is trusted for nothing: a proof is a theorem of the kernel, an example is
 * computed */
trait Engine:
  def find[A](q: Question[A]): Option[A]

/** THE ENGINES, in the order they are asked: the first that finds something is believed no more than the last. A new
 * engine is one more in the list */
final class Engines(list: List[Engine]) extends Engine:
  import Question.*
  def find[A](q: Question[A]): Option[A] =
    Engines.stopped()
    list.iterator.flatMap(_.find(q)).nextOption()

  def follows(goal: Formula, known: List[Thm]): Option[Thm] =
    find(Follows(goal, known)).collect { case Found.Proved(t) => t }
  def fits(facts: List[Formula], most: Int = 1): List[Map[V, Rat]] = find(Fits(facts, most)).getOrElse(Nil)

object Engines:
  private val asked = ThreadLocal[() => Unit]()

  /** `body`, `stop` called before each question to the engines and at each place of the tree: it throws where nobody
   * waits for the answer any more. Of this thread alone. A limit in time is not set by it: what is found would depend
   * on the machine */
  def stopping[A](stop: () => Unit)(body: => A): A =
    val outer = asked.get
    asked.set(stop)
    try body finally asked.set(outer)
  private[steps] def stopped(): Unit = Option(asked.get).foreach(_())

  def of(judge: Judge, all: List[V], integers: Set[V], defined: List[Statement.Defined]): Engines =
    val look = Examples(all, integers, defined)
    Engines(List(
      Tree(judge, all, integers, defined),
      look,
      Corners(all, integers, Examples(all, integers, defined, budget = 20_000)),
      Climb(look),
      Real(all)
    ))

  /** `of` better than `n` by `by` at least; by 0: better at all */
  def beyond(of: Term, larger: Boolean, n: Rat, by: BigInt): Formula =
    val whole = !of.free.exists(_.sort == Sort.Dec)
    def number(k: BigInt): Term = if whole then I(k) else D(BigDecimal(k))
    val to = if larger then n + Rat(by) else n - Rat(by)
    val here = if to.whole then of else Term.Ap(if whole then Fns.mul else Fns.dmul, List(number(to.d), of))
    (larger, by == 0) match
      case (true, true) => Lt(number(to.n), here)
      case (true, false) => Le(number(to.n), here)
      case (false, true) => Lt(here, number(to.n))
      case (false, false) => Le(here, number(to.n))

/** FROM AN EXAMPLE TO A BETTER ONE, in steps that double while there is one and halve where there is none. A better one
 * may still be */
final class Climb(look: Examples) extends Engine:
  def find[A](q: Question[A]): Option[A] = q match
    case Question.Best(of, larger, facts, from) =>
      @annotation.tailrec
      def go(at: Map[V, Rat], by: BigInt, rising: Boolean, left: Int): Map[V, Rat] =
        look.value(of, at) match
          case Some(n) if left > 0 => look.find(Engines.beyond(of, larger, n, by) :: facts).headOption match
              case Some(up) => go(up, if rising then by * 2 else by, rising, left - 1)
              case None if by > 1 => go(at, by / 2, rising = false, left - 1)
              case None if by == 1 && at.keysIterator.exists(_.sort != Sort.Int) => go(at, 0, rising = false, left - 1)
              case None => at
          case _ => at
      from.orElse(look.find(facts).headOption).map(go(_, 1, rising = true, 60))
    case _ => None
