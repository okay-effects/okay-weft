package weft.graph

import weft.Constraint

/** THE CHOICE'S GRAMMAR (SPEC §17.6): a reader answers with one of a finite set of symbols - the options of its
 * schema - and nothing else, so its answer is a symbol of the formal side, not free text a later step must
 * interpret. A prefix is kept while some option starts with it; the text may end where an option is complete (one
 * option may be the beginning of another: `yes` and `yes-no`).
 *
 * A `Mode` is a state; `next` moves it by one character or says the character is impossible; `done` says an option is
 * complete.
 */
object OptionsGrammar:
  sealed trait Mode extends GrammarMode:
    def next(c: Char): Option[Mode]
    override def done: Boolean = false

  /** the options still possible after `prefix` */
  private final case class Walk(prefix: String, options: Vector[String]) extends Mode:
    def next(c: Char): Option[Mode] =
      val p = prefix + c
      if options.exists(_.startsWith(p)) then Some(Walk(p, options)) else None
    override def done: Boolean = options.contains(prefix)

  def start(options: Vector[String]): Mode = Walk("", options.filter(_.nonEmpty).distinct)

/** The constraint of a reader's decoding: only an option of its schema can be said, and a stop only when one is
 * complete. */
final class OptionsConstraint(text: Int => String, stops: Set[Int], options: Vector[String]) extends Constraint:
  private var mode: OptionsGrammar.Mode = OptionsGrammar.start(options)
  private val cache = scala.collection.mutable.HashMap.empty[Int, String]
  private def chars(t: Int): String = cache.getOrElseUpdate(t, try text(t) catch case _: Exception => "")

  private def through(t: Int): Option[OptionsGrammar.Mode] =
    val s = chars(t)
    if s.isEmpty then None
    else s.foldLeft(Option(mode))((m, c) => m.flatMap(_.next(c)))

  def allows(t: Int): Boolean = if stops.contains(t) then mode.done else through(t).isDefined
  def commit(t: Int): Unit = if !stops.contains(t) then through(t).foreach(m => mode = m)
  def complete: Boolean = mode.done
