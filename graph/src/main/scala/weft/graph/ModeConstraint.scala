package weft.graph

/** THE CONSTRAINT OF ANY GRAMMAR MODE (SPEC §17.6): a token is allowed when its text walks the mode on, a stop when the
 * text may end. A type's grammar (`loop.SchemaMode`, asked by name `schema` with the type as its kind) decodes so. */
final class ModeConstraint(text: Int => String, stops: Set[Int], start: GrammarMode)
    extends weft.Constraint:
  private var mode: GrammarMode = start
  private val cache = scala.collection.mutable.HashMap.empty[Int, String]
  private def chars(t: Int): String = cache.getOrElseUpdate(t, try text(t) catch case _: Exception => "")
  private def through(t: Int): Option[GrammarMode] =
    val s = chars(t)
    if s.isEmpty then None else s.foldLeft(Option(mode))((m, c) => m.flatMap(_.next(c)))
  def allows(t: Int): Boolean = if stops.contains(t) then mode.done else through(t).isDefined
  def commit(t: Int): Unit = if !stops.contains(t) then through(t).foreach(m => mode = m)
  def complete: Boolean = mode.done
