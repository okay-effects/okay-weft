package weft.steps

/** WHAT CHANGES AS THE TEXT GOES ON keeps its one name for who reads it: `c := c - 4`, `moved(c/5 + 3, c -> a)` (what
 * leaves c comes to a). A condition speaks of what a quantity is at its place in the text; `start(c)` is what it was
 * before any change, `now(c)` what it is there, in the question at the end. Which state a step goes on from is thus
 * said by the order, and kept here: each change is a new unknown, `c_after1`, and an equation. The kernel is told of
 * nothing else. */
object Changes:
  final class Unclear(why: String) extends RuntimeException(why, null, false, false)
  private def fail(why: String): Nothing = throw Unclear(why)

  private val made = raw"(.+)_after(\d+)".r
  /** an unknown made here */
  def is(name: String): Boolean = made.matches(name) || name == asked
  /** what is asked, where the question is a sum and not a name */
  val asked = "what_is_asked"
  private def after(name: String, k: Int): String = if k == 0 then name else s"${name}_after$k"

  private val word = raw"[A-Za-z_][A-Za-z_0-9]*"
  /** a number, or a name, `#` before one that is not to be touched: the c of 2c is a name, the c of a2c is not.
   * (No look-behind anywhere in this module: Scala Native's expressions have none) */
  private val part = raw"\d+(?:\.\d+)?|#?$word".r
  private def isName(p: String): Boolean = p.head.isLetter || p.head == '_'
  private val change = raw"(?s)($word)\s*:=\s*(.+)".r
  private val gives = raw"(?s)moved\s*\((.+),\s*($word)\s*->\s*($word)\s*\)".r

  /** the task with every change written out */
  def told(t: Task): Task =
    val names = t.unknowns.map(_.name).toSet
    // how many times each has changed so far
    var times = Map.empty[String, Int].withDefaultValue(0)

    def written(text: String, at: Map[String, Int]): String =
      val chosen = raw"\b(start|now)\s*\(\s*($word)\s*\)".r.replaceAllIn(text, m =>
        val v = m.group(2)
        if names(m.group(1)) then m.matched
        else if !names(v) then fail(s"'$v' is not one of the unknowns (${t.unknowns.map(_.name).mkString(", ")})")
        // the mark keeps it from being taken for the present one
        else if m.group(1) == "start" then s"#$v" else after(v, at(v)))
      part.replaceAllIn(chosen, m => if isName(m.matched) then after(m.matched, at(m.matched)) else m.matched)
        .replace("#", "")

    def spoken(g: Given): Given =
      if !g.says.contains(":=") && !raw"\bmoved\s*\(".r.findFirstIn(g.says).isDefined then
        g.copy(says = written(g.says, times))
      else
        val before = times
        var changed = Set.empty[String]
        def next(v: String, by: String): String =
          if !names(v) then fail(s"'$v' changes and is not one of the unknowns")
          val others = part.findAllIn(by).toSet.filter(changed) - v
          if others.nonEmpty then
            fail(s"\"${g.says}\": is ${others.mkString(", ")} here what it was before or after its change? Say it in " +
              "conditions of their own, in order, or moved(amount, c -> a) where one gives to another")
          val from = before.updated(v, times(v))
          val e = written(by, from)
          times = times.updated(v, times(v) + 1)
          changed += v
          s"${after(v, times(v))} = $e"
        val said = pieces(g.says).map {
          case change(v, by) if !by.contains(":=") => next(v, by)
          case gives(x, from, to) =>
            if from == to then fail(s"\"${g.says}\": who gives and who gets are the same")
            val amount = written(x, times)
            times = times.updated(from, times(from) + 1).updated(to, times(to) + 1)
            changed ++= Set(from, to)
            if !names(from) || !names(to) then fail(s"\"${g.says}\": moved(amount, c -> a) takes two of the unknowns")
            s"${after(from, times(from))} = ${after(from, times(from) - 1)} - ($amount) and " +
              s"${after(to, times(to))} = ${after(to, times(to) - 1)} + ($amount)"
          case p if p.contains(":=") || p.contains("moved") =>
            fail(s"\"$p\": a change is written c := c - 4, or moved(amount, c -> a), and is no part of an \"or\" or " +
              "a \"->\"")
          case p => s"(${written(p, times)})"
        }
        g.copy(says = said.mkString(" and "))

    val givens = t.givens.map(spoken)
    def asked(s: String): String =
      val bare = raw"\b(?:start|now)\s*\([^()]*\)".r.replaceAllIn(s, "")
      part.findAllIn(bare).filter(isName).find(v => times(v) > 0).foreach(v =>
        fail(s"$v changes in the task: is start($v) asked, what it was before, or now($v), what it is at the end?"))
      written(s, times)
    val ask = t.ask match
      case Ask.Find(ns) => Ask.Find(ns.map(asked))
      case Ask.Prove(s) => Ask.Prove(asked(s))
      case Ask.Decide(s) => Ask.Decide(asked(s))
      case Ask.Max(s) => Ask.Max(asked(s))
      case Ask.Min(s) => Ask.Min(asked(s))
    val more = for u <- t.unknowns; k <- 1 to times(u.name) yield
      Unknown(after(u.name, k), s"${u.name} after its change $k", u.integer)
    t.copy(unknowns = (t.unknowns ++ more).distinctBy(_.name), givens = givens, ask = ask)

  /** a reading over the unknowns of another, and the changes of its own */
  def over(t: Task, by: Task): Task =
    val has = by.unknowns.map(_.name).toSet
    t.copy(unknowns = by.unknowns ++ t.unknowns.filter(u => is(u.name) && !has(u.name)))

  /** the parts of a statement, joined by ";", "," or "and" outside brackets */
  private def pieces(text: String): List[String] =
    val out = List.newBuilder[String]
    val at = StringBuilder()
    var depth, i = 0
    def cut() = { if at.toString.trim.nonEmpty then out += at.toString.trim; at.clear() }
    while i < text.length do
      val c = text(i)
      if c == '(' then depth += 1 else if c == ')' then depth -= 1
      val and = depth == 0 && text.startsWith("and", i) && (i == 0 || !text(i - 1).isLetterOrDigit) &&
        (i + 3 >= text.length || !text(i + 3).isLetterOrDigit)
      if and then { cut(); i += 3 }
      else if depth == 0 && (c == ';' || c == ',') then { cut(); i += 1 }
      else { at += c; i += 1 }
    cut()
    out.result()
