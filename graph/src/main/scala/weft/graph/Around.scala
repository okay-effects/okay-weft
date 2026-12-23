package weft.graph

import scala.util.matching.Regex

/** A PATTERN WITH WHAT MAY STAND BESIDE IT: `before` and `after` see the character next to a match (none at an edge). In
 * place of `(?<!…)` and `(?!…)`, which Scala Native's regular expressions refuse when the pattern is made. The match is
 * the pattern's own, greedy one: `after` does not make it try a shorter one */
final class Around(pattern: Regex, before: Char => Boolean = _ => true, after: Char => Boolean = _ => true):
  /** each match with where it begins and ends in `text` */
  def all(text: String): Vector[(Regex.Match, Int, Int)] =
    val found = Vector.newBuilder[(Regex.Match, Int, Int)]
    var at = 0
    while at <= text.length do
      pattern.findFirstMatchIn(text.substring(at)) match
        case None => at = text.length + 1
        case Some(m) =>
          val (from, to) = (at + m.start, at + m.end)
          if to > from && (from == 0 || before(text.charAt(from - 1))) && (to == text.length || after(text.charAt(to)))
          then { found += ((m, from, to)); at = to }
          else at = from + 1
    found.result()

  def in(text: String): Boolean = all(text).nonEmpty

  /** `text` with each match replaced */
  def replace(text: String, by: String): String =
    val out = new java.lang.StringBuilder
    val end = all(text).foldLeft(0) { case (at, (_, from, to)) => out.append(text, at, from).append(by); to }
    out.append(text, end, text.length).toString

object Around:
  /** a whole word: no letter, digit or `_` beside it */
  def word(pattern: String): Around =
    def edge(c: Char) = !c.isLetterOrDigit && c != '_'
    Around(pattern.r, edge, edge)
