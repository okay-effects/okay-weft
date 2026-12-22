package weft.organs

import okay.frames.{Choice, Hole, Reading as Frame}
import okay.scala3.*

/** THE MODEL'S ONLY PART: a score for each option of a hole, in the options' order (a log-probability or any score
 * whose difference means doubt). A handler is a model on some host, a rule, a person or a test's oracle */
enum Weigh[X]:
  case Scores(text: String, chosen: Vector[Choice], hole: Hole) extends Weigh[Vector[Double]]

object Weigh:
  def scores[R[_]](text: String, chosen: Vector[Choice], hole: Hole)(using In[Weigh, R]): Vector[Double] ! R =
    perform[Weigh](Scores(text, chosen, hole))

  /** a weigher that is a plain function */
  def handler[R[_], Rest[_], A](f: (String, Vector[Choice], Hole) => Vector[Double])(p: A ! R)(using
      Split[Weigh, R, Rest]): A ! Rest =
    handle(p, Handler.tail[Weigh, Rest, A, A](a => pure(a))([X] => (op: Weigh[X]) => op match
      case Scores(text, chosen, hole) => f(text, chosen, hole)))

/** what was read and how sure: enough to check an answer and to replay a doubt */
final case class Trace(organ: String, version: String, chosen: Vector[Choice], margins: Vector[Double]):
  /** the least sure choice's margin; infinite when nothing was weighed */
  def least: Double = margins.minOption.getOrElse(Double.PositiveInfinity)

enum Reply[D, T, A]:
  /** the meaning, said back in the asker's language, and its exact answer */
  case Answered(term: T, said: String, value: A, trace: Trace)
  /** below the bar: the reading stops at `hole` (not filled) for a person's word */
  case Asked(reading: Frame[D, T], hole: Hole, trace: Trace)
  /** no meaning in the space, or the engine refused */
  case Unread(why: String, trace: Trace)

/** THE BAR: a choice weighed with a margin below it is asked, not taken. Calibrated on the least margin of whole
 * questions, so that stopping at the first doubtful hole is the decision that was calibrated. `words` gives a bar of
 * its own to the readings whose first choice is that word; `margin` is for every other */
final case class Bar(margin: Double, words: Map[String, Double] = Map.empty):
  /** the bar for a reading that has chosen `chosen` */
  def at(chosen: Vector[Choice]): Double = chosen.headOption.flatMap(c => words.get(c.option)).getOrElse(margin)
  /** is a whole reading answered: its least margin reaches the bar of its first word */
  def passes(chosen: Vector[Choice], least: Double): Boolean = least >= at(chosen)

object Bar:
  /** no doubt: every choice is taken */
  val none: Bar = Bar(Double.NegativeInfinity)

  /** THE LOWEST BAR at which the answered are wrong at most `eps` of the time, on `(least margin, was right)` of a
   * calibration set, with one added to both counts (a set of answers all right is not proof). Infinite when no bar
   * does it: then only forced choices are taken. An empirical bound, valid for questions like the calibration's */
  def fit(samples: Seq[(Double, Boolean)], eps: Double): Bar =
    var wrong = 0
    var best = Double.PositiveInfinity
    var answered = 0
    // equal margins are answered or asked together: judge a bar only after the whole group
    val groups = samples.groupBy(_._1).toVector.sortBy(-_._1)
    for (margin, group) <- groups do
      answered += group.size
      wrong += group.count(!_._2)
      if (wrong + 1.0) / (answered + 1.0) <= eps then best = margin
    Bar(best)

  /** A BAR FOR EACH WORD, on `(word, least margin, was right)`: a word that is often misread does not raise the bar of
   * the others. A word with too few samples to hold `eps` (19 right ones at 5%), or none at all, is never answered */
  def perWord(samples: Seq[(String, Double, Boolean)], eps: Double): Bar =
    Bar(Double.PositiveInfinity,
      samples.groupBy(_._1).map((word, of) => word -> fit(of.map(s => (s._2, s._3)), eps).margin))

object Read:
  /** THE OPTION THAT LEAVES THE SPACE: a hole that offers it may be told that the text means none of the others. A
   * reading that takes it is unread, whatever its margin; no term is made of it */
  val other = "other"

  private def trace[D, T, A](o: Installed[D, T, A], f: Frame[D, T]): Trace =
    Trace(o.organ.name, o.organ.version, f.chosen, f.margins)

  /** read on from a reading (a fresh one, or one a person has answered), weighing each hole with a rival */
  def from[D, T, A, R[_]](o: Installed[D, T, A], frame: Frame[D, T], bar: Bar, language: String)(using
      In[Weigh, R]): Reply[D, T, A] ! R =
    frame.hole match
      case None => pure(answered(o, frame, language))
      case Some(h) if h.options.isEmpty =>
        pure(Reply.Unread(s"no option for `${h.name}`", trace(o, frame)))
      case Some(h) if h.options.size == 1 => from(o, frame.chose(h.options.head), bar, language)
      case Some(h) =>
        Weigh.scores[R](frame.text, frame.chosen, h).flatMap { scores =>
          val next = frame.weighed(scores)
          if next.chosen.size == frame.chosen.size then
            pure(Reply.Unread(s"${scores.size} scores for ${h.options.size} options of `${h.name}`", trace(o, frame)))
          else if next.chosen.last.option == other then
            pure(Reply.Unread(s"none of the options of `${h.name}`", trace(o, next)))
          else if next.margins.last < bar.at(next.chosen) then
            pure(Reply.Asked(frame, h, trace(o, next)))
          else from(o, next, bar, language)
        }

  def apply[D, T, A, R[_]](o: Installed[D, T, A], data: D, text: String, bar: Bar, language: String)(using
      In[Weigh, R]): Reply[D, T, A] ! R =
    from(o, Frame(o.organ.space, data, text), bar, language)

  private def answered[D, T, A](o: Installed[D, T, A], f: Frame[D, T], language: String): Reply[D, T, A] =
    f.meaning match
      case None => Reply.Unread("the choices make no term", trace(o, f))
      case Some(t) => o.answer(f.data, t) match
          case Left(why) => Reply.Unread(why, trace(o, f))
          case Right(a) => Reply.Answered(t, o.organ.space.say(f.data, t, language), a, trace(o, f))

  /** CALIBRATE: read every case with no bar, and fit the bar on the least margins. A case the space cannot read
   * whatever the bar is not counted: no bar changes it */
  def calibrate[D, T, A, R[_]](o: Installed[D, T, A], cases: Vector[Case[D, T, A]], eps: Double)(using
      In[Weigh, R]): Bar ! R =
    def go(i: Int, samples: Vector[(Double, Boolean)]): Bar ! R =
      if i == cases.size then pure(Bar.fit(samples, eps))
      else
        val c = cases(i)
        apply[D, T, A, R](o, c.data, c.text, Bar.none, "en").flatMap {
          case Reply.Answered(t, _, _, tr) => go(i + 1, samples :+ ((tr.least, t == c.term)))
          case _ => go(i + 1, samples)
        }
    go(0, Vector.empty)
