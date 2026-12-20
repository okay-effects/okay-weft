package weft.app

import okay.effects.json.Json

/** COMPARE (Workshop step 3): a draft against a reference model on a suite, in numbers. A suite is data:
 *
 *   {"cases":[{"prompt":"What is 2+2?","expect":"4"}, ...]}
 *
 * a case passes when the model ends in time and its reply contains `expect` (case-insensitive). Each question is asked in
 * the budgeted child process of `Draft.run`; the draft's model is made once for the whole suite. The diff is what a gate
 * reads: it decides nothing itself. */
object Compare:
  final case class Case(prompt: String, expect: String)
  final case class Result(prompt: String, passed: Boolean, ending: String, millis: Long)
  final case class Score(model: String, results: Vector[Result]):
    def passed: Int = results.count(_.passed)
    def total: Int = results.size
    def millis: Long = results.map(_.millis).sum
  final case class Diff(draft: Score, reference: Score):
    /** the cases the reference answers and the draft does not */
    def regressions: Vector[String] =
      draft.results.zip(reference.results).collect { case (d, r) if r.passed && !d.passed => d.prompt }
    /** the cases the draft answers and the reference does not */
    def gains: Vector[String] =
      draft.results.zip(reference.results).collect { case (d, r) if d.passed && !r.passed => d.prompt }
    def noWorse: Boolean = draft.passed >= reference.passed && regressions.isEmpty
    def toJson: Json =
      def score(s: Score) = Json.obj("model" -> Json.str(s.model), "passed" -> Json.num(s.passed), "total" -> Json.num(s.total),
        "millis" -> Json.num(s.millis))
      Json.obj("draft" -> score(draft), "reference" -> score(reference), "regressions" -> Json.arr(regressions.map(Json.str)*),
        "gains" -> Json.arr(gains.map(Json.str)*), "noWorse" -> Json.bool(noWorse))

  def suite(text: String): Either[String, Vector[Case]] =
    try
      val cs = Json.fromText(text)("cases").list.map(c => Case(c("prompt").string, c("expect").string)).toVector
      if cs.isEmpty then Left("a suite has cases") else Right(cs)
    catch case e: Exception => Left(s"not a suite: ${e.getMessage}")

  def passes(o: Sandbox.Outcome, expect: String): Boolean = o.ok && o.output.toLowerCase.contains(expect.toLowerCase)

  private def ask(model: String, cases: Vector[Case], b: Draft.Budget,
                  launch: (Seq[String], Long) => Sandbox.Outcome): Score =
    Score(model, cases.map { c =>
      val o = launch(Draft.command(model, c.prompt, b), b.seconds * 1000L)
      Result(c.prompt, passes(o, c.expect), o.ending.toString, o.millis) })

  def compare(draftText: String, version: String, reference: String, suiteText: String, b: Draft.Budget = Draft.Budget(),
              launch: (Seq[String], Long) => Sandbox.Outcome = (c, ms) => Sandbox.run(c, ms)): Either[String, Diff] =
    suite(suiteText).flatMap { cases =>
      Draft.withModel(draftText, version) { model =>
        Diff(ask(model, cases, b, launch), ask(reference, cases, b, launch)) } }
