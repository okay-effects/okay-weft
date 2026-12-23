package weft.graph.loop

import okay.effects.json.Json
import Json.{arr, num, obj, str}

/** THE LOOP (specs/loop.md §1, §5–§8): model → validate → hypotheses → checks → analysis → answer, a new cycle with an
 * amended model, or an exit. Every step writes its context to a `Store` and later steps read what they need from it.
 *
 * The three things a model may do are in the `Host` (handlers: a real one asks the gateway, a test one is scripted);
 * everything exact (validation, solvers) is code in this file's neighbours. */
final case class Hypothesis(id: String, about: List[String], claim: String, expects: Option[Val])

enum Verdict:
  case Proved(id: String, value: Val, evidence: List[String])
  case Refuted(id: String, witness: String)
  case Failed(id: String, why: String)
  def id: String

enum Analysis:
  case Answer(value: Val, because: List[String])
  /** a valid model, every hypothesis refuted: the causes the analysis names (each is checked at once by the host) */
  case Diagnose(summary: String, causes: List[String])
  case Exit(reason: String)

/** what the loop leaves: the answer or the reason there is none, and the cycles' files */
enum Result:
  case Answered(value: Val, because: List[String], cycles: Int)
  case Exited(reason: String, cycles: Int)

/** where contexts go: a path under the run and a text (a file on disk, or a map in a test) */
trait Store:
  def write(path: String, text: String): Unit
  def read(path: String): Option[String]

/** a store in memory (tests, replay) */
final class Memory extends Store:
  private val m = scala.collection.mutable.LinkedHashMap.empty[String, String]
  def write(path: String, text: String): Unit = m(path) = text
  def read(path: String): Option[String] = m.get(path)
  def files: Map[String, String] = m.toMap

object Store:
  def memory: Memory = new Memory
  def disk(root: java.nio.file.Path): Store = new Store:
    def write(path: String, text: String): Unit =
      val f = root.resolve(path); java.nio.file.Files.createDirectories(f.getParent)
      java.nio.file.Files.writeString(f, text)
    def read(path: String): Option[String] =
      val f = root.resolve(path); Option.when(java.nio.file.Files.exists(f))(java.nio.file.Files.readString(f))

/** the model-backed steps; a handler gives them */
trait Host:
  /** the writer of the model: (system, prose, history) => JSON text */
  def writeModel: Modeller.Writer
  /** the writer told the types its reply may be of; a host that has no grammar ignores them */
  def writeTyped: Modeller.TypedWriter = (s, p, h, _) => writeModel(s, p, h)
  /** hypotheses over a problem class that has no exact solver (the exact classes need none) */
  def hypothesise(p: Problem): List[Hypothesis]
  /** a check by a model of a hypothesis, given its slice (path -> value of the model) */
  def check(h: Hypothesis, slice: Map[String, String]): Verdict
  /** new hypotheses when every one was refuted, told why (each refuted hypothesis with its witness): the fault may
   * be in the hypotheses, not the model (a table's query that misread the question, or its code). None: diagnose */
  def again(p: Problem, refuted: List[(Hypothesis, String)]): List[Hypothesis] = Nil
  /** the small analysis when every hypothesis is refuted: names causes */
  def diagnose(p: Problem, verdicts: List[Verdict]): Analysis
  /** a named cause checked at once; a confirmed one returns the amended model */
  def amend(p: Problem, cause: String): Option[Problem]

object Loop:
  /** `classes`: what the task may be of; `proved`: only an answer a solver proves is wanted */
  def run(id: String, told: String, host: Host, store: Store, maxCycles: Int = 3,
      classes: List[String] = Problem.classes, proved: Boolean = false): Result =
    store.write(s"$id/problem.txt", told)
    // what the writer and the checks read: "200 000" is one number to both
    val prose = Plain.figures(told)
    def cycle(n: Int, amendedFrom: Option[(Problem, String)]): Result =
      val dir = s"$id/cycle-$n"
      // 1. the model, refutably (an amended model is validated the same way)
      val problem: Either[String, Problem] = amendedFrom match
        case Some((p, _)) => Right(p)
        case None => Modeller.buildTyped(prose, host.writeTyped, classes) match
          case Modeller.Outcome.Built(p, tries) => saveTries(store, dir, tries); Right(p)
          case Modeller.Outcome.Unreadable(tries) =>
            saveTries(store, dir, tries)
            Left("the model of the task could not be made valid in " + tries.size + " tries: " + tries.last.errors.mkString("; "))
      problem match
        case Left(why) => finish(store, id, Result.Exited(why, n))
        case Right(p) =>
          store.write(s"$dir/model.json", ModelJson.encode(p).render + amendedFrom.fold("")(a => s"\n// amends: ${a._2}"))
          val issues = Validate.check(p, prose)
          store.write(s"$dir/validate.json", Json.Arr(issues.map(i => str(i.toString)).toVector).render)
          if issues.nonEmpty && amendedFrom.nonEmpty then
            finish(store, id, Result.Exited("the amended model is refuted: " + issues.mkString("; "), n))
          else
            // 2. hypotheses: the exact solver's result where the class has one
            val exact = Solve(p)
            val hyps = exact match
              case Right(s) => List(Hypothesis("h1", List("*"), s"the answer is ${s.answer}", Some(s.answer)))
              // only a proved answer is wanted: none can come of a model's guesses, which take minutes
              case Left(_) if proved => Nil
              case Left(_) => host.hypothesise(p)
            hyps.foreach(h => store.write(s"$dir/hypotheses/${h.id}.json", obj("id" -> str(h.id), "about" -> arr(h.about.map(str)*),
              "claim" -> str(h.claim), "expects" -> h.expects.fold(Json.Null: Json)(e => str(e.toString))).render))
            // 3. checks: a Tool check where a solver proved it, else a model check on the slice
            def checked(hs: List[Hypothesis]) = hs.map { h =>
              val v = (exact, h.expects) match
                case (Right(s), Some(e)) => Verdict.Proved(h.id, e, s.facts)
                case _ => host.check(h, slice(p, h))
              store.write(s"$dir/checks/${h.id}.json", verdictJson(v).render); v }
            val first = checked(hyps)
            // 3b. every hypothesis refuted: once, new ones told why, before the model is doubted (tq8 groupby-L3-s21:
            // the wrong reading's query was refuted, the right one was already computed, and the model was amended)
            val refuted = hyps.zip(first).collect { case (h, Verdict.Refuted(_, w)) => (h, w) }
            val more = if first.nonEmpty && refuted.size == first.size then host.again(p, refuted).map(h =>
              h.copy(id = "r" + h.id.stripPrefix("h"))) else Nil
            more.foreach(h => store.write(s"$dir/hypotheses/${h.id}.json", obj("id" -> str(h.id),
              "about" -> arr(h.about.map(str)*), "claim" -> str(h.claim),
              "expects" -> h.expects.fold(Json.Null: Json)(e => str(e.toString))).render))
            val verdicts = first ++ checked(more)
            // 4. analysis, a step of its own
            val analysis = verdicts.collectFirst { case Verdict.Proved(i, v, ev) => Analysis.Answer(v, i :: ev) }
              .getOrElse(if verdicts.isEmpty then Analysis.Exit(exact.left.toOption.filter(_ => proved)
                .getOrElse("no hypothesis could be made")) else host.diagnose(p, verdicts))
            store.write(s"$dir/analysis.json", analysisJson(analysis).render)
            analysis match
              case Analysis.Answer(v, because) =>
                finish(store, id, Result.Answered(v, because, n), if exact.isRight then "solver" else "model", Some(p))
              case Analysis.Exit(r) => finish(store, id, Result.Exited(r, n), of = Some(p))
              case Analysis.Diagnose(summary, causes) =>
                if n >= maxCycles || causes.isEmpty then finish(store, id, Result.Exited(summary, n))
                else causes.iterator.flatMap(c => host.amend(p, c).map(a => (a, s"$dir/analysis.json#$c"))).nextOption() match
                  case Some(a) => cycle(n + 1, Some(a))
                  case None => finish(store, id, Result.Exited(summary + " (no cause confirmed)", n))
    cycle(1, None)

  /** the part of the model a hypothesis is about: each entry a PATH of the model (`parts[1]`, `ask.what`, a top field),
   * its value as the model's JSON has it; `*` is every top field */
  private def slice(p: Problem, h: Hypothesis): Map[String, String] =
    val (ty, v) = (Problem.typed.ty, Problem.typed.toVal(p))
    val j = ModelJson.encode(p)
    val top = j.record.map(_._1).filterNot(_ == "class")
    val about = if h.about == List("*") then top else h.about
    about.flatMap(a => (for
      at <- Path.parse(a)
      x <- Tree.get(v, at)
      t <- Typing.at(ty, v, at)
    yield a -> Wire.toJson(t, x).render).toOption).toMap ++ j.field("class").map("class" -> _.render)

  private def saveTries(store: Store, dir: String, tries: List[Modeller.Try]): Unit =
    tries.zipWithIndex.foreach((t, i) => store.write(s"$dir/writer/try-${i + 1}.json",
      obj("text" -> str(t.text), "errors" -> arr(t.errors.map(str)*), "analysis" -> str(t.analysis)).render))

  private def verdictJson(v: Verdict): Json = v match
    case Verdict.Proved(i, x, ev) => obj("id" -> str(i), "verdict" -> str("proved"), "value" -> str(x.toString), "evidence" -> arr(ev.map(str)*))
    case Verdict.Refuted(i, w) => obj("id" -> str(i), "verdict" -> str("refuted"), "witness" -> str(w))
    case Verdict.Failed(i, w) => obj("id" -> str(i), "verdict" -> str("failed"), "why" -> str(w))

  private def analysisJson(a: Analysis): Json = a match
    case Analysis.Answer(v, b) => obj("analysis" -> str("answer"), "value" -> str(v.toString), "reads" -> arr(b.map(str)*))
    case Analysis.Diagnose(s, c) => obj("analysis" -> str("diagnose"), "summary" -> str(s), "causes" -> arr(c.map(str)*))
    case Analysis.Exit(r) => obj("analysis" -> str("exit"), "reason" -> str(r))

  /** `by`: what proved the answer, a solver or a model's check of a model's hypothesis */
  private def finish(store: Store, id: String, r: Result, by: String = "", of: Option[Problem] = None): Result =
    store.write(s"$id/result.json", (r match
      case Result.Answered(v, b, n) => obj(Vector("answer" -> str(v.toString), "because" -> arr(b.map(str)*),
        "by" -> str(by), "cycles" -> num(n)) ++ of.map(p => "model" -> ModelJson.encode(p))*)
      case Result.Exited(why, n) =>
        obj(Vector("exit" -> str(why), "cycles" -> num(n)) ++ of.map(p => "model" -> ModelJson.encode(p))*)).render)
    r
