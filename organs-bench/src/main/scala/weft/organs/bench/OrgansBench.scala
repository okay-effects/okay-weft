package weft.organs.bench

import _root_.mlx.llm.{Chat, Models}
import okay.effects.json.Json
import okay.frames.{Choice, Hole}
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.app.Open
import weft.models.*
import weft.organs.*
import weft.organs.engines.{Kin, Sums}
import weft.organs.model.ModelWeigh

import java.nio.file.Files

/**
 * THE ORGANS READ BY REAL MODELS: `sbt 'organsBench/run <repo>...'`. For each organ the laws first, then the bar is
 * calibrated on half of the cases and the other half is read with no bar and under it. ORGANS_N cases an organ (240),
 * ORGANS_EPS (0.05)
 */
@main def OrgansBench(repos: String*): Unit =
  val n = sys.env.get("ORGANS_N").flatMap(_.toIntOption).getOrElse(240)
  val eps = sys.env.get("ORGANS_EPS").flatMap(_.toDoubleOption).getOrElse(0.05)

  type App[X] = (Weigh + Tensor + Throws % ShapeError)[X]
  type Below[X] = (Tensor + Throws % ShapeError)[X]
  type Failing[X] = (Throws % ShapeError)[X]

  for repo <- repos do
    val dir = Models.snapshot(repo).getOrElse(sys.error(s"$repo is not in the cache"))
    val chat = Chat.load(dir)
    val family = LmFamily.parse(Files.readString(dir.resolve("config.json")))
    val backend = Open.backend(dir, family)
    val catalog = Catalog.fromDirectory(dir)

    def on[A](p: A ! Below): A =
      run(Throws.run(Tensor.handler[Below, Failing, A](backend)(p))).fold(e => sys.error(e.message), identity)

    val lm = on(family.load[Below](catalog))

    def message(role: String, content: String) = Json.obj("role" -> Json.Str(role), "content" -> Json.Str(content))

    def context(task: String)(text: String, chosen: Vector[Choice], hole: Hole): Vector[Int] =
      val before = chosen.map(c => s"${c.hole}: ${c.option}\n").mkString
      val user = s"$task\nQuestion: $text\n${before}Field: ${hole.name}\nOptions: ${hole.options.mkString(", ")}\n" +
        "Answer with one option and nothing else."
      chat.prompt(Vector(message("system", "You read a question's meaning one field at a time."),
        message("user", user)), Nil, Map("enable_thinking" -> false)).toVector

    def option(o: String): Vector[Int] = chat.tokenizer.encode(o).toVector

    def read[D, T, A](organ: Organ[D, T, A], cases: Vector[Case[D, T, A]], phrasings: Int, task: String): Unit =
      val installed = Installed.install(organ, cases, Seq("en"))
        .fold(b => sys.error(b.take(5).mkString("; ")), identity)

      def weighed[B](p: B ! App): B =
        on(ModelWeigh[App, Below, B](lm)(context(task), option)(p))

      // the phrasings come in turn: split by whole rounds, so both halves hold every phrasing
      val turns = cases.grouped(phrasings).toVector.zipWithIndex
      val calibrationSet = turns.filter(_._2 % 2 == 0).flatMap(_._1)
      val testSet = turns.filter(_._2 % 2 == 1).flatMap(_._1)
      val started = System.nanoTime()
      val bar = weighed(Read.calibrate[D, T, A, App](installed, calibrationSet, eps))

      def count(bar: Bar): (Int, Int, Int, Int) =
        testSet.foldLeft((0, 0, 0, 0)) { case ((right, wrong, asked, unread), c) =>
          weighed(Read[D, T, A, App](installed, c.data, c.text, bar, "en")) match
            case Reply.Answered(t, _, value, _) =>
              if t == c.term then
                assert(value == c.answer, s"${c.text}: $value, not ${c.answer}")
                (right + 1, wrong, asked, unread)
              else (right, wrong + 1, asked, unread)
            case _: Reply.Asked[?, ?, ?] => (right, wrong, asked + 1, unread)
            case _: Reply.Unread[?, ?, ?] => (right, wrong, asked, unread + 1)
        }

      for (label, b) <- Vector("no bar" -> Bar.none, f"bar ${bar.margin}%.2f" -> bar) do
        val (right, wrong, asked, unread) = count(b)
        println(f"$repo%-36s ${organ.name}%-5s $label%-12s of ${testSet.size}: right $right%3d wrong $wrong%3d " +
          f"asked $asked%3d unread $unread%3d")
      println(f"$repo%-36s ${organ.name}%-5s ${(System.nanoTime() - started) / 1e9}%.0f s")

    read(Sums.organ, Sums.cases(n, 7), 12, "An arithmetic question. Say which operation it asks for and on which numbers.")
    read(Kin.organ, Kin.cases(n, 7), 10, "A question about a family. Say which relatives it asks for and of whom.")
    backend.close()
