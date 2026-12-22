package weft.organs.bench

import okay.scala3.*
import weft.organs.*
import weft.organs.engines.{Grown, Kin}
import weft.organs.model.ModelWeigh

import java.nio.file.{Files, Path}

/**
 * THE GROWN ORGAN, READ (specs/organs.md §16): the relations a model wrote, loaded through their gate and offered to a
 * reader. Questions about the new relations are read by the engine before growth and after; the old questions too, to
 * see what more options cost. `sbt 'organsBench/runMain weft.organs.bench.GrownBench <file> <reader repo>...'`
 */
@main def GrownBench(file: String, repos: String*): Unit =
  val (learned, refused) = Grown.load(Files.readString(Path.of(file)))
  refused.foreach(r => println(s"refused on load — $r"))
  println(s"grown by ${learned.map(_.relation.name).mkString(", ")}")
  val eps = sys.env.get("ORGANS_EPS").flatMap(_.toDoubleOption).getOrElse(0.05)

  for repo <- repos do
    val host = Host(repo)

    val old = Kin.cases(240, 7)
    val fresh = Grown.cases(learned, 240, 11)
    def installed(organ: Organ[Kin.Family, Kin.Term, Vector[String]], cases: Vector[Case[Kin.Family, Kin.Term, Vector[String]]]) =
      Installed.install(organ, cases, Seq("en")).fold(b => sys.error(b.take(5).mkString("; ")), identity)
    val before = installed(Kin.organ, old)
    val after = installed(Grown.organ(learned), old ++ fresh)

    def weighed[B](p: B ! host.App): B =
      host.on(ModelWeigh[host.App, host.Below, B](host.lm)(
        host.context("A question about a family. Say which relatives it asks for and of whom."), host.option)(p))

    /** calibration and test by whole rounds of the phrasings */
    def halves[A](cases: Vector[A], round: Int): (Vector[A], Vector[A]) =
      val rounds = cases.grouped(round).toVector.zipWithIndex
      (rounds.filter(_._2 % 2 == 0).flatMap(_._1), rounds.filter(_._2 % 2 == 1).flatMap(_._1))
    val (oldCalibration, oldTest) = halves(old, 10)
    val (newCalibration, newTest) = halves(fresh, math.max(1, learned.size * 2))

    for (label, organ, calibration) <- Vector(("before", before, oldCalibration),
        ("after", after, oldCalibration ++ newCalibration)) do
      val bar = weighed(Read.calibrate[Kin.Family, Kin.Term, Vector[String], host.App](organ, calibration, eps))
      for (set, test) <- Vector("old questions" -> oldTest, "new questions" -> newTest) do
        for (which, b) <- Vector("no bar" -> Bar.none, f"bar ${bar.margin}%.2f" -> bar) do
          val (right, wrong, asked) = test.foldLeft((0, 0, 0)) { case ((right, wrong, asked), c) =>
            weighed(Read[Kin.Family, Kin.Term, Vector[String], host.App](organ, c.data, c.text, b, "en")) match
              case Reply.Answered(t, _, _, _) if t == c.term => (right + 1, wrong, asked)
              case _: Reply.Answered[?, ?, ?] => (right, wrong + 1, asked)
              case _ => (right, wrong, asked + 1)
          }
          println(f"$repo%-34s $label%-6s $set%-13s $which%-10s of ${test.size}%3d: right $right%3d wrong $wrong%3d asked $asked%3d")
    host.close()
