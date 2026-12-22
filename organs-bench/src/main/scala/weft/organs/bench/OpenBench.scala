package weft.organs.bench

import okay.scala3.*
import weft.organs.*
import weft.organs.engines.{Authoring, Grown, Kin}
import weft.organs.model.ModelWeigh

import java.nio.file.{Files, Path}

/**
 * `other` AND A BAR FOR EACH WORD (specs/organs.md §18): the grown organ, closed and open, read once with no bar;
 * every bar is then applied to what was read. Questions: the old and the new relations (calibration and test share
 * phrasings, not names), questions outside the organ (calibration and test share neither), and the new relations put
 * to the organ before it grew. `sbt 'organsBench/runMain weft.organs.bench.OpenBench <file> <reader repo>...'`
 */
@main def OpenBench(file: String, repos: String*): Unit =
  val (learned, refused) = Grown.load(Files.readString(Path.of(file)))
  require(refused.isEmpty, refused.mkString("; "))
  val eps = sys.env.get("ORGANS_EPS").flatMap(_.toDoubleOption).getOrElse(0.05)

  val names = Vector("Anna", "Boris", "Vera", "Gleb", "Dina", "Egor", "Ivan", "Olga", "Petr", "Maria", "John", "David",
    "Sarah", "Michael", "Laura", "James", "Emma", "Daniel", "Linda", "Robert", "Alice", "George", "Helen", "Kevin",
    "Nancy", "Oscar", "Paul", "Rachel", "Simon", "Victor", "Zoe", "Mark", "Nina", "Igor", "Lena", "Oleg", "Irina",
    "Anton", "Sofia", "Lev")
  val family: Kin.Family =
    val renamed = names.indices.map(i => s"p$i" -> names(i)).toMap
    Authoring.family(names.size, scala.util.Random(5)).map((a, b) => renamed(a) -> renamed(b))

  type C = Case[Kin.Family, Kin.Term, Vector[String]]
  val (perCalibration, perTest) = (32, 8)
  /** for each word, distinct texts: the first for the calibration, the next for the test */
  def split(cases: Vector[C]): (Vector[C], Vector[C]) =
    val byWord = cases.distinctBy(_.text).groupBy(_.term.relation).toVector.sortBy(_._1).map(_._2)
    (byWord.flatMap(_.take(perCalibration)), byWord.flatMap(_.slice(perCalibration, perCalibration + perTest)))
  val (oldCalibration, oldTest) = split(Kin.cases(6000, 7, family))
  val (newCalibration, newTest) = split(Grown.cases(learned, 6000, 11, family))

  def outside(phrasings: Vector[String], n: Int): Vector[String] =
    val random = scala.util.Random(13)
    Vector.tabulate(n)(i => phrasings(i % phrasings.size).replace("{x}", names(random.nextInt(names.size))))
  val outsideCalibration = outside(Vector("Where was {x} born?", "How old is {x}?", "What does {x} do for a living?",
    "What is {x}'s favourite food?", "Does {x} have a dog?", "Сколько лет человеку по имени {x}?",
    "When is {x}'s birthday?", "Who are {x}'s neighbours?", "Who is {x}'s boss?", "Who are {x}'s friends?"), 80)
  val outsideTest = outside(Vector("What colour are {x}'s eyes?", "Which school did {x} go to?", "Who is {x}'s doctor?",
    "Где живёт {x}?", "Who does {x} play tennis with?", "How tall is {x}?", "Who taught {x} to drive?",
    "What car does {x} own?"), 40)

  /** what a reading with no bar gave: the word chosen, the least margin, whether the term was the meant one; none
   * when the reading declined */
  final case class Got(word: String, least: Double, right: Boolean)

  for repo <- repos do
    val host = Host(repo)
    def weighed[B](task: String)(p: B ! host.App): B =
      host.on(ModelWeigh[host.App, host.Below, B](host.lm)(host.context(task), host.option)(p))
    val closedTask = "A question about a family. Say which relatives it asks for and of whom."
    val openTask = closedTask + " The relation is `other` when the question asks for none of the listed ones."

    for (stage, organ0, open0, inCalibration) <- Vector(
        ("before", Kin.organ, Grown.organ(Vector.empty, open = true), oldCalibration),
        ("after", Grown.organ(learned), Grown.organ(learned, open = true), oldCalibration ++ newCalibration));
        (kind, organ, task) <- Vector(("closed", organ0, closedTask), ("open", open0, openTask))
    do
      val started = System.nanoTime()
      val installed = Installed.install(organ, Kin.cases(40, 1), Seq("en")).fold(b => sys.error(b.mkString("; ")), identity)
      def read(text: String, meant: Option[Kin.Term]): Option[Got] =
        weighed(task)(Read[Kin.Family, Kin.Term, Vector[String], host.App](installed, family, text, Bar.none, "en")) match
          case Reply.Answered(t, _, _, trace) =>
            Some(Got(trace.chosen.head.option, trace.least, meant.contains(t)))
          case _ => None

      val inside = inCalibration.map(c => read(c.text, Some(c.term))).flatten
      val beyond = outsideCalibration.map(read(_, None)).flatten
      val samples = (inside ++ beyond).map(g => (g.word, g.least, g.right))
      val global = Bar.fit(samples.map(s => (s._2, s._3)), eps)
      val perWord = Bar.perWord(samples, eps)
      // the old way, for comparison: one bar, calibrated on questions of the organ's own alone
      val old = Bar.fit(inside.map(g => (g.least, g.right)), eps)

      val sets = Vector("old" -> oldTest.map(c => read(c.text, Some(c.term)))) ++
        (if stage == "after" then Vector("new" -> newTest.map(c => read(c.text, Some(c.term))))
         else Vector("unoffered" -> newTest.map(c => read(c.text, None)))) ++
        Vector("outside" -> outsideTest.map(read(_, None)))

      println(f"$repo $stage $kind: global bar ${global.margin}%.2f, words with a bar of their own " +
        f"${perWord.words.count(!_._2.isInfinite)} of ${perWord.words.size}, ${(System.nanoTime() - started) / 1e9}%.0f s")
      for (label, bar) <- Vector("no bar" -> Bar.none, "one, own only" -> old, "one" -> global, "per word" -> perWord) do
        val line = sets.map { (name, got) =>
          val answered = got.flatten.filter(g => g.least >= bar.words.getOrElse(g.word, bar.margin))
          f"$name ${answered.count(_.right)}%3d/${answered.count(!_.right)}%3d of ${got.size}%3d" }
        println(f"  $stage%-6s $kind%-6s $label%-14s ${line.mkString("   ")}")
    host.close()
