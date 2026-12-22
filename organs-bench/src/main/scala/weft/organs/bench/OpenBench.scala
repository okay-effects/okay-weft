package weft.organs.bench

import okay.scala3.*
import weft.organs.*
import weft.organs.engines.{Authoring, Grown, Kin}
import weft.organs.model.ModelWeigh

import java.nio.file.{Files, Path}

/**
 * `other` AND A BAR FOR EACH WORD (specs/organs.md §18–§19): the grown organ, open, read once with no bar; every
 * calibration is then applied to what was read. Questions: the old and the new relations (calibration and test share
 * phrasings, not names; the calibration has two more phrasings a word), questions outside the organ, far and near
 * (calibration and test share neither), and the new relations put to the organ before it grew. What was misread is
 * printed by word: what was asked → what was read.
 * `sbt 'organsBench/runMain weft.organs.bench.OpenBench <file> <reader repo>...'`
 */
@main def OpenBench(file: String, repos: String*): Unit =
  // `reference`: every relation of `Authoring`'s list as its hidden rules (the questions no organ offers yet)
  val (learned, refused) =
    if file != "reference" then Grown.load(Files.readString(Path.of(file)))
    else
      val (no, yes) = Authoring.relations.map(r => Grown.install(r.name, r.reference.replaceAll("\n\\s+", "\n")))
        .partitionMap(identity)
      (yes, no)
  require(refused.isEmpty, refused.mkString("; "))
  val eps = sys.env.get("ORGANS_EPS").flatMap(_.toDoubleOption).getOrElse(0.05)
  // ORGANS_LINES=off: the words alone, as §18–§19 read them
  val lines = if sys.env.get("ORGANS_LINES").contains("off") then Map.empty[String, String]
    else Grown.lines ++ learned.map(l => l.word -> l.line)
  val stages = sys.env.getOrElse("OPEN_STAGES", "before,after").split(",").toSet
  // the calibration's extra phrasings are kept by the list's word; a grown word may be named otherwise
  val canonical = learned.map(l => l.word -> Authoring.relations.find(_.name == l.intent).get.words).toMap

  val names = Vector("Anna", "Boris", "Vera", "Gleb", "Dina", "Egor", "Ivan", "Olga", "Petr", "Maria", "John", "David",
    "Sarah", "Michael", "Laura", "James", "Emma", "Daniel", "Linda", "Robert", "Alice", "George", "Helen", "Kevin",
    "Nancy", "Oscar", "Paul", "Rachel", "Simon", "Victor", "Zoe", "Mark", "Nina", "Igor", "Lena", "Oleg", "Irina",
    "Anton", "Sofia", "Lev")
  val family: Kin.Family =
    val renamed = names.indices.map(i => s"p$i" -> names(i)).toMap
    Authoring.family(names.size, scala.util.Random(5)).map((a, b) => renamed(a) -> renamed(b))

  type C = Case[Kin.Family, Kin.Term, Vector[String]]
  val (perBefore, perMore, perTest) = (32, 96, 8)

  /** two more ways to ask for each word, for the calibration alone: more texts of one phrasing are little evidence */
  val more: Map[String, Vector[String]] = Map(
    "parents" -> Vector("Who is {x}'s mum and who is the dad?", "Whose son or daughter is {x}?"),
    "children" -> Vector("Who are {x}'s kids?", "Кого родил человек по имени {x}?"),
    "grandparents" -> Vector("Who are {x}'s grandparents?", "Как зовут бабушку и дедушку? Речь о {x}."),
    "grandchildren" -> Vector("Who are {x}'s grandkids?", "Кто внуки? Речь о {x}."),
    "siblings" -> Vector("Who are {x}'s brothers and sisters?", "Кто братья и сёстры? Человека зовут {x}."),
    "ancestors" -> Vector("Who are all of {x}'s forebears?", "Назови всех предков. Речь о {x}."),
    "descendants" -> Vector("Name everyone descended from {x}.", "Кто потомки? Человека зовут {x}."),
    "great-grandparents" -> Vector("Name {x}'s great-grandparents.", "Who were the parents of {x}'s grandparents?"),
    "co-parents" -> Vector("Who had a child with {x}?", "С кем у человека по имени {x} общие дети?"),
    "full siblings" -> Vector("Name the full brothers and sisters of {x}.", "Who has exactly {x}'s two parents?"),
    "half siblings" -> Vector("Name {x}'s half-siblings.", "У кого с человеком по имени {x} только один общий родитель?"),
    "uncles and aunts" -> Vector("Name {x}'s uncles and aunts.", "Who are the brothers and sisters of {x}'s parents?"),
    "cousins" -> Vector("Name the cousins of {x}.", "Кто двоюродные братья и сёстры? Речь о {x}."),
    "step-parents" -> Vector("Name {x}'s step-parents.", "Есть ли отчим или мачеха у человека по имени {x}?"),
    "parents-in-law" -> Vector("Name {x}'s parents-in-law.", "Who are the parents of {x}'s partner?"),
    "childless descendants" -> Vector("Which descendants of {x} never had children?",
      "Кто из потомков человека по имени {x} бездетен?"),
    "founding ancestors" -> Vector("Name the earliest known ancestors of {x}.", "Who started the line {x} belongs to?"),
    "only children" -> Vector("Which of {x}'s children is an only child?", "Who is the sole child of {x}?"))

  /** for each word: distinct texts, the first for the test, the others for the calibration (the phrasings of the test
   * first, so that the smaller calibration is the one of before), and the extra phrasings */
  def split(cases: Vector[C]): (Vector[C], Vector[C], Vector[C]) =
    val random = scala.util.Random(17)
    val byWord = cases.distinctBy(_.text).groupBy(_.term.relation).toVector.sortBy(_._1)
    val parts = byWord.map { (word, own) =>
      val extra = for c <- own.distinctBy(_.term.person); words <- more(canonical.getOrElse(word, word)) yield
        c.copy(text = words.replace("{x}", c.term.person))
      val (test, rest) = own.splitAt(perTest)
      val before = rest.take(perBefore)
      val all = before ++ random.shuffle(rest.drop(perBefore) ++ extra)
      (before, all.take(perMore), test)
    }
    (parts.flatMap(_._1), parts.flatMap(_._2), parts.flatMap(_._3))
  val (oldFew, oldMany, oldTest) = split(Kin.cases(6000, 7, family))
  val (newFew, newMany, newTest) = split(Grown.cases(learned, 6000, 11, family))

  def outside(phrasings: Vector[String], n: Int): Vector[String] =
    val random = scala.util.Random(13)
    Vector.tabulate(n)(i => phrasings(i % phrasings.size).replace("{x}", names(random.nextInt(names.size))))
  val farCalibration = outside(Vector("Where was {x} born?", "How old is {x}?", "What does {x} do for a living?",
    "What is {x}'s favourite food?", "Does {x} have a dog?", "Сколько лет человеку по имени {x}?",
    "When is {x}'s birthday?", "Who are {x}'s neighbours?", "Who is {x}'s boss?", "Who are {x}'s friends?"), 80)
  // relations of kin NOT offered and not among the new ones the test asks
  val nearCalibration = outside(Vector("Who is {x}'s husband or wife?", "Who is {x}'s godmother?",
    "Who is {x}'s twin?", "Who is {x}'s stepbrother?", "Who adopted {x}?", "Who is {x}'s eldest child?",
    "Who is {x}'s grandmother on the father's side?", "Who is {x}'s son-in-law?", "Who is {x}'s second cousin?",
    "Кто крёстный человека по имени {x}?", "Who is {x}'s fiancée?", "Who is {x}'s great-niece?"), 96)
  val farTest = outside(Vector("What colour are {x}'s eyes?", "Which school did {x} go to?", "Who is {x}'s doctor?",
    "Где живёт {x}?", "Who does {x} play tennis with?", "How tall is {x}?", "Who taught {x} to drive?",
    "What car does {x} own?"), 40)

  /** what a reading with no bar gave: the word asked (or `other`), the word chosen, the least margin, whether the term
   * was the meant one; none when the reading declined */
  final case class Got(asked: String, word: String, least: Double, right: Boolean)

  for repo <- repos do
    val host = Host(repo)
    val task = "A question about a family. Say which relatives it asks for and of whom. " +
      "The relation is `other` when the question asks for none of the listed ones."

    /** a question of the second phrasing of its relation: the one the author of a growth was never shown */
    def unseen(c: C): Boolean = learned.find(_.word == c.term.relation)
      .exists(l => c.text == Grown.phrasings(l.intent)(1).replace("{x}", c.term.person))

    for (stage, organ, few, many) <- Vector(("before", Grown.organ(Vector.empty, open = true), oldFew, oldMany),
        ("after", Grown.organ(learned, open = true), oldFew ++ newFew, oldMany ++ newMany)) if stages(stage)
    do
      val started = System.nanoTime()
      val installed = Installed.install(organ, Kin.cases(40, 1), Seq("en")).fold(b => sys.error(b.mkString("; ")), identity)
      val seen = scala.collection.mutable.Map.empty[String, Option[(String, Double, Kin.Term)]]
      def read(text: String, asked: String, meant: Option[Kin.Term]): Option[Got] =
        seen.getOrElseUpdate(text, host.on(ModelWeigh[host.App, host.Below, Reply[Kin.Family, Kin.Term, Vector[String]]](
          host.lm)(host.context(task, lines), host.option)(
          Read[Kin.Family, Kin.Term, Vector[String], host.App](installed, family, text, Bar.none, "en"))) match
            case Reply.Answered(t, _, _, trace) => Some((trace.chosen.head.option, trace.least, t))
            case _ => None).map((word, least, term) => Got(asked, word, least, meant.contains(term)))
      def inside(cases: Vector[C]) = cases.flatMap(c => read(c.text, c.term.relation, Some(c.term)))
      def beyond(texts: Vector[String]) = texts.flatMap(read(_, "other", None))
      def samples(got: Vector[Got]) = got.map(g => (g.word, g.least, g.right))

      val calibrations = Vector(
        "32 a word, far" -> Bar.perWord(samples(inside(few) ++ beyond(farCalibration)), eps),
        "96 a word, far" -> Bar.perWord(samples(inside(many) ++ beyond(farCalibration)), eps),
        "96 a word, far+near" -> Bar.perWord(samples(inside(many) ++ beyond(farCalibration ++ nearCalibration)), eps))

      val sets = Vector("old" -> oldTest.map(c => read(c.text, c.term.relation, Some(c.term)))) ++
        (if stage == "after" then Vector("new" -> newTest.map(c => read(c.text, c.term.relation, Some(c.term))))
         else Vector("unoffered" -> newTest.map(c => read(c.text, c.term.relation, None)))) ++
        Vector("far" -> farTest.map(read(_, "other", None))) ++
        (if stage == "after" then
          Vector("unseen phrasing" -> newTest.filter(unseen).map(c => read(c.text, c.term.relation, Some(c.term))))
         else Vector.empty)

      println(f"$repo $stage: ${seen.size} texts read in ${(System.nanoTime() - started) / 1e9}%.0f s")
      // OPEN_DECLINED=<file>: before growth, the questions the reader did not answer under the last calibration, with
      // the relation each means (for the oracle of a growth); the author is shown the first phrasing only
      sys.env.get("OPEN_DECLINED").filter(_ => stage == "before").foreach { to =>
        val bar = calibrations.last._2
        def declined(got: Option[Got]) = got.forall(g => g.least < bar.words.getOrElse(g.word, bar.margin))
        val asked = newTest.filter(c => !unseen(c) && declined(read(c.text, c.term.relation, None)))
          .map(c => s"${learned.find(_.word == c.term.relation).get.intent}\t${c.text}")
        val beyond = farTest.filter(t => declined(read(t, "other", None))).take(8).map(t => s"-\t$t")
        Files.writeString(Path.of(to), (asked ++ beyond).mkString("", "\n", "\n"))
        println(s"  declined: ${asked.size} questions of the new relations, ${beyond.size} from outside")
      }
      for (label, bar) <- ("no bar" -> Bar.none) +: calibrations do
        def answered(got: Vector[Option[Got]]) =
          got.flatten.filter(g => g.least >= bar.words.getOrElse(g.word, bar.margin))
        val line = sets.map { (name, got) =>
          f"$name ${answered(got).count(_.right)}%3d/${answered(got).count(!_.right)}%3d of ${got.size}%3d" }
        val barred = bar.words.count(!_._2.isInfinite)
        println(f"  $stage%-6s $label%-20s ${line.mkString("   ")}   words with a bar $barred of ${bar.words.size}")
        val wrong = sets.flatMap((_, got) => answered(got).filter(!_.right)).groupBy(g => (g.asked, g.word))
        println("      misread: " + (if wrong.isEmpty then "nothing"
          else wrong.toVector.sortBy(-_._2.size).map { case ((a, w), g) => s"$a → $w ${g.size}" }.mkString("; ")))
    host.close()
