package weft.abilities

import okay.effects.json.Json
import weft.graph.loop.LoopDoor
import weft.organs.door.{Domain, Door, Models}

import java.nio.file.{Files, Path}

/** THE LOOP AS AN ABILITY: a task told in words alone, its meaning WRITTEN as typed data and validated against the
 * words, then solved exactly (specs/loop.md). `run`: the loop on a text, waited for to its end */
final class Prose(run: String => Json) extends Ability:
  def name = "tasks"
  def about = "a task in words with an exact answer: a number, a count, a value from a table, a program's output, a puzzle"
  def takes(task: Task) = task.facts.isEmpty
  def solve(task: Task) =
    val r = run(task.text)
    def words(j: Json) = j match { case Json.Str(s) => s; case other => other.render }
    r.field("answer") match
      case Some(a) =>
        // `h1`: the loop's own name of a hypothesis, nothing to a reader
        val because = r.field("because").map(_.list.toVector.map(words)).getOrElse(Vector.empty)
        Reply.Answered("", because.filterNot(_.matches("h\\d+")), words(a), Sure.Checked)
      case None => Reply.Cannot(r.field("exit").orElse(r.field("state")).fold("no answer")(words))

/** A DOMAIN OF ORGANS AS AN ABILITY: facts as data, the meaning CHOSEN among the domain's relations, datalog's answer */
final class Relations(door: Door, domain: Domain, unconfirmed: String => Boolean) extends Ability:
  def name = domain.name
  def about = s"${domain.about}: ${domain.words.mkString(", ")}"
  def takes(task: Task) =
    task.facts.nonEmpty && task.facts.forall(f => domain.base.exists((p, _) => f.headOption.contains(p)))
  def solve(task: Task) =
    val (said, bad) = door.call("organ_ask", Json.obj("organ" -> Json.Str(name), "question" -> Json.Str(task.text),
      "facts" -> Json.Arr(task.facts.map(f => Json.Arr(f.map(Json.Str(_)))))))
    if bad then Reply.Cannot(said)
    else
      val j = Json.fromText(said)
      def list(key: String) = j.field(key).map(_.list.toVector.map(_.string)).getOrElse(Vector.empty)
      j("state").string match
        case "answered" =>
          val understood = j("understood").string
          val sure =
            if domain.words.exists(w => understood.startsWith(s"the $w of ") && unconfirmed(w)) then Sure.Provisional
            else if j.field("calibrated").contains(Json.Bool(true)) then Sure.Checked
            else Sure.Read
          val answer = list("answer")
          Reply.Answered(understood, Vector.empty, if answer.isEmpty then "nobody and nothing" else answer.mkString(", "), sure)
        case "unsure" => Reply.Unsure(list("candidates"))
        case _ => Reply.Cannot(s"no relation of `$name` is what was asked (it knows ${domain.words.mkString(", ")}). " +
          "`teach` adds one from examples")

/**
 * ALL A LOCAL MODEL CAN DO EXACTLY, AS ONE THING (specs/abilities.md): `solve` for a task, `teach` for what is
 * missing. Which ability a task is for follows from its data; the model is asked only for what `Models` has —
 * to weigh options, which any model can — and to write rules, where examples are the judge.
 */
final class Abilities(root: Path, models: Models, loop: String => Json):
  import Json.{Arr, Obj, Str}

  private val door = Door(root, models)
  private val unconfirmedFile = root.resolve("unconfirmed.txt")

  /** the relations taught and not confirmed by a person, `domain/word` */
  def unconfirmed: Vector[String] =
    if Files.exists(unconfirmedFile) then Files.readString(unconfirmedFile).linesIterator.filter(_.nonEmpty).toVector
    else Vector.empty
  private def mark(all: Vector[String]): Unit =
    Files.createDirectories(root)
    Files.writeString(unconfirmedFile, all.distinct.mkString("", "\n", "\n"))

  def all: Vector[Ability] =
    val open = unconfirmed.toSet
    Prose(loop) +: door.domains.flatMap(door.domain(_).toOption).filter(_.relations.nonEmpty)
      .map(d => Relations(door, d, w => open(s"${d.name}/$w")))

  def solve(task: Task): Reply =
    val fit = all.filter(_.takes(task))
    // several domains told in the same predicates: each is asked, the first that understands answers
    fit.iterator.map(_.solve(task)).foldLeft(Option.empty[Reply]) {
      case (Some(a: Reply.Answered), _) => Some(a)
      case (Some(u: Reply.Unsure), _: Reply.Cannot) => Some(u)
      case (_, r) => Some(r)
    }.getOrElse(Reply.Cannot(s"no ability takes facts told as ${task.facts.flatMap(_.headOption).distinct.mkString(", ")}. " +
      "`teach` makes one from examples"))

  /** a relation from examples: an author writes the rules, the examples decide (organs.md §15) */
  def teach(args: Json): String =
    val question = args.field("question").collect { case Str(s) => s }.getOrElse("")
    val given_ = args.field("examples").map(_.list.toVector).getOrElse(Vector.empty)
    val read = given_.map(Domain.example)
    val examples = read.collect { case Right(e) => e }.distinct
    val predicates = examples.flatMap(_.facts).map(_.predicate).distinct
    val wrong = read.collectFirst { case Left(why) => why }
      .orElse(Option.when(question.isEmpty)("`question` is needed"))
      .orElse(Option.when(examples.size < Abilities.enough)(s"${Abilities.enough} different examples are needed, " +
        s"${examples.size} given: fewer let wrong rules through"))
      .orElse(Option.when(!examples.exists(_.expected.nonEmpty))("no example expects anybody"))
      .orElse(Option.when(!examples.exists(_.expected.isEmpty))("one example must expect nobody (\"expected\": [])"))
    wrong.fold {
      val known = door.domains.flatMap(door.domain(_).toOption)
        .find(d => predicates.forall(p => d.base.exists(_._1 == p))).map(d => Right(d.name))
      val meanings = args.field("predicates").collect { case Obj(fs) => fs.toMap }.getOrElse(Map.empty)
      val domain = known.getOrElse {
        val unsaid = predicates.filterNot(meanings.contains)
        if unsaid.nonEmpty then Left(s"say what ${unsaid.mkString(", ")} means in `predicates`: " +
          "{\"reports\": \"reports(A, B): A reports to B\"}")
        else
          val name = predicates.map(_.replaceAll("[^A-Za-z0-9_-]", "-")).sorted.mkString("-")
          val (said, bad) = door.call("organ_define", Json.obj("organ" -> Str(name),
            "about" -> args.field("about").getOrElse(Str(predicates.mkString(", "))),
            "base" -> Obj(predicates.map(p => p -> meanings(p)))))
          if bad then Left(said) else Right(name)
      }
      domain.fold(why => s"NOT LEARNED: $why", name => grow(name, question, given_))
    }(why => s"NOT LEARNED: $why.")

  private def grow(domain: String, question: String, examples: Vector[Json]): String =
    val (said, bad) = door.call("organ_grow",
      Json.obj("organ" -> Str(domain), "question" -> Str(question), "examples" -> Arr(examples)))
    if bad then s"NOT LEARNED: $said"
    else
      val j = Json.fromText(said)
      def of(key: String) = j.field(key).map(_.string).getOrElse("")
      of("state") match
        case "grown" =>
          mark(unconfirmed :+ s"$domain/${of("relation")}")
          s"LEARNED: ${of("relation")} - ${of("meaning")}\n${of("rules").trim}\nIt gives every example. Until a person " +
            "confirms it, its answers say so."
        case "known" => s"KNOWN ALREADY: ${of("relation")} - ${of("meaning")}"
        case _ => s"NOT LEARNED: ${of("why")}"

  /** a person's word that a taught relation is right */
  def confirm(domain: String, word: String): String =
    val key = s"$domain/$word"
    if !unconfirmed.contains(key) then s"nothing taught waits under $key"
    else { mark(unconfirmed.filterNot(_ == key)); s"confirmed: $key" }

  // --- as tools

  private def string(about: String) = Json.obj("type" -> Str("string"), "description" -> Str(about))
  private def array(about: String, items: Json) =
    Json.obj("type" -> Str("array"), "description" -> Str(about), "items" -> items)
  private def schema(required: String*)(fields: (String, Json)*) = Json.obj("type" -> Str("object"),
    "properties" -> Json.obj(fields*), "required" -> Arr(required.toVector.map(Str(_))))

  private def facts(j: Json): Vector[Vector[String]] =
    j.field("facts").map(_.list.toVector.map(_.list.toVector.map { case Str(s) => s; case o => o.render }))
      .getOrElse(Vector.empty)

  /** what the model itself is given: these two, however many abilities there are */
  val tools: Vector[Tool] = Vector(
    Tool("solve", "Get an EXACT answer: a number, a count, a value from a table, a program's output, a puzzle, or who " +
      "is related to whom. Use it instead of calculating or deducing yourself. Give the whole task in its own words.",
      schema("task")("task" -> string("the task, with all its data and what it asks"),
        "facts" -> array("only when the task is about relations: each fact as [predicate, a, b], e.g. " +
          "[\"parent\", \"Olga\", \"Anna\"]", array("", Json.obj("type" -> Str("string"))))),
      a => solve(Task(a.field("task").collect { case Str(s) => s }.getOrElse(""), facts(a))).text),
    Tool("teach", "Add a relation `solve` does not know, from examples. The rules are written for you and kept only if " +
      s"they give every example. At least ${Abilities.enough} examples, one of them expecting nobody.",
      schema("question", "examples")("question" -> string("the question that could not be answered"),
        "examples" -> array("{facts, of, expected}: over `facts`, who the question's answer is for `of`",
          Json.obj("type" -> Str("object"))),
        "predicates" -> Json.obj("type" -> Str("object"), "description" ->
          Str("for predicates not known yet, what each means: {\"reports\": \"reports(A, B): A reports to B\"}"))),
      teach))

  /** what an MCP client has besides: a person's side */
  val managing: Vector[Tool] = Vector(
    Tool("abilities", "What the local models can do exactly, and what was taught and waits for a person's word.",
      schema()(), _ => (all.map(a => s"${a.name}: ${a.about}") ++ unconfirmed.map(u => s"waits to be confirmed: $u"))
        .mkString("\n")),
    Tool("confirm", "ONLY when the person says that a taught relation is right: its answers are then no longer marked.",
      schema("ability", "relation")("ability" -> string("its name in `abilities`"), "relation" -> string("the word")),
      a => confirm(a("ability").string, a("relation").string)))

object Abilities:
  /** fewer examples let wrong rules through: one family 5 of 28, four none of 23 (organs.md §15) */
  val enough = 4

  /** WHETHER A MESSAGE IS A TASK FOR `solve`, asked before the model answers it: a choice of two weighed by `score`
   * (`Models.score`), so any model can make it — one that calls no tools too */
  def isTask(text: String, score: (Vector[Json], Vector[String]) => Vector[Double]): Boolean =
    val scores = score(Vector(
      Json.obj("role" -> Json.Str("system"), "content" -> Json.Str(sorting)),
      Json.obj("role" -> Json.Str("user"), "content" -> Json.Str(s"The message:\n\n$text"))), Vector("solve", "pass"))
    scores(0) > scores(1)

  val sorting: String =
    "You sort a message sent to an assistant. Answer `solve` when the message is a self-contained task with an " +
      "exact answer computable from data given in the message itself: a number, a quantity with a unit, a count, a " +
      "value read off a table given in it, a program's output given its code, one choice among options it lists " +
      "(a puzzle). Answer `pass` for anything else: work on files, a repository or a workspace; code to write, fix, " +
      "review or explain; questions about the assistant's environment or tools; writing, summarising, explaining, " +
      "opinions, a conversation; a task whose data is not in the message."

  /** the loop asked of a model behind an endpoint, waited for to its end */
  def loop(url: String, model: String): String => Json = text =>
    LoopDoor.solve(text, 3L * 3600 * 1000, host = weft.graph.loop.ChatHost(weft.graph.Chat(url, model)))
