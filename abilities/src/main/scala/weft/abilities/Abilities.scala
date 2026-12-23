package weft.abilities

import okay.effects.json.Json
import weft.graph.loop.LoopDoor
import weft.organs.door.{Domain, Door, Models}

import java.nio.file.{Files, Path}

/** THE LOOP AS AN ABILITY: a task told in words alone, its meaning WRITTEN as typed data and validated against the
 * words, then solved exactly (specs/loop.md). `run`: the loop on a text, waited for to its end */
final class Prose(run: String => Json) extends Ability:
  def name = "tasks"
  def about =
    "a task in words with an exact answer: a number, a count, a value from a table, a program's output, a puzzle"
  def takes(task: Task) = task.facts.isEmpty
  def solve(task: Task) =
    val r = run(task.text)
    def words(j: Json) = j match { case Json.Str(s) => s; case other => other.render }
    r.field("answer") match
      // worked out and checked by models alone: a wrong one misled the model that read it (33.44 for 29.65), marked
      // "NOT exact" as it was, so it is not told
      case Some(_) if !r.field("by").contains(Json.Str("solver")) =>
        Reply.Cannot("no solver takes this task as it was put")
      case Some(a) =>
        // `h1`: the loop's own name of a hypothesis, nothing to a reader
        val because = r.field("because").map(_.list.toVector.map(words)).getOrElse(Vector.empty)
        Reply.Answered("", because.filterNot(_.matches("h\\d+")), words(a), Sure.Checked)
      case None => Reply.Cannot(r.field("exit").orElse(r.field("state")).fold("no answer")(words))

/** A DOMAIN OF ORGANS AS AN ABILITY: facts as data, the meaning CHOSEN among the domain's relations, the answer
 * datalog's */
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
          Reply.Answered(understood, Vector.empty,
            if answer.isEmpty then "nobody and nothing" else answer.mkString(", "), sure)
        case "unsure" => Reply.Unsure(list("candidates"))
        case _ => Reply.Cannot(s"no relation of `$name` is what was asked (it knows ${domain.words.mkString(", ")}). " +
          "`teach` adds one from examples")

/** what a message needs of the abilities */
enum Need(val word: String):
  /** it is one exact task */
  case Whole extends Need("solve")
  /** more than that, but parts of it can be computed */
  case Part extends Need("part")
  case Nothing extends Need("pass")

/** what the abilities made of a message before the model answers it */
enum Seen:
  case Nothing
  /** the whole answer */
  case Answer(text: String)
  /** what was computed, or why it could not be: the model goes on from it */
  case Findings(text: String)

/**
 * ALL A LOCAL MODEL CAN DO EXACTLY, AS ONE THING (specs/abilities.md): `solve` for a task, `teach` for what is
 * missing. Which ability a task is for follows from its data; the model is asked only for what `Models` has —
 * to weigh options, which any model can — and to write rules, where examples are the judge.
 */
final class Abilities(root: Path, models: Models, loop: String => Json):
  import Json.{Arr, Obj, Str}

  private val door = Door(root, models, plain = true)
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
    Prose(loop) +: domains.map(d => Relations(door, d, w => open(s"${d.name}/$w")))

  /** a task in words alone may be about the relations of a domain: the model chooses which ability it is for and, for
   * a domain, writes the facts down. A fact is kept only if its names are in the words; the facts are said back,
   * because one the model missed cannot be found by checking */
  def solve(task: Task): Reply = solve(task, models.score)

  private def solve(task: Task, score: Abilities.Score): Reply =
    if task.facts.nonEmpty then exact(task)
    else Programs.inside(task.text).fold(worded(task))(ran(task.text, _, score))

  /** the program in a text run: the value the text asks for is chosen among all the run shows; when it is none of them,
   * they are all told */
  private def ran(text: String, t: weft.graph.Prog.Trace, score: Abilities.Score): Reply =
    val values = Programs.values(t)
    val options = values.map(_._1) :+ "none"
    val scores = score(Vector(message("system", "A program in a message was run. You say which of the values it gave " +
      "is the whole answer to the message. Answer `none` when the answer is not one of them: it must be worked out from " +
      "them, it is about a changed program, or a reason is asked for."),
      message("user", s"The message:\n\n$text\n\nThe values:\n" + values.map((n, v) => s"- $n: ${v.take(200)}")
        .mkString("\n") + "\n- none\n\nAnswer with one name and nothing else.")), options)
    values.lift(scores.indexOf(scores.max)) match
      case Some((name, value)) =>
        Reply.Answered(s"$name, the program given run exactly", Vector.empty, value, Sure.Checked)
      case None => partly(t)

  private def partly(t: weft.graph.Prog.Trace) =
    Reply.Partly("the program given was run exactly as it is", Programs.told(t), Sure.Checked)

  /** a task told in words alone */
  private def worded(task: Task): Reply =
    domains.find(_.name == chosen(task.text)).map(d => (d, told(d, task.text))) match
      case Some((_, facts)) if facts.nonEmpty => exact(task.copy(facts = facts)) match
          case a: Reply.Answered =>
            val from = facts.map(f => s"${f.head}(${f.tail.mkString(", ")})").mkString("FROM: ", ", ", "")
            a.copy(because = from +: a.because, sure = if a.sure == Sure.Checked then Sure.Read else a.sure)
          case other => other
      case _ => exact(task) match
          // no solver takes it: what a program computes of it
          case no: Reply.Cannot => Programs.written(task.text, models.write).getOrElse(no)
          case other => other

  private def domains: Vector[Domain] = door.domains.flatMap(door.domain(_).toOption).filter(_.relations.nonEmpty)

  private def chosen(text: String): String =
    val options = "calculation" +: domains.map(_.name)
    val lines = "- calculation: a number, a count, a table, a program, a puzzle; anything the others are not" +:
      domains.map(d => s"- ${d.name}: who is related to whom in ${d.about} (${d.words.mkString(", ")}), " +
        s"from facts like ${d.base.map(_._2).mkString("; ")}")
    val scores = models.score(Vector(message("system", "You say what kind of task a message is."),
      message("user", s"The message:\n$text\n\nOptions:\n${lines.mkString("\n")}\nAnswer with one option and " +
        "nothing else.")), options)
    options(scores.indexOf(scores.max))

  private def told(d: Domain, text: String): Vector[Vector[String]] =
    val said = models.write(Vector(
      message("system", "You copy facts out of a text, one a line, and nothing else."),
      message("user", s"Forms:\n${d.base.map(_._2).mkString("\n")}\n\nGo through the text statement by statement. For " +
        "each statement that says one of these forms directly, write the fact; a statement may say it in other words " +
        "(\"X's child is Y\", \"Y was born to X\"): put the names in the order of the form. Never write what only " +
        "follows from several statements, and nothing from the question. Names as the text writes them, in their " +
        "basic form (the nominative).\n\nText:\n" +
        text)), 1)
    "([A-Za-z_][A-Za-z0-9_-]*)\\(([^()]*)\\)".r.findAllMatchIn(said).toVector
      .map(m => m.group(1) +: m.group(2).split(',').toVector.map(_.trim.stripPrefix("\"").stripSuffix("\"")))
      .filter(f => d.base.exists(_._1 == f.head) && f.size == 3 && f.tail.forall(Abilities.says(text, _))).distinct

  private def message(role: String, content: String) = Json.obj("role" -> Str(role), "content" -> Str(content))

  private def exact(task: Task): Reply =
    val fit = all.filter(_.takes(task))
    // several domains told in the same predicates: each is asked, the first that understands answers
    fit.iterator.map(_.solve(task)).foldLeft(Option.empty[Reply]) {
      case (Some(a: Reply.Answered), _) => Some(a)
      case (Some(u: Reply.Unsure), _: Reply.Cannot) => Some(u)
      case (_, r) => Some(r)
    }.getOrElse(Reply.Cannot("no ability takes facts told as " +
      s"${task.facts.flatMap(_.headOption).distinct.mkString(", ")}. `teach` makes one from examples"))

  /** A MESSAGE BEFORE THE MODEL ANSWERS IT: answered whole when the engines can; else what they could compute is told
   * to the model, which answers the rest and may ask `solve` again */
  def look(text: String, score: Abilities.Score = models.score): Seen =
    Abilities.need(text, score) match
      case Need.Nothing => Seen.Nothing
      case Need.Whole => solve(Task(text), score) match
          case r: Reply.Answered => Seen.Answer(r.text)
          case r => Seen.Findings(r.text)
      case Need.Part =>
        Programs.inside(text).map(partly).orElse(Programs.written(text, models.write))
          .fold(Seen.Nothing)(r => Seen.Findings(r.text + "\nThe rest is yours. `compute` runs more."))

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
          s"LEARNED: ${of("relation")} - ${of("meaning")}\n${of("rules").trim}\nIt gives every example. Until a " +
            "person confirms it, its answers say so."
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

  /** what the model itself is given: these three, however many abilities there are */
  val tools: Vector[Tool] = Vector(
    Tool("solve", "Get an EXACT answer: a number, a count, a value from a table, a program's output, a puzzle, or " +
      "who is related to whom. Use it instead of calculating or deducing yourself. Give the whole task in its " +
      "own words.",
      schema("task")("task" -> string("the task, with all its data and what it asks"),
        "facts" -> array("only when the task is about relations: each fact as [predicate, a, b], e.g. " +
          "[\"parent\", \"Olga\", \"Anna\"]", array("", Json.obj("type" -> Str("string"))))),
      a => solve(Task(a.field("task").collect { case Str(s) => s }.getOrElse(""), facts(a))).text),
    Tool("compute", "Run a short Python program exactly and see what it prints. For any arithmetic, count or trace: " +
      "never work out numbers in your head. No files, no network, no imports but math and itertools.",
      schema("program")("program" -> string("the program; print every value you need, with its name")),
      a => Programs.run(a.field("program").collect { case Str(s) => s }.getOrElse("")).fold(
        why => s"NOT RUN: $why", t => (Programs.told(t) :+ "SURE: exact for this program").mkString("\n"))),
    Tool("teach", "Add a relation `solve` does not know, from examples. The rules are written for you and kept only " +
      s"if they give every example. At least ${Abilities.enough} examples, one of them expecting nobody.",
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
  /** a name is in the text, as it is or, in a language that inflects names, with another ending (Анны, Анна) */
  private[abilities] def says(text: String, name: String): Boolean =
    Door.says(text, name) || name.length > 2 && name.exists(_ > 0x24f) && {
      val stem = name.init.toLowerCase
      text.toLowerCase.split("[^\\p{L}]+").exists(w => w.startsWith(stem) && w.length <= name.length + 2)
    }

  /** options weighed, `Models.score` */
  type Score = (Vector[Json], Vector[String]) => Vector[Double]

  /** fewer examples let wrong rules through: one family 5 of 28, four none of 23 (organs.md §15) */
  val enough = 4

  /** what a message needs, asked before the model answers it: two questions of yes or no weighed by `score`
   * (`Models.score`), so any model can answer them — one that calls no tools too, and out of an agent's long prompt.
   * One choice of three was worse: it never chose `part` */
  def need(text: String, score: Score): Need =
    def yes(question: String) =
      val scores = score(Vector(
        Json.obj("role" -> Json.Str("system"), "content" -> Json.Str(question)),
        Json.obj("role" -> Json.Str("user"), "content" -> Json.Str(s"The message:\n\n$text"))), Vector("yes", "no"))
      scores(0) > scores(1)
    if !yes(computable) then Need.Nothing else if yes(alone) then Need.Whole else Need.Part

  val computable: String =
    "A message was sent to an assistant. Does it contain, in its own words, all the data to compute something it " +
      "asks about? Answer `yes` or `no`.\n" +
      "yes: it shows code and asks what the code does or prints; it gives quantities and asks for another that " +
      "follows from them; it gives facts or conditions and asks who or which.\n" +
      "no: a file, a log, a project or the world must be looked at; it asks to change, write, rename or explain " +
      "something it does not show; its numbers only describe the work to do.\n" +
      "`A tank holds 90 l and loses 4 l a minute, when is it empty?` yes. `Set the limit in Tank.java to 90 instead " +
      "of 40.` no. `Why do 2 of our 90 servers restart?` no."

  val alone: String =
    "A message was sent to an assistant. What does it ask to be told: one value and nothing more? A value is a number, " +
      "a name, a word, a list of names, a printed output. It does not matter how hard the value is to find. Answer " +
      "`yes` or `no`.\n" +
      "yes: it has one question, and the reply can be the value alone.\n" +
      "no: it also asks why, or to explain, fix, suggest, compare or decide, or it asks for several different " +
      "things.\n" +
      "`A tank holds 90 l and loses 4 l a minute, when is it empty?` yes. `Four friends sit in a row, Kim is not at an " +
      "end, ... Who sits first?` yes. `When is it empty, and how can it last longer?` no."

  /** the loop asked of a model behind an endpoint, for `seconds` at most: a user waits */
  def loop(url: String, model: String, seconds: Int = 120): String => Json = text =>
    val until = System.nanoTime() + seconds * 1_000_000_000L
    LoopDoor.solve(text, seconds * 1000L,
      host = weft.graph.loop.ChatHost(weft.graph.Chat(url, model), until = Some(until)))
