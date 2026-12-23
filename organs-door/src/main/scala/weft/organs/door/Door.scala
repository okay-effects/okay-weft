package weft.organs.door

import okay.effects.json.Json
import okay.frames.{Choice, Hole, Space}
import okay.scala3.*
import weft.organs.{Bar, Case, Installed, Organ, Read, Reply, Weigh}
import weft.organs.engines.{Authoring, Grown}
import weft.organs.engines.Kin.Term

import java.nio.file.{Files, Path}

/** THE MODELS A DOOR NEEDS, and no more: `score` rates each option as the next words after the messages (mean
 * log-probability); `write` is one answer of an author (greedy on the first attempt) */
trait Models:
  def score(messages: Vector[Json], options: Vector[String]): Vector[Double]
  def write(messages: Vector[Json], attempt: Int): String
  /** the model that scored last: a bar is fitted on one reader and says nothing of another */
  def reader: String

/**
 * THE ORGANS AS TOOLS FOR AN AGENT (specs/organs.md §23): the agent gives facts and a question; a model reads which
 * relation of whom it asks, choosing among the domain's words; the answer is derived by datalog, never written by a
 * model. A question no word covers is said so, and `organ_grow` adds the word from the agent's examples.
 * Domains are files `<dir>/<name>.json`.
 */
final class Door(dir: Path, models: Models, plain: Boolean = false):
  import Json.{Arr, Obj, Str}

  private def path(name: String): Path = dir.resolve(s"$name.json")

  def domains: Vector[String] =
    val saved = if !Files.isDirectory(dir) then Vector.empty else
      val s = Files.list(dir)
      try s.toArray.toVector.map(_.toString).map(p => Path.of(p).getFileName.toString)
        .filter(_.endsWith(".json")).map(_.stripSuffix(".json"))
      finally s.close()
    (saved :+ Domain.family.name).distinct.sorted

  def domain(name: String): Either[String, Domain] =
    if !name.matches("[A-Za-z0-9_-]+") then Left(s"a domain's name is letters, digits, - and _: `$name`")
    else if Files.exists(path(name)) then Domain.read(Json.fromText(Files.readString(path(name))))
    else if name == Domain.family.name then Right(Domain.family)
    else Left(s"no domain `$name`: there are ${domains.mkString(", ")} (organ_define makes one)")

  private def save(d: Domain): Unit =
    Files.createDirectories(dir)
    val part = dir.resolve(s"${d.name}.json.part")
    Files.writeString(part, Domain.json(d).render)
    Files.move(part, path(d.name), java.nio.file.StandardCopyOption.REPLACE_EXISTING)

  /** a tool's answer: (text, is it an error) */
  def call(name: String, args: Json): (String, Boolean) =
    val got = try name match
      case "organ_list" => list(args)
      case "organ_define" => Door.synchronized(define(args))
      case "organ_ask" => ask(args)
      case "organ_grow" => Door.synchronized(grow(args))
      case "organ_calibrate" => Door.synchronized(calibrate(args))
      case other => Left(s"unknown tool: $other")
    catch case e: Exception => Left(s"$name failed: ${e.getMessage}")
    got.fold(why => (why, true), j => (j.render, false))

  private def text(j: Json, key: String): String = j.field(key).collect { case Str(s) => s }.getOrElse("")
  private def items(j: Json, key: String): Vector[Json] = j.field(key).map(_.list.toVector).getOrElse(Vector.empty)
  private def organ(args: Json) = domain(Option(text(args, "organ")).filter(_.nonEmpty).getOrElse("family"))

  private def list(args: Json): Either[String, Json] =
    val named = text(args, "organ")
    (if named.isEmpty then Right(domains) else domain(named).map(d => Vector(d.name))).map { names =>
      Json.obj("organs" -> Arr(names.flatMap(n => domain(n).toOption).map(d => Json.obj("organ" -> Str(d.name),
        "about" -> Str(d.about), "facts" -> Obj(d.base.map((p, l) => p -> Str(l))),
        "relations" -> Obj(d.relations.map(r => r.word -> Str(r.line))),
        "calibrated" -> Json.Bool(d.bar.nonEmpty)))))
    }

  private def define(args: Json): Either[String, Json] =
    val name = text(args, "organ")
    val before = domain(name).toOption
    val base = args.field("base").collect { case Obj(fs) => fs.toVector.collect { case (p, Str(l)) => p -> l } }
      .getOrElse(Vector.empty)
    if !name.matches("[A-Za-z0-9_-]+") then Left(s"a domain's name is letters, digits, - and _: `$name`")
    else
      val told = (before.fold(Vector.empty)(_.base).filterNot(b => base.exists(_._1 == b._1))) ++ base
      if told.isEmpty then Left("`base` is needed: {predicate: what predicate(A, B) means}")
      else items(args, "relations").foldLeft(Right(Vector.empty): Either[String, Vector[Relation]]) { (done, r) =>
        val word = text(r, "word").trim
        done.flatMap { d =>
          if word.isEmpty || word == Read.other then Left(s"a relation needs a word other than `${Read.other}`")
          else
            val rules = Door.underRel(told, text(r, "rules"))
            Domain.admit(told, rules).left.map(why => s"$word: $why")
              .map(_ => d :+ Relation(word, text(r, "meaning"), rules, Vector.empty))
        }
      }.map { added =>
        val kept = before.fold(Vector.empty)(_.relations).filterNot(r => added.exists(_.word == r.word))
        val about = Option(text(args, "about")).filter(_.nonEmpty).orElse(before.map(_.about)).getOrElse(name)
        // the words changed: a bar fitted on the old ones says nothing of the new
        val d = Domain(name, about, told, kept ++ added)
        save(d)
        Json.obj("organ" -> Str(name), "relations" -> Arr(d.words.map(Str(_))))
      }

  // --- reading

  /** the names of the facts the question says, whole */
  private def named(facts: Vector[Triple], question: String): Vector[String] =
    facts.flatMap(_.args).distinct.filter(Door.says(question, _)).sorted

  private def space(d: Domain): Space[Vector[Triple], Term] = new Space[Vector[Triple], Term]:
    def name = d.name
    def next(f: Vector[Triple], question: String, chosen: Vector[Choice]) = chosen.size match
      case 0 => Some(Hole("relation", d.words :+ Read.other))
      case 1 => Some(Hole("person", named(f, question)))
      case _ => None
    def assemble(f: Vector[Triple], chosen: Vector[Choice]) = chosen.map(_.option) match
      case Vector(relation, person) if d.words.contains(relation) => Some(Term(relation, person))
      case _ => None
    def path(f: Vector[Triple], t: Term) = Vector(Choice("relation", t.relation), Choice("person", t.person))
    def say(f: Vector[Triple], t: Term, language: String) = s"the ${t.relation} of ${t.person}"
    def parse(f: Vector[Triple], words: String, language: String) = words match
      case s"the $relation of $person" if d.words.contains(relation) => Some(Term(relation, person))
      case _ => None

  private def message(role: String, content: String) = Json.obj("role" -> Str(role), "content" -> Str(content))

  private def prompt(d: Domain, question: String, chosen: Vector[Choice], hole: Hole): Vector[Json] =
    val lines = d.relations.map(r => r.word -> r.line).toMap + (Read.other -> "none of the other options")
    val options =
      if hole.name != "relation" then s"Options: ${hole.options.mkString(", ")}"
      else hole.options.map(o => lines.get(o).filter(_.nonEmpty).fold(s"- $o")(l => s"- $o: $l"))
        .mkString("Options:\n", "\n", "")
    // "of" as a field was read by Qwen4 as the question itself: it chose the answer (2 of 5 right, this way 5 of 5). The
    // measured readers keep the words their bars were measured with
    if plain && hole.name != "relation" then
      return Vector(message("system", "You read a question's meaning one field at a time."),
        message("user", s"Question: $question\nDo not answer the question. It asks for \"the " +
          s"${chosen.headOption.fold("relation")(_.option)} of X\". Which name in the question's last sentence is X?\n" +
          s"Options: ${hole.options.mkString(", ")}\nAnswer with one option and nothing else."))
    val before = chosen.map(c => s"${c.hole}: ${c.option}\n").mkString
    Vector(message("system", "You read a question's meaning one field at a time."),
      message("user", s"A question about ${d.about}. Say which relation it asks for and of whom. The relation is " +
        s"`${Read.other}` when the question asks for none of the listed ones.\nQuestion: $question\n" +
        s"${before}Field: ${hole.name}\n$options\nAnswer with one option and nothing else."))

  /** the reply, and the two likeliest relations with how far apart they were */
  private def reading(d: Domain, facts: Vector[Triple], question: String)
      : Either[String, (Reply[Vector[Triple], Term, Vector[String]], Vector[String])] =
    val engine = (f: Vector[Triple], t: Term) => Domain.solve(d, t.relation, f, t.person)
    // the laws of the space, on a case of its own
    val sample = Vector(Triple(d.base.head._1, Vector("alpha", "beta")))
    val first = Term(d.words.head, "alpha")
    Installed.install(Organ(d.name, "1", space(d), engine),
        Vector(Case(sample, "who of alpha", first, engine(sample, first).getOrElse(Vector.empty))), Seq("en"))
      .left.map(_.mkString("; ")).map { installed =>
        var ranked = Vector.empty[String]
        val weigher = (q: String, chosen: Vector[Choice], hole: Hole) =>
          val scores = models.score(prompt(d, q, chosen, hole), hole.options)
          if hole.name == "relation" then ranked = hole.options.zip(scores).sortBy(-_._2).map(_._1)
          scores
        // a run of its own: the caller may be a program itself (a gateway serving a request)
        val reply = Cek.runIsolated(Weigh.handler(weigher)(
          Read[Vector[Triple], Term, Vector[String], Weigh](installed, facts, question, Bar.none, "en")))
        (reply, ranked.take(2))
      }

  private def ask(args: Json): Either[String, Json] =
    for
      d <- organ(args)
      facts <- Domain.facts(args, "facts")
      question <- Right(text(args, "question")).filterOrElse(_.nonEmpty, "`question` is needed")
      _ <- Either.cond(d.relations.nonEmpty, (), s"`${d.name}` has no relation yet: organ_define or organ_grow")
      _ <- facts.find(f => !d.base.exists(_._1 == f.predicate)).toLeft(()).left.map(f =>
        s"`${d.name}` has no predicate `${f.predicate}`: its facts are ${d.base.map(_._1).mkString(", ")}")
      _ <- Either.cond(named(facts, question).nonEmpty, (),
        "no name of the facts is in the question: name who it is about as the facts do")
      got <- reading(d, facts, question)
    yield
      val (reply, ranked) = got
      val calibrated = d.bar.nonEmpty && d.reader == models.reader
      val barred = Bar(Double.PositiveInfinity, d.bar)
      def margin(x: Double) = if x.isInfinite then Str("forced") else Json.Num(math.rint(x * 100) / 100)
      def unsure(trace: weft.organs.Trace) = Json.obj("state" -> Str("unsure"), "candidates" -> Arr(ranked.map(Str(_))),
        "margin" -> margin(trace.least),
        "say" -> Str("The reader is not sure what was asked. Ask the person, or say it in other words."))
      reply match
        case Reply.Answered(_, _, _, trace) if calibrated && !barred.passes(trace.chosen, trace.least) => unsure(trace)
        case Reply.Answered(term, said, value, trace) => Json.obj("state" -> Str("answered"),
          "understood" -> Str(said), "answer" -> Arr(value.map(Str(_))), "margin" -> margin(trace.least),
          "calibrated" -> Json.Bool(calibrated), "reader" -> Str(models.reader), "say" -> Str("The answer is exact for `understood`. Check " +
            "that `understood` is what was asked; if not, do not use the answer."))
        case Reply.Asked(_, _, trace) => unsure(trace)
        case Reply.Unread(why, _) => Json.obj("state" -> Str("not_understood"), "why" -> Str(why),
          "say" -> Str("No relation of this organ is what was asked. Do not answer it from the organ. organ_grow " +
            "adds the relation from examples of what it holds."))

  // --- growth

  private def authorTask(d: Domain, question: String): String =
    s"""A program answers questions about ${d.about}. Its only facts are:
       |${d.base.map((p, l) => s"- $p: $l").mkString("\n")}
       |It knows these relations of one thing to another:
       |${d.relations.map(r => s"- ${r.word}: ${r.line}").mkString("\n")}
       |A person asked: «$question»
       |It could not answer. If the question does not ask who or what is related to whom in some way that follows from
       |these facts, answer only: NONE.
       |Otherwise define the ONE new relation the question asks for, in exactly this form:
       |name: a short plural English name, not one of the list
       |meaning: one line saying who is meant; call the asker's subject `the person`, never by name
       |then Datalog rules for the predicate rel(X, Y). Mind the direction: Y is the one the question names, X is one of
       |the answers. rel(X, Y) holds exactly when X is one of what the question asks about Y.
       |This is Datalog, not Prolog: head :- body. Variables start with a capital letter. `not` takes exactly one atom,
       |as in `not p(X)`; `A != B` compares. To negate a combination, define a helper predicate and negate it. Every
       |variable of a head, of a `not` and of a `!=` must appear in a plain atom of the body. Never define
       |${d.base.map(_._1).mkString(", ")}.""".stripMargin

  private def grow(args: Json): Either[String, Json] =
    for
      d <- organ(args)
      question <- Right(text(args, "question")).filterOrElse(_.nonEmpty, "`question` is needed")
      examples <- items(args, "examples").foldLeft(Right(Vector.empty): Either[String, Vector[Example]])((es, e) =>
        es.flatMap(all => Domain.example(e).map(all :+ _)))
      _ <- Either.cond(examples.exists(_.expected.nonEmpty), (), "`examples` are needed: {facts, of, expected}, " +
        "at least one with somebody expected; three or more, with cases where nobody is, make a wrong rule unlikely")
    yield
      val known = d.relations.find(r => Domain.admit(d.base, r.rules).toOption.exists(Domain.gate(_, examples).isRight))
      known match
        case Some(r) => Json.obj("state" -> Str("known"), "relation" -> Str(r.word), "meaning" -> Str(r.line))
        case None => write(d, question, examples, args.field("tries").collect { case Json.Num(n) => n.toInt }
          .getOrElse(4).max(1).min(8))

  private def write(d: Domain, question: String, examples: Vector[Example], tries: Int): Json =
    var dialogue = Vector(message("system", "You write Datalog rules."), message("user", authorTask(d, question)))
    var why = ""
    var attempt = 0
    var done: Option[Json] = None
    while done.isEmpty && attempt < tries do
      attempt += 1
      val answer = models.write(dialogue, attempt)
      if answer.trim.startsWith("NONE") then
        done = Some(Json.obj("state" -> Str("refused"), "why" -> Str("the author says the facts cannot answer it")))
      else
        offer(d, question, examples, answer) match
          case Right(r) =>
            save(d.copy(relations = d.relations :+ r, bar = if d.bar.isEmpty then d.bar else d.bar - r.word))
            done = Some(Json.obj("state" -> Str("grown"), "relation" -> Str(r.word), "meaning" -> Str(r.line),
              "rules" -> Str(r.rules), "tries" -> Json.num(attempt),
              "say" -> Str(s"Installed: the rules give your examples. organ_ask can now answer it. Read the rules.")))
          case Left(problem) =>
            why = problem
            dialogue = dialogue.take(2) ++ Vector(message("assistant", answer.take(1200)),
              message("user", s"$problem\nWrite the name, the meaning and the corrected rules."))
    done.getOrElse(Json.obj("state" -> Str("refused"), "why" -> Str(why), "tries" -> Json.num(attempt)))

  /** an author's answer as a relation, or why not */
  private def offer(d: Domain, question: String, examples: Vector[Example], answer: String): Either[String, Relation] =
    // markdown around the two fields is not part of them
    val plain = answer.replaceAll("[*`]", "")
    def field(name: String) = s"(?im)^\\W*$name\\s*:\\s*(.+)$$".r.findFirstMatchIn(plain).map(_.group(1).trim)
    // the two fields, or the one line `word: meaning` that an author writes as readily
    val short = "(?m)^\\W*([a-z][a-z_ -]*):[ \\t]+(\\S.*)$".r.findFirstMatchIn(plain)
      .filterNot(m => Set("name", "meaning").contains(m.group(1)))
    val word = field("name").orElse(short.map(_.group(1))).getOrElse("").toLowerCase.stripSuffix(".")
    val line = field("meaning").orElse(short.map(_.group(2).trim)).getOrElse("")
    val names = examples.flatMap(_.facts).flatMap(_.args).distinct.filter(Door.says(question, _))
    val rules = Door.underRel(d.base, Authoring.extract(answer))
    if word.isEmpty then Left("no `name:` line")
    else if word == Read.other || d.words.contains(word) then Left(s"the name `$word` is taken; choose another")
    else if line.isEmpty then Left("no `meaning:` line")
    else if names.exists(Door.says(line, _)) then Left("the meaning line names a person; say `the person`")
    else for
      p <- Domain.admit(d.base, rules)
      _ <- Domain.gate(p, examples)
    yield Relation(word, line, rules, examples)

  // --- the bar

  private def calibrate(args: Json): Either[String, Json] =
    for
      d <- organ(args)
      cases <- items(args, "cases").foldLeft(Right(Vector.empty): Either[String, Vector[(Vector[Triple], String, String)]]) {
        (done, c) => done.flatMap(all => Domain.facts(c, "facts").flatMap { f =>
          val (q, word) = (text(c, "question"), text(c, "relation"))
          if q.isEmpty || !(d.words :+ Read.other).contains(word) then
            Left(s"a case is {facts, question, relation}, the relation one of ${d.words.mkString(", ")}, ${Read.other}")
          else Right(all :+ ((f, q, word)))
        })
      }
      _ <- Either.cond(cases.nonEmpty, (), "`cases` are needed: {facts, question, relation}")
    yield
      val eps = args.field("eps").collect { case Json.Num(n) => n.toDouble }.getOrElse(0.05)
      val samples = cases.flatMap { (facts, q, word) =>
        reading(d, facts, q).toOption.collect { case (Reply.Answered(t, _, _, tr), _) =>
          (t.relation, tr.least, t.relation == word) }
      }
      val bar = Bar.perWord(samples, eps).words
      save(d.copy(bar = d.words.map(w => w -> bar.getOrElse(w, Double.PositiveInfinity)).toMap, reader = models.reader))
      val open = d.words.filter(w => bar.get(w).exists(!_.isInfinite))
      Json.obj("organ" -> Str(d.name), "cases" -> Json.num(cases.size), "read" -> Json.num(samples.size),
        "right" -> Json.num(samples.count(_._3)), "answers" -> Arr(open.map(Str(_))),
        "say" -> Str(s"A word is answered only when its cases hold the wrong rate at $eps: about 20 right cases " +
          "each. The other words now read as unsure."))

object Door:
  /** the text says this name, whole: `a` is not said by `parent`, nor `dana` by `dana-k` */
  def says(text: String, name: String): Boolean =
    // by hand: Scala Native's regular expressions have no look-around
    def part(i: Int) =
      i >= 0 && i < text.length && { val c = text.charAt(i); c.isLetterOrDigit || c == '_' || c == '-' }
    name.nonEmpty && (0 to text.length - name.length).exists(i =>
      text.regionMatches(true, i, name, 0, name.length) && !part(i - 1) && !part(i + name.length))

  /** `Grown.underRel`, but never of a program that gives a rule to a predicate of the facts: renamed to `rel` with
   * it, the facts would be gone from the body too and the rule would pass as another relation */
  def underRel(base: Vector[(String, String)], rules: String): String =
    val told = base.map(_._1)
    if told.exists(p => s"(?m)(^|\\.)\\s*$p\\([^()]*\\)\\s*:-".r.findFirstIn(rules).nonEmpty) then rules
    else Grown.underRel(rules)

  /** where domains are kept: WEFT_ORGANS_DIR, else ~/.cache/weft/organs */
  def root: Path = sys.env.get("WEFT_ORGANS_DIR").map(Path.of(_))
    .getOrElse(Path.of(sys.props("user.home"), ".cache", "weft", "organs"))

  final case class Spec(name: String, description: String, schema: Json)

  private def s(x: String) = Json.Str(x)
  private def string(about: String) = Json.obj("type" -> s("string"), "description" -> s(about))
  private def facts = Json.obj("type" -> s("array"),
    "description" -> s("facts as [predicate, argument, argument], e.g. [[\"parent\",\"Olga\",\"Anna\"]]"),
    "items" -> Json.obj("type" -> s("array"), "items" -> Json.obj("type" -> s("string"))))
  private def array(about: String) =
    Json.obj("type" -> s("array"), "description" -> s(about), "items" -> Json.obj("type" -> s("object")))
  private def spec(name: String, description: String, required: Vector[String], properties: (String, Json)*) =
    Spec(name, description, Json.obj("type" -> s("object"), "required" -> Json.Arr(required.map(s)),
      "properties" -> Json.obj(properties*)))

  private def organName = string("the organ (domain); default `family`")

  val specs: Vector[Spec] = Vector(
    spec("organ_ask", "Answer a question about relations EXACTLY from facts you give: who/what is related to a named " +
      "one (parents, cousins, reports, dependencies…). A small model only reads the question; the answer is derived " +
      "by rules, so it is never guessed. Use it instead of working out chains of relations yourself. Organ `family` " +
      "(facts parent(P, C)) is built in.", Vector("question", "facts"),
      "organ" -> organName, "question" -> string("the question, naming who it is about as the facts do"),
      "facts" -> facts),
    spec("organ_list", "The organs there are: the facts each takes and the relations it can answer.", Vector.empty,
      "organ" -> organName),
    spec("organ_define", "Make or extend an organ for your own facts: the predicates they are told in and, if you " +
      "know them, relations as Datalog rules for rel(X, Y) (Y is the one a question names, X an answer). Name each " +
      "relation by the noun people would say (`boss`, `direct reports`): a small model chooses it by that word " +
      "and its meaning line.", Vector("organ", "base"),
      "organ" -> string("a new or existing organ's name"), "about" -> string("what its questions are about"),
      "base" -> Json.obj("type" -> s("object"), "description" -> s("{predicate: what predicate(A, B) means}")),
      "relations" -> array("[{word, meaning, rules}]")),
    spec("organ_grow", "Add the relation a question asks for when organ_ask says not_understood. A model writes the " +
      "rules; they are installed only if they give exactly what your examples say. Write the examples yourself, from " +
      "what the person means, including cases where the answer is empty.", Vector("question", "examples"),
      "organ" -> organName, "question" -> string("the question that was not understood"),
      "examples" -> array("[{facts, of, expected: [names]}]"), "tries" -> Json.obj("type" -> s("integer"))),
    spec("organ_calibrate", "Set how sure the reader must be, from questions whose meaning you know; after it a " +
      "doubtful reading is `unsure` instead of an answer. Needs about 20 cases a relation.", Vector("cases"),
      "organ" -> organName, "cases" -> array("[{facts, question, relation or \"other\"}]"),
      "eps" -> Json.obj("type" -> s("number"))))

  val names: Set[String] = specs.map(_.name).toSet
