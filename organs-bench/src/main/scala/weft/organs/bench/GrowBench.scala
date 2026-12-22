package weft.organs.bench

import _root_.mlx.llm.{Chat, Models}
import okay.effects.json.Json
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.app.Open
import weft.graph.Post
import weft.models.*
import weft.organs.engines.{Authoring, Grown, Kin}

import java.nio.file.{Files, Path}

/**
 * NOT UNDERSTOOD → GROWN (specs/organs.md §22): each question the reader declined goes to its asker for examples; when
 * no word offered derives them, the author is shown the question and the words offered, and names a relation, says what
 * it means and writes its rules, which the asker's examples gate. The author sees the examples only as counterexamples.
 * `sbt 'organsBench/runMain weft.organs.bench.GrowBench <author repo> <declined file> <organ file>'`
 */
@main def GrowBench(repo: String, declined: String, organ: String): Unit =
  type Row[X] = (Tensor + Throws % ShapeError + Emit % Int)[X]
  type Rest[X] = (Throws % ShapeError + Emit % Int)[X]
  type Failing[X] = (Throws % ShapeError)[X]
  type Loading[X] = (Tensor + Throws % ShapeError)[X]
  val tries = sys.env.get("AUTHOR_TRIES").flatMap(_.toIntOption).getOrElse(4)

  def message(role: String, content: String) = Json.obj("role" -> Json.Str(role), "content" -> Json.Str(content))

  def temperature(attempt: Int) = if attempt == 1 then 0.0 else 0.7

  /** the author loaded here, by weft */
  def loaded(): (Vector[Json], Int) => String =
    val dir = Models.snapshot(repo).getOrElse(sys.error(s"$repo is not in the cache"))
    val chat = Chat.load(dir)
    val family = LmFamily.parse(Files.readString(dir.resolve("config.json")))
    val backend = Open.backend(dir, family)
    val catalog = Catalog.fromDirectory(dir)
    val lm = run(Throws.run(Tensor.handler[Loading, Failing, Lm](backend)(family.load[Loading](catalog))))
      .fold(e => sys.error(e.message), identity)
    (dialogue, attempt) =>
      val ids = chat.prompt(dialogue, Nil, Map("enable_thinking" -> false)).toVector
      val sampling = if attempt == 1 then Sampling.greedy
        else Sampling(temperature = temperature(attempt).toFloat, topK = 0, topP = 0.95f, seed = attempt * 1000)
      val out = run(Throws.run(Emit.each[Int, Rest, Failing, Vector[Int]](_ => pure(()))(
        Tensor.handler[Row, Rest, Vector[Int]](backend)(lm.generate[Row](ids, 300, chat.stops, sampling)))))
        .fold(e => sys.error(e.message), identity)
      chat.tokenizer.decode(out)

  /** the author already serving at `repo` (an OpenAI endpoint, its model in AUTHOR_MODEL): no second copy in memory */
  def served(): (Vector[Json], Int) => String =
    val model = sys.env.getOrElse("AUTHOR_MODEL", sys.error("AUTHOR_MODEL names the served model"))
    (dialogue, attempt) =>
      val body = Json.obj("model" -> Json.Str(model), "messages" -> Json.Arr(dialogue),
        "max_tokens" -> Json.num(300), "temperature" -> Json.num(temperature(attempt)),
        "seed" -> Json.num(attempt * 1000), "chat_template_kwargs" -> Json.obj("enable_thinking" -> Json.Bool(false)))
      val answer = Json.fromText(Post.json(s"$repo/v1/chat/completions", body.render))
      answer("choices").list.headOption.map(c => c("message")("content")) match
        case Some(Json.Str(content)) => content.split("</think>").last.trim
        case _ => sys.error(s"no content in ${answer.render.take(200)}")

  val write = if repo.startsWith("http://") then served() else loaded()

  var learned = Vector.empty[Grown.Learned]

  def ask(question: String): String =
    val offered = (Kin.relations.map(w => w -> Kin.lines(w)) ++ learned.map(l => l.word -> l.line))
      .map((w, l) => s"- $w: $l").mkString("\n")
    s"""A program answers questions about a family. Its only facts are parent(P, C): P is a parent of C.
       |It knows these relations of a person:
       |$offered
       |A person asked: «$question»
       |It could not answer. If the question does not ask who is related to whom in some way, answer only: NONE.
       |Otherwise define the ONE new relation the question asks for, in exactly this form:
       |name: a short plural English name, not one of the list
       |meaning: one line saying who is meant; call the asker's subject `the person`, never by name
       |then Datalog rules for the predicate rel(X, Y), which holds when X is such a relative of the person Y.
       |This is Datalog, not Prolog: head :- body. Variables start with a capital letter. `not` takes exactly one atom,
       |as in `not p(X)`; `A != B` compares. To negate a combination, define a helper predicate and negate it. Every
       |variable of a head, of a `not` and of a `!=` must appear in a plain atom of the body. Never define parent.""".stripMargin

  val asked = Files.readString(Path.of(declined)).linesIterator.filter(_.nonEmpty)
    .map(l => l.split("\t", 2)).map(a => a(0) -> a(1)).toVector
  val started = System.nanoTime()
  var calls, have, none, grown, failed = 0
  for (intent, question) <- asked do
    // THE ASKER: examples of what the question means; none for a question that is not of the family
    val examples = Authoring.relations.find(_.name == intent).fold(Vector.empty)(Authoring.examples(_, 4, 1))
    val offered = Kin.relations ++ learned.map(_.word)
    val already = offered.find(w => examples.nonEmpty && examples.forall(e => Grown.pairs(learned)(w, e.family) == e.expected))
    already match
      case Some(word) =>
        have += 1
        println(s"  [$intent] «$question»: offered already as `$word`")
      case None =>
        var dialogue = Vector(message("system", "You write Datalog rules."), message("user", ask(question)))
        var attempt = 0
        var done = false
        while !done && attempt < tries do
          attempt += 1
          calls += 1
          val answer = write(dialogue, attempt)
          // markdown around the two fields is not part of them
          val plain = answer.replaceAll("[*`]", "")
          def field(name: String) = s"(?im)^\\W*$name\\s*:\\s*(.+)$$".r.findFirstMatchIn(plain).map(_.group(1).trim)
          val named = "\\b\\p{Lu}\\p{Ll}+".r.findAllIn(question).toVector.drop(1)
          if answer.trim.startsWith("NONE") then
            done = true
            none += 1
            println(s"  [$intent] «$question»: the author says it is not of the family")
          else
            // the two fields, or the one line `word: meaning` that an author writes as readily
            val short = "(?m)^\\W*([a-z][a-z_ -]*):[ \\t]+(\\S.*)$".r.findFirstMatchIn(plain)
              .filterNot(m => Set("name", "meaning").contains(m.group(1)))
            val word = field("name").orElse(short.map(_.group(1))).getOrElse("").toLowerCase.stripSuffix(".")
            val line = field("meaning").orElse(short.map(_.group(2).trim)).getOrElse("")
            val rules = Authoring.extract(answer)
            val result =
              if word.isEmpty then Left("no `name:` line")
              else if named.exists(n => line.contains(n)) then Left("the meaning line names a person; say `the person`")
              else if offered.contains(word) then Left(s"the name `$word` is taken; choose another")
              else if line.isEmpty then Left("no `meaning:` line")
              else Grown.grow(word, intent, line, rules, examples)
            result match
              case Right(l) =>
                done = true
                grown += 1
                learned :+= l
                println(s"  [$intent] «$question»: GROWN `$word` ($line) after $attempt tries")
                println(l.rules.linesIterator.map("      " + _).mkString("\n"))
              case Left(why) =>
                println(s"  [$intent] try $attempt `$word` refused: ${why.take(140)}")
                if sys.env.contains("AUTHOR_SHOW") then println(answer.linesIterator.map("      | " + _).mkString("\n"))
                dialogue = dialogue.take(2) ++ Vector(message("assistant", answer.take(1200)),
                  message("user", s"$why\nWrite the name, the meaning and the corrected rules."))
        if !done then failed += 1
  println(f"${asked.size} declined questions: grown $grown, offered already $have, not of the family $none, " +
    f"not written $failed; author called $calls times, ${(System.nanoTime() - started) / 1e9}%.0f s")
  // a relation right on the asker's examples and wrong on families never shown is counted here
  for l <- learned do
    val r = Authoring.relations.find(_.name == l.intent)
    val right = r.forall { r =>
      val random = scala.util.Random(1000003)
      Vector.fill(500)(Authoring.family(6 + random.nextInt(9), random)).forall(f =>
        Grown.pairs(learned)(l.word, f) == Authoring.derive(Authoring.reference(r), r.name, f).toOption.get)
    }
    println(s"  `${l.word}` for ${l.intent}: ${if right then "right on 500 families" else "WRONG on families never shown"}")
  Files.writeString(Path.of(organ), Grown.save(learned))
