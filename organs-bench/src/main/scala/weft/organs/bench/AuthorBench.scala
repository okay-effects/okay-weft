package weft.organs.bench

import _root_.mlx.llm.{Chat, Models}
import okay.datalog.Program
import okay.effects.json.Json
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.app.Open
import weft.models.*
import weft.organs.engines.Authoring
import weft.organs.engines.Authoring.*

import java.nio.file.Files

/**
 * E4 (specs/organs.md §7): THE MODEL WRITES THE ORGAN. For each relation the model is asked for Datalog rules; the
 * gate is four example families; a refusal is told back with its counterexample, up to AUTHOR_TRIES (6) times. Every
 * program proposed is also put to the weaker oracles (one question; one family), and to the truth (500 families never
 * shown), so that what each oracle lets through wrongly is counted. `sbt 'organsBench/runMain
 * weft.organs.bench.AuthorBench <repo>...'`
 */
@main def AuthorBench(repos: String*): Unit =
  type Row[X] = (Tensor + Throws % ShapeError + Emit % Int)[X]
  type Rest[X] = (Throws % ShapeError + Emit % Int)[X]
  type Failing[X] = (Throws % ShapeError)[X]
  type Loading[X] = (Tensor + Throws % ShapeError)[X]
  val tries = sys.env.get("AUTHOR_TRIES").flatMap(_.toIntOption).getOrElse(6)

  for repo <- repos do
    val dir = Models.snapshot(repo).getOrElse(sys.error(s"$repo is not in the cache"))
    val chat = Chat.load(dir)
    val family = LmFamily.parse(Files.readString(dir.resolve("config.json")))
    val backend = Open.backend(dir, family)
    val catalog = Catalog.fromDirectory(dir)
    val lm = run(Throws.run(Tensor.handler[Loading, Failing, Lm](backend)(family.load[Loading](catalog))))
      .fold(e => sys.error(e.message), identity)

    def message(role: String, content: String) = Json.obj("role" -> Json.Str(role), "content" -> Json.Str(content))

    def write(dialogue: Vector[Json], attempt: Int): String =
      val ids = chat.prompt(dialogue, Nil, Map("enable_thinking" -> false)).toVector
      val sampling = if attempt == 1 then Sampling.greedy
        else Sampling(temperature = 0.7f, topK = 0, topP = 0.95f, seed = attempt * 1000)
      val out = run(Throws.run(Emit.each[Int, Rest, Failing, Vector[Int]](_ => pure(()))(
        Tensor.handler[Row, Rest, Vector[Int]](backend)(lm.generate[Row](ids, 300, chat.stops, sampling)))))
        .fold(e => sys.error(e.message), identity)
      chat.tokenizer.decode(out)

    // AUTHOR_PROMPT=2: the second prompt, written after reading the first run's refusals (Prolog operators, groups
    // under `not`, rules of parent); its example is from another domain
    val limits =
      if !sys.env.get("AUTHOR_PROMPT").contains("2") then ""
      else """
         |This is Datalog, not Prolog. `not` takes exactly one atom, as in `not p(X)`: never `\+`, `;`, `\=`, or
         |brackets around several atoms - to negate a combination, define a helper predicate and negate it. Never write
         |a rule whose head is parent.
         |Another example, from a library, with negation through a helper:
         |unread(B) :- book(B), not opened(B).
         |opened(B) :- reading(P, B)."""

    def ask(r: Relation): String =
      s"""The only facts are parent(P, C): P is a parent of C.
         |Write Datalog rules for the predicate ${r.name}(X, Y), which holds when X is ${r.meaning} Y.
         |Syntax: head :- body. Variables start with a capital letter. You may use `not p(..)` and `A != B`, and define
         |helper predicates. Every variable of a head, of a `not` and of a `!=` must appear in a plain atom of the body.
         |Example: grandparent(X, Y) :- parent(X, Z), parent(Z, Y).
         |Answer with the rules only.$limits""".stripMargin

    final case class Proposed(relation: Relation, attempt: Int, program: Program, one: Boolean, whole: Boolean,
        four: Boolean, right: Boolean)

    val started = System.nanoTime()
    val results = Authoring.relations.map { r =>
      val given4 = examples(r, 4, 1)
      var dialogue = Vector(message("system", "You write Datalog rules."), message("user", ask(r)))
      var attempt = 0
      var installed: Option[Proposed] = None
      var proposed = Vector.empty[Proposed]
      while installed.isEmpty && attempt < tries do
        attempt += 1
        val answer = write(dialogue, attempt)
        val refusal = admit(extract(answer), r.name) match
          case Left(why) => Some(s"Your rules were not accepted: $why.")
          case Right(p) =>
            val c = Proposed(r, attempt, p, gate(p, r.name, Vector(oneQuestion(given4.head))).isRight,
              gate(p, r.name, given4.take(1)).isRight, gate(p, r.name, given4).isRight, Authoring.right(p, r))
            proposed :+= c
            gate(p, r.name, given4) match
              case Right(()) => installed = Some(c); None
              case Left(why) => Some(why)
        refusal.foreach { why =>
          println(s"  ${r.name} try $attempt refused: ${why.take(150)}")
          if sys.env.contains("AUTHOR_SHOW") then println("      wrote: " + answer.replace("\n", "⏎").take(300))
          dialogue = dialogue.take(2) ++ Vector(message("assistant", extract(answer)),
            message("user", s"$why\nWrite the corrected rules only."))
        }
      val verdict = installed.fold("not written")(c => if c.right then "right" else "WRONG")
      println(f"$repo%-36s ${r.name}%-22s $verdict%-12s after $attempt tries")
      installed.foreach(c => println(c.program.rules.map("      " + _).mkString("\n")))
      (installed, proposed)
    }

    val installed = results.flatMap(_._1)
    // AUTHOR_SAVE=<file>: the installed relations, to be read back through their gate (`Grown.load`)
    sys.env.get("AUTHOR_SAVE").foreach { to =>
      val learned = installed.map(c => weft.organs.engines.Grown.install(c.relation.name, c.program.rules.mkString("\n"))
        .fold(e => sys.error(e), identity))
      Files.writeString(java.nio.file.Path.of(to), weft.organs.engines.Grown.save(learned))
    }
    println(f"$repo%-36s installed ${installed.size} of ${results.size}, right ${installed.count(_.right)}, " +
      f"first try ${installed.count(c => c.attempt == 1 && c.right)}, ${(System.nanoTime() - started) / 1e9}%.0f s")
    val all = results.flatMap(_._2)
    for (name, passes) <- Vector[(String, Proposed => Boolean)](("one question", _.one), ("one family", _.whole),
        ("four families", _.four)) do
      val through = all.filter(passes)
      println(f"$repo%-36s oracle $name%-14s lets ${through.size}%3d of ${all.size} programs through, " +
        f"${through.count(!_.right)}%2d of them wrong")
    backend.close()
