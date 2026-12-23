package weft.organs.door

import okay.datalog.{Atom, Eval, Fact, Parse, Program, Term as Value}
import okay.effects.json.Json

/** a fact: a predicate and its arguments */
final case class Triple(predicate: String, args: Vector[String])

/** what the asker says a new relation holds: over `facts`, the X's of `of` */
final case class Example(facts: Vector[Triple], of: String, expected: Vector[String])

/** a relation a reader is offered: X is a `word` of Y when the rules derive `rel(X, Y)` */
final case class Relation(word: String, line: String, rules: String, examples: Vector[Example])

/** A DOMAIN (specs/organs.md §23): the predicates its facts are told in, the relations asked of them, and a bar for
 * each word once calibrated. The facts themselves come with every question: the domain holds none */
final case class Domain(name: String, about: String, base: Vector[(String, String)], relations: Vector[Relation],
    bar: Map[String, Double] = Map.empty, reader: String = ""):
  def words: Vector[String] = relations.map(_.word)

object Domain:
  import Json.{Arr, Obj, Str}

  /** the rules of a relation as a program that may be run: they parse, define `rel(X, Y)`, state no fact and give no
   * rule to a predicate the facts are told in */
  def admit(base: Vector[(String, String)], rules: String): Either[String, Program] =
    Parse.program(rules).flatMap { p =>
      val told = base.map(_._1).toSet
      if p.rules.isEmpty then Left("no rule was written")
      else if p.rules.exists(r => told(r.head.pred)) then Left(s"a rule may not define ${told.mkString(", ")}")
      else if p.rules.exists(_.body.isEmpty) then Left("facts are not rules")
      else if !p.rules.exists(r => r.head.pred == "rel" && r.head.arity == 2) then Left("no rule defines rel(X, Y)")
      else solve(p, Vector.empty, "a").map(_ => p)
    }

  /** the X's with `rel(X, of)` over the facts, sorted */
  def solve(rules: Program, facts: Vector[Triple], of: String): Either[String, Vector[String]] =
    Eval.run(rules, facts.map(f => Fact(f.predicate, f.args)))
      .map(_.query(Atom("rel", Vector(Value.Var("X"), Value.Const(of)))).map(_("X")).distinct.sorted)

  def solve(domain: Domain, word: String, facts: Vector[Triple], of: String): Either[String, Vector[String]] =
    domain.relations.find(_.word == word).toRight(s"no relation `$word`")
      .flatMap(r => admit(domain.base, r.rules)).flatMap(solve(_, facts, of))

  /** THE GATE: on every example the rules derive what the asker said, else the first difference in words */
  def gate(rules: Program, examples: Vector[Example]): Either[String, Unit] =
    examples.iterator.map { e =>
      solve(rules, e.facts, e.of).flatMap { got =>
        val want = e.expected.distinct.sorted
        if got == want then Right(()) else Left(
          s"With the facts ${e.facts.map(f => s"${f.predicate}(${f.args.mkString(", ")}).").mkString(" ")} the " +
            s"relation of ${e.of} must be exactly [${want.mkString(", ")}], but your rules give [${got.mkString(", ")}].")
      }
    }.collectFirst { case Left(why) => why }.toLeft(())

  // --- as JSON

  private def strings(xs: Vector[String]): Json = Arr(xs.map(Str(_)))
  private def text(j: Json, key: String): String = j.field(key).collect { case Str(s) => s }.getOrElse("")
  private def items(j: Json, key: String): Vector[Json] = j.field(key).map(_.list.toVector).getOrElse(Vector.empty)

  /** facts written `[["parent","Olga","Anna"], …]` */
  def facts(j: Json, key: String): Either[String, Vector[Triple]] =
    items(j, key).foldLeft(Right(Vector.empty): Either[String, Vector[Triple]]) { (done, f) =>
      done.flatMap { d =>
        f.list.toVector.map { case Str(s) => s; case other => other.render } match
          case p +: args if args.nonEmpty => Right(d :+ Triple(p, args))
          case _ => Left(s"a fact is [predicate, argument, …], not ${f.render}")
      }
    }

  def example(j: Json): Either[String, Example] =
    facts(j, "facts").flatMap { f =>
      val of = text(j, "of")
      if of.isEmpty || j.field("expected").isEmpty then Left("an example is {facts, of, expected}")
      else Right(Example(f, of, items(j, "expected").collect { case Str(s) => s }))
    }

  private def triples(fs: Vector[Triple]): Json = Arr(fs.map(f => strings(f.predicate +: f.args)))

  def json(d: Domain): Json = Json.obj("name" -> Str(d.name), "about" -> Str(d.about),
    "base" -> Obj(d.base.map((p, line) => p -> Str(line))),
    "reader" -> Str(d.reader), "relations" -> Arr(d.relations.map(r => Json.obj("word" -> Str(r.word), "meaning" -> Str(r.line),
      "rules" -> Str(r.rules), "examples" -> Arr(r.examples.map(e => Json.obj("facts" -> triples(e.facts),
        "of" -> Str(e.of), "expected" -> strings(e.expected))))))),
    "bar" -> Obj(d.bar.toVector.sortBy(_._1).map((w, m) => w -> (if m.isInfinite then Str("never") else Json.Num(m)))))

  def read(j: Json): Either[String, Domain] =
    val relations = items(j, "relations").foldLeft(Right(Vector.empty): Either[String, Vector[Relation]]) { (done, r) =>
      items(r, "examples").foldLeft(Right(Vector.empty): Either[String, Vector[Example]])((es, e) =>
        es.flatMap(all => example(e).map(all :+ _))
      ).flatMap(es => done.map(_ :+ Relation(text(r, "word"), text(r, "meaning"), text(r, "rules"), es)))
    }
    val base = j.field("base").collect { case Obj(fs) => fs.toVector.collect { case (p, Str(l)) => p -> l } }
    val bar = j.field("bar").collect { case Obj(fs) => fs.toVector.collect {
      case (w, Json.Num(m)) => w -> m.toDouble
      case (w, Str("never")) => w -> Double.PositiveInfinity
    }.toMap }
    relations.map(Domain(text(j, "name"), text(j, "about"), base.getOrElse(Vector.empty), _, bar.getOrElse(Map.empty), text(j, "reader")))

  /** the domain there from the start: a family told as who is whose parent */
  val family: Domain =
    def of(word: String, line: String, rules: String) = Relation(word, line, rules, Vector.empty)
    val ancestors = "up(X, Z) :- parent(X, Z).\nup(X, Z) :- parent(X, Y), up(Y, Z).\n"
    Domain("family", "a family", Vector("parent" -> "parent(P, C): P is a parent of C"), Vector(
      of("parents", "the mother and father of the person", "rel(X, Y) :- parent(X, Y)."),
      of("children", "the sons and daughters of the person", "rel(X, Y) :- parent(Y, X)."),
      of("grandparents", "the parents of the person's parents, two generations up",
        "rel(X, Z) :- parent(X, Y), parent(Y, Z)."),
      of("grandchildren", "the children of the person's children, two generations down",
        "rel(X, Z) :- parent(Z, Y), parent(Y, X)."),
      of("siblings", "anyone who has at least one parent the same as the person",
        "rel(X, Y) :- parent(P, X), parent(P, Y), X != Y."),
      of("ancestors", "everyone earlier in the line, up from the person: parents, their parents and so on",
        ancestors + "rel(X, Z) :- up(X, Z)."),
      of("descendants", "everyone later in the line, down from the person: children, their children and so on",
        ancestors + "rel(X, Z) :- up(Z, X).")))
