package weft.organs.engines

import okay.datalog.{Atom, Eval, Fact, Parse, Program, Term as Value}
import weft.organs.engines.Kin.Family

/**
 * ORGANS THE MODEL WRITES (specs/organs.md §7, E4): the core of a new relation is Datalog rules the model proposes.
 * The GATE is an oracle of examples: the rules are installed only when what they derive is what the examples say. The
 * TRUTH (a hidden reference, for counting only) is equality on many families the gate never saw.
 */
object Authoring:
  /** `name(X, Y)`: X is `meaning` of Y; `reference` is hidden from the author */
  final case class Relation(name: String, meaning: String, reference: String):
    /** the word the reader is offered, in the plural, as `Kin`'s own are */
    def words: String = plurals(name)

  private val plurals = Map("great_grandparent" -> "great-grandparents", "coparent" -> "co-parents",
    "full_sibling" -> "full siblings", "half_sibling" -> "half siblings", "uncle_or_aunt" -> "uncles and aunts",
    "cousin" -> "cousins", "step_parent" -> "step-parents", "parent_in_law" -> "parents-in-law",
    "childless_descendant" -> "childless descendants", "founding_ancestor" -> "founding ancestors",
    "only_child" -> "only children")

  val relations: Vector[Relation] = Vector(
    Relation("great_grandparent", "a parent of a grandparent",
      "great_grandparent(X, Y) :- parent(X, A), parent(A, B), parent(B, Y)."),
    Relation("coparent", "another person who has a child together with",
      "coparent(X, Y) :- parent(X, C), parent(Y, C), X != Y."),
    Relation("full_sibling", "another person who has two different parents in common with",
      "full_sibling(X, Y) :- parent(A, X), parent(A, Y), parent(B, X), parent(B, Y), A != B, X != Y."),
    Relation("half_sibling", "another person who has exactly one parent in common with (not two)",
      """shares(X, Y) :- parent(A, X), parent(A, Y), X != Y.
         full(X, Y) :- parent(A, X), parent(A, Y), parent(B, X), parent(B, Y), A != B, X != Y.
         half_sibling(X, Y) :- shares(X, Y), not full(X, Y)."""),
    Relation("uncle_or_aunt", "a sibling (at least one parent in common) of a parent, and not a parent, of",
      """sib(X, Y) :- parent(A, X), parent(A, Y), X != Y.
         uncle_or_aunt(X, Y) :- sib(X, P), parent(P, Y), not parent(X, Y)."""),
    Relation("cousin", "a child of a sibling of a parent of, and not a sibling (no parent in common) of",
      """sib(X, Y) :- parent(A, X), parent(A, Y), X != Y.
         shares(X, Y) :- parent(A, X), parent(A, Y).
         cousin(X, Y) :- parent(P, X), parent(Q, Y), sib(P, Q), X != Y, not shares(X, Y)."""),
    Relation("step_parent", "a person who has a child with a parent of, but is not a parent of",
      "step_parent(X, Y) :- parent(P, Y), parent(P, C), parent(X, C), X != P, not parent(X, Y)."),
    Relation("parent_in_law", "a parent of a person who has a child with, and not a parent of",
      "parent_in_law(X, Y) :- parent(X, S), parent(S, C), parent(Y, C), S != Y, not parent(X, Y)."),
    Relation("childless_descendant", "a descendant, who has no children of their own, of",
      """desc(X, Y) :- parent(Y, X).
         desc(X, Y) :- parent(Z, X), desc(Z, Y).
         has_child(X) :- parent(X, C).
         childless_descendant(X, Y) :- desc(X, Y), not has_child(X)."""),
    Relation("founding_ancestor", "an ancestor, who has no known parents, of",
      """anc(X, Y) :- parent(X, Y).
         anc(X, Y) :- parent(X, Z), anc(Z, Y).
         has_parent(X) :- parent(P, X).
         founding_ancestor(X, Y) :- anc(X, Y), not has_parent(X)."""),
    Relation("only_child", "a child, who shares no parent with anyone else, of",
      """shares(X) :- parent(A, X), parent(A, Y), X != Y.
         only_child(X, Y) :- parent(Y, X), not shares(X)."""))

  /** a family of `size` people: each has no, one or two parents among those born before */
  def family(size: Int, random: scala.util.Random): Family =
    val names = Vector.tabulate(size)(i => s"p$i")
    random.shuffle(names) match
      case born => born.indices.toVector.flatMap { i =>
        val parents = if i < 2 then 0 else math.min(Vector(0, 1, 2, 2, 2)(random.nextInt(5)), i)
        random.shuffle(born.take(i).toVector).take(parents).map(_ -> born(i))
      }

  /** the pairs (X, Y) of `name` that `rules` derive over `family` */
  def derive(rules: Program, name: String, family: Family): Either[String, Set[(String, String)]] =
    Eval.run(rules, family.map((p, c) => Fact("parent", Vector(p, c))))
      .map(_.query(Atom(name, Vector(Value.Var("X"), Value.Var("Y")))).map(b => (b("X"), b("Y"))).toSet)

  def reference(r: Relation): Program = Parse.program(r.reference).fold(e => sys.error(s"${r.name}: $e"), identity)

  /** the rules in a model's answer: every `head(..) :- body.` it wrote; nothing else of the text is read */
  def extract(answer: String): String =
    "[a-z]\\w*\\([^()]*\\)\\s*:-[^.]*\\.".r.findAllIn(answer).mkString("\n")

  /** what a model wrote as a program that may be tried: it parses, it defines `name` of two, and it adds no fact and
   * no rule to `parent` (the data are not the author's to change) */
  def admit(rules: String, name: String): Either[String, Program] =
    Parse.program(rules).flatMap { p =>
      if p.rules.isEmpty then Left("no rule was written")
      else if p.rules.exists(r => r.head.pred == "parent") then Left("a rule may not define parent")
      else if p.rules.exists(_.body.isEmpty) then Left("facts are not rules")
      else if !p.rules.exists(r => r.head.pred == name && r.head.arity == 2) then Left(s"no rule defines $name(X, Y)")
      else derive(p, name, Vector("a" -> "b")).map(_ => p)
    }

  /** an example the oracle gives: over `family`, the X's of each `Y` asked about (all who have an answer and all who
   * have none, when `of` is everyone) */
  final case class Example(family: Family, of: Vector[String], expected: Set[(String, String)])

  private def people(f: Family): Vector[String] = f.flatMap((a, b) => Vector(a, b)).distinct.sorted

  /** `n` families on which the relation holds of somebody */
  def examples(r: Relation, n: Int, seed: Int): Vector[Example] =
    val random = scala.util.Random(seed)
    val rules = reference(r)
    Iterator.continually(family(9, random)).flatMap { f =>
      derive(rules, r.name, f).toOption.filter(_.nonEmpty).map(Example(f, people(f), _))
    }.take(n).toVector

  /** the weakest oracle: one question and its answer */
  def oneQuestion(e: Example): Example =
    val y = e.expected.map(_._2).toVector.sorted.head
    Example(e.family, Vector(y), e.expected.filter(_._2 == y))

  /** THE GATE: on every example, what the rules derive is what the oracle says; else the first difference, in words
   * an author can use */
  def gate(rules: Program, name: String, examples: Vector[Example]): Either[String, Unit] =
    examples.iterator.map { e =>
      derive(rules, name, e.family) match
        case Left(why) => Some(why)
        case Right(got) =>
          e.of.iterator.map(y => (y, got.filter(_._2 == y).map(_._1), e.expected.filter(_._2 == y).map(_._1)))
            .collectFirst { case (y, g, x) if g != x =>
              val facts = e.family.map((p, c) => s"parent($p, $c).").mkString(" ")
              def set(s: Set[String]) = if s.isEmpty then "nobody" else s.toVector.sorted.mkString(", ")
              s"With the facts $facts the answers X of $name(X, $y) must be ${set(x)}, but your rules give ${set(g)}."
            }
    }.collectFirst { case Some(why) => why }.toLeft(())

  /** THE TRUTH, for counting: the rules and the hidden reference derive the same on `n` families never shown */
  def right(rules: Program, r: Relation, n: Int = 500): Boolean =
    val random = scala.util.Random(1000003)
    val ref = reference(r)
    Vector.fill(n)(family(6 + random.nextInt(9), random)).forall(f => derive(rules, r.name, f) == derive(ref, r.name, f))
