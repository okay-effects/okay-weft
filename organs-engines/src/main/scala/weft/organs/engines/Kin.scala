package weft.organs.engines

import okay.datalog.{Atom, Eval, Fact, Parse, Term as Value}
import okay.frames.{Choice, Hole, Space}
import weft.organs.{Case, Organ, Read}

/** KINSHIP OVER GIVEN FACTS: which relation, of whom. The reading is the model's; the answer is what okay-datalog
 * derives from the parents — a model holding no facts answers over any family */
object Kin:
  /** who is whose parent */
  type Family = Vector[(String, String)]

  val relations: Vector[String] =
    Vector("parents", "children", "grandparents", "grandchildren", "siblings", "ancestors", "descendants")

  private val rules = Parse.program("""
    parents(X, Y) :- parent(X, Y).
    children(X, Y) :- parent(Y, X).
    grandparents(X, Z) :- parent(X, Y), parent(Y, Z).
    grandchildren(X, Z) :- grandparents(Z, X).
    siblings(X, Y) :- parent(P, X), parent(P, Y), X != Y.
    ancestors(X, Z) :- parent(X, Z).
    ancestors(X, Z) :- parent(X, Y), ancestors(Y, Z).
    descendants(X, Z) :- ancestors(Z, X).
  """).fold(e => sys.error(e), identity)

  /** the `relation` of `person` */
  final case class Term(relation: String, person: String)

  private def people(f: Family): Vector[String] = f.flatMap((a, b) => Vector(a, b)).distinct.sorted
  private def named(f: Family, text: String): Vector[String] =
    val words = text.toLowerCase.split("\\W+").toSet
    people(f).filter(p => words(p.toLowerCase))

  val Meanings: Space[Family, Term] = meanings(relations)

  /** the space over these relation words: `Grown` offers more. `open`: the relation may also be `Read.other` */
  def meanings(words: Vector[String], open: Boolean = false): Space[Family, Term] = new Space[Family, Term]:
    def name = "kin"
    def next(f: Family, text: String, chosen: Vector[Choice]) = chosen.size match
      case 0 => Some(Hole("relation", if open then words :+ Read.other else words))
      case 1 => Some(Hole("person", named(f, text)))
      case _ => None
    def assemble(f: Family, chosen: Vector[Choice]) = chosen.map(_.option) match
      case Vector(relation, person) if words.contains(relation) => Some(Term(relation, person))
      case _ => None
    def path(f: Family, t: Term) = Vector(Choice("relation", t.relation), Choice("person", t.person))
    def say(f: Family, t: Term, language: String) = s"the ${t.relation} of ${t.person}"
    def parse(f: Family, words: String, language: String) = words match
      case s"the $relation of $person" if words.contains(relation) => Some(Term(relation, person))
      case _ => None

  /** WHAT EACH WORD MEANS, a line a reader is shown beside it: a word alone does not say «both parents», nor which way
   * «ancestors» goes (specs/organs.md §20) */
  val lines: Map[String, String] = Map(
    "parents" -> "the mother and father of the person",
    "children" -> "the sons and daughters of the person",
    "grandparents" -> "the parents of the person's parents, two generations up",
    "grandchildren" -> "the children of the person's children, two generations down",
    "siblings" -> "anyone who has at least one parent the same as the person",
    "ancestors" -> "everyone earlier in the line, up from the person: parents, their parents and so on",
    "descendants" -> "everyone later in the line, down from the person: children, their children and so on",
    Read.other -> "none of the other options")

  /** the names X with `relation(X, person)`, sorted */
  def answer(f: Family, t: Term): Either[String, Vector[String]] =
    Eval.run(rules, f.map((parent, child) => Fact("parent", Vector(parent, child))))
      .map(_.query(Atom(t.relation, Vector(Value.Var("X"), Value.Const(t.person)))).map(_("X")).sorted)

  val organ: Organ[Family, Term, Vector[String]] = Organ("kin", "1", Meanings, answer)

  val family: Family = Vector("Olga" -> "Anna", "Petr" -> "Anna", "Olga" -> "Boris", "Petr" -> "Boris",
    "Anna" -> "Vera", "Ivan" -> "Vera", "Anna" -> "Gleb", "Ivan" -> "Gleb", "Vera" -> "Dina", "Boris" -> "Egor")

  private val phrasings: Vector[(String, String)] = Vector(
    "parents" -> "Who are {x}'s mother and father?",
    "parents" -> "Кто родители? Человека зовут {x}.",
    "children" -> "Whom did {x} give birth to or father?",
    "children" -> "Is {x} anyone's mum or dad? Of whom?",
    "grandparents" -> "Name the grandmother and grandfather of {x}.",
    "grandchildren" -> "Who calls {x} grandma or grandpa?",
    "siblings" -> "Does {x} have brothers or sisters?",
    "siblings" -> "Who grew up with {x} under the same parents?",
    "ancestors" -> "List everyone {x} descends from.",
    "descendants" -> "Who comes down the family line from {x}?")

  /** `n` questions over `family`, the phrasings in turn; the same `seed`, the same questions */
  def cases(n: Int, seed: Int, over: Family = family): Vector[Case[Family, Term, Vector[String]]] =
    val random = scala.util.Random(seed)
    val names = people(over)
    Vector.tabulate(n) { i =>
      val (relation, words) = phrasings(i % phrasings.size)
      val term = Term(relation, names(random.nextInt(names.size)))
      Case(over, words.replace("{x}", term.person), term, answer(over, term).fold(e => sys.error(e), identity))
    }
