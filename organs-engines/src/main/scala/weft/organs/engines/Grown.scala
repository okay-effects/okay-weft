package weft.organs.engines

import okay.datalog.Program
import weft.organs.{Case, Organ}
import weft.organs.engines.Kin.{Family, Term}

/**
 * KIN, GROWN (specs/organs.md §16): the engine with relations the model wrote. A relation joins only through the gate:
 * what is kept on disk is its rules, and reading them back puts them to their oracle again. The reader is then offered
 * one more word, and the answer is what the rules derive. Each relation keeps a program of its own: two authors'
 * helpers of one name do not meet.
 */
object Grown:
  /** a relation that passed its gate */
  final class Learned private[Grown] (val relation: Authoring.Relation, val rules: String, private[Grown] val program: Program)

  /** the only way to a `Learned`: the rules admitted and right on the oracle's four families */
  def install(name: String, rules: String): Either[String, Learned] =
    for
      r <- Authoring.relations.find(_.name == name).toRight(s"no oracle for `$name`")
      p <- Authoring.admit(rules, name)
      _ <- Authoring.gate(p, name, Authoring.examples(r, 4, 1))
    yield new Learned(r, rules, p)

  /** as text: each relation under a `% relation: name` line */
  def save(learned: Vector[Learned]): String =
    learned.map(l => s"% relation: ${l.relation.name}\n${l.rules.trim}\n").mkString

  /** what was saved, gated again; a relation that fails is left out and said why */
  def load(text: String): (Vector[Learned], Vector[String]) =
    val (refused, learned) = text.split("(?m)^% relation: ").toVector.filter(_.trim.nonEmpty).map { block =>
      val (name, rules) = block.splitAt(block.indexOf('\n'))
      install(name.trim, rules.trim).left.map(why => s"${name.trim}: $why")
    }.partitionMap(identity)
    (learned, refused)

  def answer(learned: Vector[Learned])(f: Family, t: Term): Either[String, Vector[String]] =
    learned.find(_.relation.words == t.relation) match
      case Some(l) => Authoring.derive(l.program, l.relation.name, f).map(_.collect { case (x, t.person) => x }.toVector.sorted)
      case None => Kin.answer(f, t)

  /** `open`: the reader may say the question means none of the relations */
  def organ(learned: Vector[Learned], open: Boolean = false): Organ[Family, Term, Vector[String]] =
    Organ("kin", s"1+${learned.size}", Kin.meanings(Kin.relations ++ learned.map(_.relation.words), open),
      answer(learned))

  /** the lines of the relations an author may add, by their reader's words; with `Kin`'s own */
  val lines: Map[String, String] = Kin.lines ++ Map(
    "great-grandparents" -> "the parents of the grandparents, three generations up",
    "co-parents" -> "the other mother or father of the person's children",
    "full siblings" -> "only those with both parents the same as the person",
    "half siblings" -> "only those with exactly one parent the same as the person",
    "uncles and aunts" -> "the brothers and sisters of the person's parents",
    "cousins" -> "the children of the person's uncles and aunts",
    "step-parents" -> "a partner of the person's parent who is not the person's own parent",
    "parents-in-law" -> "the parents of the person's partner",
    "childless descendants" -> "only the descendants who have no children",
    "founding ancestors" -> "only the ancestors whose own parents are unknown",
    "only children" -> "a child of the person who has no brothers or sisters")

  /** how a person asks for each relation an author may add */
  private val phrasings: Map[String, Vector[String]] = Map(
    "great_grandparent" -> Vector("Who are {x}'s great-grandmother and great-grandfather?", "Кто прадеды? Речь о {x}."),
    "coparent" -> Vector("With whom does {x} have children?", "Who is the other parent of {x}'s kids?"),
    "full_sibling" -> Vector("Who has both the same mother and the same father as {x}?", "Есть ли у {x} родные братья и сёстры?"),
    "half_sibling" -> Vector("Who shares only one parent with {x}?", "Does {x} have a half-brother or half-sister?"),
    "uncle_or_aunt" -> Vector("Who is an aunt or an uncle to {x}?", "Кто дяди и тёти? Человека зовут {x}."),
    "cousin" -> Vector("Who are {x}'s cousins?", "Is anyone a cousin of {x}?"),
    "step_parent" -> Vector("Does {x} have a stepmother or stepfather?", "Who is a step-parent to {x}?"),
    "parent_in_law" -> Vector("Who is {x}'s mother-in-law or father-in-law?", "Кто тёща, свекровь, тесть? Речь о {x}."),
    "childless_descendant" -> Vector("Which of {x}'s descendants have no children?", "Who at the end of {x}'s line has no kids?"),
    "founding_ancestor" -> Vector("Where does {x}'s line begin — which ancestors have no parents on record?",
      "Who are the founders of {x}'s family line?"),
    "only_child" -> Vector("Who is an only child of {x}?", "Does {x} have a child with no brothers or sisters?"))

  /** `n` questions about the learned relations, the phrasings in turn */
  def cases(learned: Vector[Learned], n: Int, seed: Int,
      over: Family = Kin.family): Vector[Case[Family, Term, Vector[String]]] =
    val random = scala.util.Random(seed)
    val names = over.flatMap((a, b) => Vector(a, b)).distinct.sorted
    val all = for l <- learned; words <- phrasings(l.relation.name) yield (l, words)
    if all.isEmpty then Vector.empty
    else Vector.tabulate(n) { i =>
      val (l, words) = all(i % all.size)
      val term = Term(l.relation.words, names(random.nextInt(names.size)))
      Case(over, words.replace("{x}", term.person), term,
        answer(learned)(over, term).fold(e => sys.error(e), identity))
    }
