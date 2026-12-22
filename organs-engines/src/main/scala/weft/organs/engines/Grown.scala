package weft.organs.engines

import okay.datalog.Program
import weft.organs.{Case, Organ, Read}
import weft.organs.engines.Kin.{Family, Term}

/**
 * KIN, GROWN (specs/organs.md §16): the engine with relations the model wrote. A relation joins only through the gate:
 * what is kept on disk is its rules, and reading them back puts them to their oracle again. The reader is then offered
 * one more word, and the answer is what the rules derive. Each relation keeps a program of its own: two authors'
 * helpers of one name do not meet.
 */
object Grown:
  /** a relation that passed its gate: the word a reader is offered, its line of meaning, the rules for `predicate`,
   * and the oracle's examples it passed. `intent` names the relation the questions about it are counted by */
  final class Learned private[Grown] (val word: String, val intent: String, val predicate: String, val line: String,
      val rules: String, val examples: Vector[Authoring.Example], private[Grown] val program: Program)

  private def admitted(word: String, intent: String, predicate: String, line: String, rules: String,
      examples: Vector[Authoring.Example]): Either[String, Learned] =
    for
      _ <- Either.cond(examples.nonEmpty, (), "no example: nothing to check the rules against")
      _ <- Either.cond(word.nonEmpty && word != Read.other && !Kin.relations.contains(word), (), s"`$word` is taken")
      p <- Authoring.admit(rules, predicate)
      _ <- Authoring.gate(p, predicate, examples)
    yield new Learned(word, intent, predicate, line, rules, examples, p)

  /** a relation of `Authoring`'s list, by its own oracle of four families */
  def install(name: String, rules: String): Either[String, Learned] =
    Authoring.relations.find(_.name == name).toRight(s"no oracle for `$name`").flatMap(r =>
      admitted(r.words, name, name, lines(r.words), rules, Authoring.examples(r, 4, 1)))

  /** A RELATION AN AUTHOR NAMED ITSELF: its word, its line and its rules for `rel(X, Y)`, installed only when the
   * rules derive what the asker's examples say */
  def grow(word: String, intent: String, line: String, rules: String,
      examples: Vector[Authoring.Example]): Either[String, Learned] =
    admitted(word, intent, "rel", line, underRel(rules), examples)

  /** AN AUTHOR CALLS ITS PREDICATE BY THE RELATION'S NAME as often as `rel`: when no rule heads `rel(_,_)` and exactly
   * one binary head is used by no other predicate's rule, that one is `rel`; otherwise the rules are left as written */
  def underRel(rules: String): String =
    val rule = "([a-z]\\w*)\\(([^()]*)\\)\\s*:-([^.]*)\\.".r
    val all = rule.findAllMatchIn(rules).map(m => (m.group(1), m.group(2).count(_ == ',') + 1, m.group(3))).toVector
    val binary = all.collect { case (head, 2, _) => head }.distinct
    val top = binary.filterNot(p => all.exists((head, _, body) => head != p && s"\\b$p\\(".r.findFirstIn(body).nonEmpty))
    if binary.contains("rel") || top.size != 1 then rules else s"\\b${top.head}\\(".r.replaceAllIn(rules, "rel(")

  /** the pairs (X, Y) a word derives over a family: what tells whether a new relation is already offered */
  def pairs(learned: Vector[Learned])(word: String, f: Family): Set[(String, String)] =
    f.flatMap((a, b) => Vector(a, b)).distinct.flatMap(y =>
      answer(learned)(f, Term(word, y)).fold(_ => Vector.empty, _.map(_ -> y))).toSet

  private def written(e: Authoring.Example): String =
    def all(pairs: Iterable[(String, String)]) = pairs.map((a, b) => s"$a>$b").mkString(" ")
    s"${all(e.family)} | ${all(e.expected.toVector.sorted)} | ${e.of.mkString(" ")}"

  private def read(line: String): Authoring.Example =
    val Array(family, expected, of) = line.split("\\|", -1).map(_.trim): @unchecked
    def all(s: String) = s.split(" ").toVector.filter(_.nonEmpty).map { p =>
      val (a, b) = p.splitAt(p.indexOf('>'))
      a -> b.drop(1) }
    Authoring.Example(all(family), of.split(" ").toVector.filter(_.nonEmpty), all(expected).toSet)

  /** as text: each relation under a `% relation: word` line, what it was grown from, and its rules */
  def save(learned: Vector[Learned]): String =
    learned.map { l =>
      val oracle = l.examples.map(e => s"% example: ${written(e)}\n").mkString
      s"% relation: ${l.word}\n% intent: ${l.intent}\n% predicate: ${l.predicate}\n% line: ${l.line}\n" +
        s"$oracle${l.rules.trim}\n"
    }.mkString

  /** what was saved, gated again against the examples saved with it; a relation that fails is left out and said why.
   * A block with a name and rules alone is one of `Authoring`'s list */
  def load(text: String): (Vector[Learned], Vector[String]) =
    val (refused, learned) = text.split("(?m)^% relation: ").toVector.filter(_.trim.nonEmpty).map { block =>
      val all = block.linesIterator.toVector
      val word = all.head.trim
      def header(name: String) = all.collect { case l if l.startsWith(s"% $name: ") => l.drop(name.length + 4).trim }
      val rules = all.tail.filterNot(_.startsWith("%")).mkString("\n").trim
      val got = header("predicate").headOption match
        case None => install(word, rules)
        case Some(predicate) => admitted(word, header("intent").head, predicate, header("line").head, rules,
          header("example").map(read))
      got.left.map(why => s"$word: $why")
    }.partitionMap(identity)
    (learned, refused)

  def answer(learned: Vector[Learned])(f: Family, t: Term): Either[String, Vector[String]] =
    learned.find(_.word == t.relation) match
      case Some(l) => Authoring.derive(l.program, l.predicate, f).map(_.collect { case (x, t.person) => x }.toVector.sorted)
      case None => Kin.answer(f, t)

  /** `open`: the reader may say the question means none of the relations */
  def organ(learned: Vector[Learned], open: Boolean = false): Organ[Family, Term, Vector[String]] =
    Organ("kin", s"1+${learned.size}", Kin.meanings(Kin.relations ++ learned.map(_.word), open), answer(learned))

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
  val phrasings: Map[String, Vector[String]] = Map(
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
    val all = for l <- learned; words <- phrasings(l.intent) yield (l, words)
    if all.isEmpty then Vector.empty
    else Vector.tabulate(n) { i =>
      val (l, words) = all(i % all.size)
      val term = Term(l.word, names(random.nextInt(names.size)))
      Case(over, words.replace("{x}", term.person), term,
        answer(learned)(over, term).fold(e => sys.error(e), identity))
    }
