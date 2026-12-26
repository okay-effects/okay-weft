package weft.steps

import okay.proof.{Formula, Sort, Term}
import okay.proof.Formula.*
import okay.proof.Kernel.Thm
import okay.proof.Term.V

/** what a task asks, over its unknowns */
enum Ask:
  case Find(names: List[String])
  case Prove(says: String)

  /** is it so? */
  case Decide(says: String)
  case Max(of: String)
  case Min(of: String)

final case class Unknown(name: String, meaning: String, integer: Boolean)

/** a condition: the prose's own words, and what they say */
final case class Given(quote: String, says: String)

/** THE TASK READ: what the kernel is told. Nothing here says the answer: nobody knows it. `others`: other readings
 * made of the text, not the same as this one; an answer they do not give too is not given as the answer. `asks`: other
 * questions it was read to ask, and that stayed in doubt: then no answer is given as the answer */
final case class Task(
    text: String,
    unknowns: List[Unknown],
    givens: List[Given],
    ask: Ask,
    others: List[List[Given]] = Nil,
    asks: List[Ask] = Nil
)

enum Move:
  case Claim(says: String)
  case Cases(says: String)
  case Suppose(says: String)
  case Conclude(says: String)
  case Try(says: String)
  case Drop
  case Answer(says: String)

/** what became of a move */
enum Verdict:
  /** a fact now */
  case Proved(what: String)

  /** an example fits everything known and breaks the claim */
  case NotSo(example: String)

  /** neither proved nor broken: not accepted */
  case Open(why: String)

  /** the move cannot be made here, or its text is no statement */
  case Unfit(why: String)
  case Seen(observation: String)
  case Opened(what: String)

/** one turn: the move, why it was made (the proposer's words, which prove nothing), the verdict */
final case class Turn(move: Move, why: String, verdict: Verdict)

/** what the proposer sees */
final case class View(task: Task, facts: List[(String, String)], branches: List[String], turns: List[Turn], left: Int,
    best: Option[String] = None, found: List[String] = Nil)

/** THE PROPOSER: the next step from what is known, and why. A model, a person, a script — it is trusted for nothing.
 * (A function, not an effect: the judge runs a program of its own for each proof, and one program is not run inside
 * another. The solver is a plain machine: state and move in, state and verdict out.) */
type Proposer = View => (Move, String)

enum Outcome:
  /** proved, and each value it gives shown possible by an example; `rests`: the conditions the proof used */
  case Solved(answer: String, examples: List[String], rests: List[String], proof: Thm)
  case Yes(proof: Thm)

  /** an example fits the conditions and breaks what was asked */
  case No(example: String)

  /** the conditions contradict each other */
  case Impossible(rests: List[String], proof: Thm)

  /** `end` was reached, and it is another one where the text is read with (or without) `condition` */
  case Unsettled(condition: String, end: Outcome)
  /** the conditions contradict each other as they were read, and the model, solving freely, finds `other`: one of the
   * two is wrong, and more often than not the reading */
  case Disputed(other: String, end: Outcome)
  case GaveUp(known: List[String])

final case class Run(outcome: Outcome, turns: List[Turn])

/** A TASK SOLVED STEP BY STEP (specs/steps.md): the proposer moves, the judge decides what became known */
final class Steps private (val task: Task, st: Statement, conditions: List[(String, Formula)], judge: Judge):
  import Steps.*

  private val asked: Either[String, Goal] = task.ask match
    case Ask.Find(ns) => Right(Goal.Values(ns.map(n => st.variables(st.names.indexOf(n)))))
    case Ask.Prove(s) => st.read(s).map(Goal.Statement(_, open = false))
    case Ask.Decide(s) => st.read(s).map(Goal.Statement(_, open = true))
    case Ask.Max(s) => st.readTerm(s).map(Goal.Bound(_, most = true))
    case Ask.Min(s) => st.readTerm(s).map(Goal.Bound(_, most = false))

  private val integers = st.variables.zip(task.unknowns).collect { case (v, u) if u.integer => v }.toSet
  private def definitions: List[Formula] = st.definitions.flatMap(_.says)
  private def examples(fs: List[Formula], most: Int = 1): List[Map[V, Rat]] =
    Examples(st.variables, integers, st.definitions).find(fs, most)
  private def show(f: Formula): String = Statement.show(f, st.definitions)
  private def show(m: Map[V, Rat]): String = st.variables.map(v => s"${v.name} = ${m(v)}").mkString(", ")

  /** the other readings made of the text, by those who differed */
  private lazy val others: List[List[(String, Formula)]] =
    task.others.map { gs =>
      val fs = gs.flatMap(g => st.read(g.says).toOption.toList.flatMap(Statement.parts).map(f => show(f) -> f))
      val speaks = fs.flatMap(_._2.free).toSet
      // a name this reading has no use for ("s, their sum") is no doubt of what it was made to stand for
      val names = conditions.map(_._2).flatMap(Statement.parts).collect {
        case f @ Eq(v: V, t) if !speaks(v) && !t.free(v) => v -> f
        case f @ Eq(t, v: V) if !speaks(v) && !t.free(v) => v -> f
      }.distinctBy(_._1).map(_._2)
      fs ++ names.map(f => show(f) -> f)
    }

  /** THE END HOLDS HOWEVER THE TEXT WAS READ: every condition the proof uses follows from each of the other readings,
   * and what was shown possible (each value answered) is possible under it too, by an example of its own. Judged by
   * meaning: the same condition is written in many ways */
  private def settled(end: Outcome): Outcome =
    def hangs(proof: Option[Thm]): Option[String] =
      others.iterator.flatMap { other =>
        val fs = other.map(_._2) ++ definitions
        val known = fs.map(judge.assume)
        val used = conditions.map(_._2).filter(f => proof.exists(_.hyps.contains(f))).flatMap(Statement.parts)
        def possible(f: Formula) = reaching(f :: fs).nonEmpty || roots && Real(st.variables).solutions(fs).nonEmpty
        used.find(f => judge.prove(f, known).isEmpty).map(show).orElse(
          if shown.forall(possible) then None
          // the condition of the other reading that this one does not make: it is what the answer hangs on
          else other.find((_, f) => judge.prove(f, conditions.map(c => judge.assume(c._2))).isEmpty)
            .orElse(other.headOption).map(_._1))
      }.nextOption()
    (end match
      case Outcome.Solved(_, _, _, t) => hangs(Some(t))
      case Outcome.Yes(t) => hangs(Some(t))
      case Outcome.Impossible(_, t) => hangs(Some(t))
      case Outcome.No(_) => hangs(None)
      case _ => None
    ).orElse(task.asks.headOption.map(a => s"the question: ${Reading.ask(a)}").filter(_ => ended(end)))
      .fold(end)(Outcome.Unsettled(_, end))

  private def ended(o: Outcome): Boolean = o match
    case Outcome.GaveUp(_) | Outcome.Unsettled(_, _) | Outcome.Disputed(_, _) => false
    case _ => true

  /** what an end was shown possible by an example of: each value answered, the bound reached, the statement broken */
  private var shown: List[Formula] = Nil

  /** the best value met where the largest or smallest is asked: of examples that fit every condition */
  private def better(old: Option[(Rat, String)], move: Move): Option[(Rat, String)] = asked match
    case Right(g @ Goal.Bound(e, most)) =>
      val fs = move match
        case Move.Try(t) => st.read(tried(t)).toOption.toList
        case Move.Claim(t) => st.read(t).toOption.map(Statement.not).toList
        case Move.Answer(t) => bound(g, t).toOption.map(Statement.not).toList
        case _ => Nil
      val met = fs.flatMap(fitting).flatMap(m => valued(g, m))
      met.filter((n, _) => old.forall((o, _) => n != o && (n.compare(o) > 0) == most)).headOption
        .map(climbed(g, _)).orElse(old)
    case _ => None

  private def fitting(f: Formula): Option[Map[V, Rat]] =
    examples(f :: conditions.map(_._2) ++ definitions).headOption
  private def valued(g: Goal.Bound, m: Map[V, Rat]): Option[(Rat, String)] =
    Examples(st.variables, integers, st.definitions).value(g.e, m).map(_ -> seen(m))

  /** THE BEST EXAMPLE FIRST, then the proof that nothing is better: from an example to a better one, in steps that
   * double while there is one and halve where there is none. An observation: a better one may still be */
  private def climbed(g: Goal.Bound, from: (Rat, String)): (Rat, String) =
    val until = System.nanoTime() + 4_000_000_000L
    @annotation.tailrec
    def go(at: (Rat, String), by: BigInt, rising: Boolean): (Rat, String) =
      if System.nanoTime() > until then at
      else
        beyond(g, at._1, by).flatMap(fitting).flatMap(valued(g, _)) match
          case Some(up) => go(up, if rising then by * 2 else by, rising)
          case None if by > 1 => go(at, by / 2, rising = false)
          case None if by == 1 && !st.variables.forall(_.sort == Sort.Int) => go(at, 0, rising = false)
          case None => at
    go(from, 1, rising = true)

  /** the best there is, where the conditions are linear: worked out exactly (`Corners`). An observation too: that
   * nothing is better is still to be proved */
  private def exact(g: Goal.Bound): Option[(Rat, String)] =
    val look = Examples(st.variables, integers, st.definitions, budget = 20_000)
    Corners.best(st.variables, integers, conditions.map(_._2) ++ definitions, look, g.e, g.most).flatMap(valued(g, _))
      // none: they may be better without end
      .filter(b => beyond(g, b._1, 1).forall(f => look.find(f :: conditions.map(_._2) ++ definitions).isEmpty))
  private def corners(fs: List[Formula]): List[Map[V, Rat]] =
    if integers.nonEmpty || st.variables.exists(_.sort == Sort.Int) then Nil
    else
      val look = Examples(st.variables, integers, st.definitions)
      Corners(st.variables, fs).getOrElse(Nil).filter(m => fs.forall(look.truth(_, m).contains(true)))

  /** an example of `fs`, be it one of fractions no search by size comes to */
  private def reaching(fs: List[Formula]): Option[Map[V, Rat]] =
    examples(fs).headOption.orElse(corners(fs).headOption)

  /** better than `n` by `by` at least; by 0: better at all */
  private def beyond(g: Goal.Bound, n: Rat, by: BigInt): Option[Formula] =
    val (op, to) = if g.most then (">", n + Rat(by)) else ("<", n - Rat(by))
    st.read(s"(${show(Eq(g.e, g.e)).split(" = ").head}) $op${if by == 0 then "" else "="} $to").toOption

  /** a try proves nothing: remarks after the statement are let be */
  private def tried(t: String): String =
    if st.read(t).isRight then t else t.split(raw"\.\s| satisf| gives").head

  /** an example met on the way: where the largest or smallest is asked, with what it comes to */
  private def seen(m: Map[V, Rat]): String = show(m) + (asked match
    case Right(Goal.Bound(e, _)) => Examples(st.variables, integers, st.definitions).value(e, m).fold("")(n =>
        s" (${show(Eq(e, e)).split(" = ").head} = $n)")
    case _ => "")

  private val givenFacts = conditions.zipWithIndex.map { case ((_, f), i) => Fact(s"g${i + 1}", judge.assume(f)) }

  /** the known in scope: the outer branches' and this one's, and the definitions of remainders spoken of */
  private def known(s: State): List[Thm] = s.frames.flatMap(_.facts).map(_.thm) ++ definitions.map(judge.assume)
  private def view(s: State, left: Int): View = View(
    task,
    s.frames.reverse.flatMap(_.facts.reverse).map(f => f.id -> show(f.thm.concl)),
    s.frames.reverse.collect { case f if f.about.nonEmpty => f.about },
    s.turns.reverse,
    left,
    s.best.map((n, e) => if unbeaten(s, n) then s"$e. It is PROVED that nothing is better: answer $n" else e),
    found
  )

  /** WHAT FITS, FIRST, then the proof that nothing else does: the values of what is asked in examples of the
   * each search with those met left out. None where they are many. An observation: there may be others */
  private lazy val found: List[String] = asked match
    case Right(Goal.Values(vs)) =>
      def also(met: List[Formula]): List[Formula] =
        if met.length > 8 then Nil
        else
          examples(met.map(Statement.not) ++ conditions.map(_._2) ++ definitions).headOption match
            case Some(m) if vs.forall(m(_).whole) =>
              also(met :+ vs.map(v => Eq(v, literal(v, m(v).n)): Formula).reduceRight(And(_, _)))
            case Some(_) => Nil
            case None => met
      whole.map(t => Statement.options(t.concl)).fold(also(Nil))(os => if os.length > 8 then Nil else os).map(show)
    case _ => Nil

  /** EVERY ANSWER AND THAT THERE IS NO OTHER, at once, where the tree of cases can be gone through whole */
  private lazy val whole: Option[Thm] = asked match
    case Right(Goal.Values(vs)) =>
      tree.every(vs, conditions.map(c => judge.assume(c._2)) ++ definitions.map(judge.assume)).filter(_.concl != False)
    case _ => None

  /** the best value met is a bound proved for the whole task */
  private def unbeaten(s: State, n: Rat): Boolean = asked match
    case Right(g: Goal.Bound) => bound(g, n.toString).exists(f => s.frames.last.facts.exists(_.thm.concl == f))
    case _ => false
  private def rests(t: Thm): List[String] =
    conditions.collect { case (q, f) if t.hyps.contains(f) => s"${show(f)}  (\"$q\")" }

  /** THE FIRST STEP is plain, where the search has found examples: that there are no others, or none better. Made here,
   * judged as any step; a better one shown against it is taken in its place. Not proved, the proposer goes on */
  private def plainly(s: State): Option[(Move, String)] =
    val says = asked match
      case Right(_: Goal.Values) if s.turns.isEmpty && found.nonEmpty => Some(found.map(f => s"($f)").mkString(" or "))
      case Right(g: Goal.Bound) if s.turns.length < 3 && s.turns.forall(_.verdict.isInstanceOf[Verdict.NotSo]) =>
        s.best.flatMap((n, _) => bound(g, n.toString).toOption).map(show)
      case _ => None
    says.map(t => (Move.Claim(t), "the search found no other, or none better"))

  /** `plain`: the first step made without the proposer, where it is plain */
  def solve(next: Proposer, budget: Int = 40, heard: Turn => Unit = _ => (), plain: Boolean = false): Run =
    @annotation.tailrec
    def go(s: State, left: Int): Run =
      if left <= 0 then Run(Outcome.GaveUp(s.frames.last.facts.reverse.map(f => show(f.thm.concl))), s.turns.reverse)
      else
        val own = if plain then plainly(s) else None
        val (move, why) = own.getOrElse(next(view(s, left)))
        val (after1, verdict) =
          if refused(s, move) then
            (Right(s), Again)
          else step(s, move)
        val turn = Turn(move, why, verdict)
        heard(turn)
        after1 match
          case Left(end) => Run(settled(end), (turn :: s.turns).reverse)
          case Right(n) =>
            go(n.copy(turns = turn :: s.turns, best = better(s.best, move)), if own.isEmpty then left - 1 else left)
    val best = asked.toOption.collect { case g: Goal.Bound => g }
      .flatMap(g => exact(g).orElse(fitting(True).flatMap(valued(g, _)).map(climbed(g, _))))
    closed(State(List(Frame("", givenFacts.reverse, Kind.Root)), Nil, 1, best)) match
      case Left(end) => Run(settled(end), Nil)
      case Right(s) => go(s, budget)

  /** the move was made since the last thing learnt, and came to nothing */
  private def refused(s: State, m: Move): Boolean =
    s.turns.takeWhile(_.verdict match
      case Verdict.Proved(_) | Verdict.Opened(_) => false
      case _ => true).exists(_.move == m)

  private type Next = (Either[Outcome, State], Verdict)

  private def step(s: State, move: Move): Next =
    def read(text: String)(f: Formula => Next): Next = st.read(text) match
      case Left(why) => (Right(s), Verdict.Unfit(why))
      case Right(g) => f(g)
    move match
      case Move.Claim(t) => read(t)(claim(s, _))
      case Move.Cases(t) => read(t) { f =>
          val held = known(s).map(_.concl)
          if Statement.options(f).exists(o => Statement.parts(o).forall(held.contains)) then
            (Right(s), Verdict.Unfit("one of these is known already here: go on from it"))
          else if Statement.options(f).length < 2 then
            (Right(s), Verdict.Unfit("cases are written with 'or': x = 1 or x = 2"))
          else
            proved(s, f) { t =>
              val frame: Kind.Case = new Kind.Case(t, Nil)
              after(
                enter(s, frame),
                Verdict.Opened(s"the cases cover everything; the first: ${show(Statement.options(f).head)}")
              )
            }
        }
      case Move.Suppose(t) => read(t) { f =>
          after(
            s.copy(
              frames = Frame(
                s"supposing ${show(f)}",
                List(Fact(s"s${s.count}", judge.assume(f))),
                Kind.Supposed(f)
              ) :: s.frames,
              count = s.count + 1
            ),
            Verdict.Opened(s"supposing ${show(f)}")
          )
        }
      case Move.Conclude(t) => s.frames.head.kind match
          case Kind.Root => step(s, Move.Claim(t))
          case _ if st.read(t).isLeft && t.toLowerCase.matches("(?s).*(impossible|contradict).*") =>
            proved(s, False)(ended(s, _, Verdict.Proved("a contradiction")))
          case _ => read(t)(f => proved(s, f)(t => ended(s, t, Verdict.Proved(show(f)))))
      case Move.Drop => s.frames.head.kind match
          case Kind.Supposed(_) => (Right(s.copy(frames = s.frames.tail)), Verdict.Opened("the supposition is left"))
          case _ => (Right(s), Verdict.Unfit("only a supposition can be dropped: a case must be closed or concluded"))
      case Move.Try(t) => read(tried(t)) { f =>
          examples(f :: known(s).map(_.concl), 6) match
            case Nil => (Right(s), Verdict.Seen("no small example fits (this proves nothing)"))
            case es => (
                Right(s),
                Verdict.Seen(
                  s"${if es.length < 6 then "small examples that fit" else "the first small examples that fit"}: ${
                      es.map(seen).mkString("; ")
                    } (this proves nothing)"
                )
              )
        }
      case Move.Answer(t) =>
        // the whole answer may be found from inside a branch: judged first by what is known outside it
        val whole = answer(s.copy(frames = s.frames.takeRight(1)), t)
        if s.frames.length == 1 || whole._1.isLeft then whole
        else
          // an answer given inside a branch is what that branch comes to: the others are still to be gone through
          asked match
            case Right(_: Goal.Values) => step(s, Move.Conclude(t))
            case Right(g: Goal.Bound) => bound(g, t).fold(
                why => (Right(s), Verdict.Unfit(why)),
                f => proved(s, f)(t => ended(s, t, Verdict.Proved(show(f))))
              )
            case _ => (Right(s), Verdict.Unfit(s"you are inside \"${s.frames.head.about}\": conclude it first"))

  private def tree = Tree(judge, st.variables, integers, st.definitions)

  /** `f` proved here, or why it is not known */
  private def proved(s: State, f: Formula)(next: Thm => Next): Next =
    def against(e: Map[V, Rat]): Next =
      // several things claimed at once: which of them is wrong
      val look = Examples(st.variables, integers, st.definitions)
      val parts = Statement.parts(f)
      val wrong = parts.filter(look.truth(_, look.remainders(e)).contains(false))
      val which =
        if parts.length < 2 || wrong.isEmpty then "" else s" [not so there: ${wrong.map(show).mkString("; ")}]"
      (Right(s), Verdict.NotSo(seen(e) + which))
    if whole.exists(_.concl == f) then next(whole.get)
    else tree.prove(f, known(s)) match
      case Tree.Found.Proved(t) => next(t)
      case Tree.Found.Against(e) => against(e)
      case Tree.Found.Open => examples(Statement.not(f) :: known(s).map(_.concl)).headOption match
          case Some(e) => against(e)
          case None => judge.prove(f, known(s)).orElse(byRemainders(s, f)) match
              case Some(t) => next(t)
              case None => (Right(s), Verdict.Open("no proof found and no example against it: take a smaller step"))

  /** of a remainder of a product (`(a*b + a^2) mod 9`): gone through by the remainders of its unknowns, in each of
   * which it is a number; the kernel joins the cases. Each is proved from the few facts it is about */
  private def byRemainders(s: State, f: Formula): Option[Thm] =
    val until = System.nanoTime() + 15_000_000_000L
    st.definitions.collectFirst {
      case m: Statement.Mod if Judge.product(m.of) && m.of.free.size <= 2 && m.by.pow(m.of.free.size) <= 400 &&
          m.of.free.forall(v => integers(v) && st.variables.contains(v)) => m
    }.flatMap { m =>
      val xs = m.of.free.toList
      /** the unknown's remainders, one of which it has; and of each whether the conditions rule it out */
      val ways = xs.flatMap { x =>
        st.read((0 until m.by.toInt).map(i => s"${x.name} mod ${m.by} = $i").mkString(" or ")).toOption.flatMap { w =>
          // the names made for its other remainders speak of it too
          val names = st.definitions.collect { case d: Statement.Mod if d.of.free == Set(x) => Set(d.times, d.rest) }
            .foldLeft(Set(x))(_ ++ _)
          val about = known(s).filter(t => t.concl.free.nonEmpty && t.concl.free.subsetOf(names))
          val look = Examples(st.variables, integers, st.definitions, budget = 20_000)
          judge.prove(w, about, 2).map(_ -> Statement.options(w).map { o =>
            val here = judge.assume(o) :: about
            o -> (if look.find(here.map(_.concl)).nonEmpty then None else judge.contradiction(here))
          })
        }
      }
      val from = known(s).filter(t => (t.concl.free & xs.toSet).isEmpty) ++
        (m :: st.definitions.collect { case d: Statement.Mod if d.by == m.by && xs.contains(d.of) => d })
          .flatMap(_.says).map(judge.assume)
      def go(ways: List[(Thm, List[(Formula, Option[Thm])])], from: List[Thm]): Option[Thm] = ways match
        case _ if System.nanoTime() > until => None
        case Nil => judge.prove(f, from, 2)
        case (t, options) :: rest =>
          val ends = options.iterator.map((o, no) => no.orElse(go(rest, judge.assume(o) :: from)))
            .takeWhile(_.isDefined).flatten.toList
          Option.when(ends.length == options.length)(judge.merge(t, ends))
      if ways.length < xs.length then None else go(ways, from)
    }

  private def claim(s: State, f: Formula): Next =
    if known(s).exists(_.concl == f) then (
        Right(s),
        Verdict.Unfit(
          if s.frames.length == 1 then "known already"
          else s"known already: conclude it, and \"${s.frames.head.about}\" is done"
        )
      )
    else
      // what holds outside the branch too is known there: it is not lost, nor to be proved in each of the others
      val root = s.copy(frames = s.frames.takeRight(1))
      def outside = Option.when(s.frames.length > 1 && examples(Statement.not(f) :: known(root).map(_.concl)).isEmpty)(
        judge.prove(f, known(root), 2)
      ).flatten
      outside match
        case Some(t) => after(s.learnOutside(t), Verdict.Proved(s"${show(f)} (in every case, not only here)"))
        case None => proved(s, f)(t => after(s.learn(t), Verdict.Proved(show(f))))

  /** the state after a move, its innermost branch closed if it contradicts itself, or if it is a case that leaves one
   * value for everything asked, or nothing better than the best example: such a case is done, and saying so is no step
   * of the task */
  private def after(before: State, verdict: Verdict): Next =
    val next = went(before, verdict)
    next._1.toOption.flatMap(answered).fold(next)(end =>
      (Left(end), next._2 match
        case Verdict.Proved(w) => Verdict.Proved(s"$w; that is the whole answer")
        case Verdict.Opened(w) => Verdict.Proved(s"$w; the whole answer is known".stripPrefix("; "))
        case v => v))

  /** WHAT IS ASKED IS KNOWN, AND SHOWN POSSIBLE: the task is over, and saying so is no step of it. (Left to the
   * proposer, an answer known before its first step was gone over until the steps ran out) */
  private def answered(s: State): Option[Outcome] =
    val root = s.copy(frames = s.frames.takeRight(1))
    val whole = asked match
      // a statement: each time something new is known of the whole task, whether it follows now
      case Right(Goal.Statement(g, open)) if root.frames.last.facts.length != asOf =>
        val first = asOf < 0
        asOf = root.frames.last.facts.length
        val against = if first && open then examples(Statement.not(g) :: conditions.map(_._2) ++ definitions).headOption
        else None
        against.foreach(_ => shown = List(Statement.not(g)))
        return against.map(e => Outcome.No(show(e))).orElse(judge.prove(g, known(root), 2).map(Outcome.Yes(_)))
      case Right(Goal.Values(vs)) =>
        root.frames.last.facts.take(3).map(_.thm.concl)
          .filter(f => Statement.options(f).forall(o => gives(vs, o) && valued(vs, o))).map(show)
      case Right(_: Goal.Bound) => s.best.map(_._1).filter(unbeaten(s, _)).map(_.toString).toList
      case _ => Nil
    whole.iterator.flatMap(answer(root, _)._1.left.toOption).nextOption()

  private var asOf = -1

  /** the number itself: `x = 3`, where `x + 1 = 4` is a condition as good, and no answer to stop at */
  private def valued(vs: List[V], o: Formula): Boolean = vs.forall(v =>
    Statement.parts(o).exists { case Eq(a, b) => Set(a, b)(v) && Set(a, b).exists(_.free.isEmpty); case _ => false })

  /** a number for each of what is asked */
  private def gives(vs: List[V], o: Formula): Boolean = vs.forall(v =>
    Statement.parts(o).exists {
      case Eq(a, b) => Set(a, b).exists(_ == v) && Set(a, b).exists(_.free.isEmpty) || (a.free ++ b.free) == Set(v)
      case _ => false
    }
  )

  private def went(before: State, verdict: Verdict): Next =
    val (s, v) = counted(before).fold((before, verdict))(t =>
      (before.learn(t), verdict match
        case Verdict.Proved(w) => Verdict.Proved(s"$w; so ${show(t.concl)}")
        case Verdict.Opened(w) if w.nonEmpty => Verdict.Opened(s"$w; so ${show(t.concl)}")
        case _ => verdict))
    val known_ = known(s)
    examples(known_.map(_.concl), 2) match
      case Nil => judge.contradiction(known_) match
          case None => (Right(s), v)
          case Some(no) => contradicted(s, no, v)
      case List(m) => (s.frames.head.kind, asked) match
          case (_: Kind.Case, Right(Goal.Values(vs))) if vs.forall(m(_).whole) =>
            val f = vs.map(x => Eq(x, literal(x, m(x).n))).reduceRight[Formula](And(_, _))
            judge.prove(f, known_, 2).fold((Right(s), v): Next)(ended(s, _, v))
          case _ => settledCase(s, known_, v)
      case ms => (s.frames.head.kind, asked) match
          // examples without end, and what is asked the same in all of them
          case (_: Kind.Case, Right(Goal.Values(vs)))
              if vs.forall(v => ms.map(_(v)).distinct.length == 1 && ms.head(v).whole) =>
            val f = vs.map(x => Eq(x, literal(x, ms.head(x).n))).reduceRight[Formula](And(_, _))
            if examples(Statement.not(f) :: known_.map(_.concl)).nonEmpty then (Right(s), v)
            else judge.prove(f, known_, 2).fold((Right(s), v): Next)(ended(s, _, v))
          case _ => settledCase(s, known_, v)
  /** a case where what is asked is so already, or where nothing better is: done */
  private def settledCase(s: State, known_ : List[Thm], v: Verdict): Next = (s.frames.head.kind, asked) match
    case (_: Kind.Case, Right(Goal.Statement(g, _))) =>
      judge.prove(g, known_, 2).fold((Right(s), v): Next)(ended(s, _, v))
    case _ => noBetter(s, known_, v)
  private def noBetter(s: State, known_ : List[Thm], v: Verdict): Next =
    (s.frames.head.kind, asked, s.best) match
      case (_: Kind.Case, Right(g: Goal.Bound), Some((n, _))) if !unbeaten(s, n) =>
        bound(g, n.toString).toOption.flatMap(judge.prove(_, known_, 2)).fold((Right(s), v): Next)(ended(s, _, v))
      case _ => (Right(s), v)

  /** THE VALUES COUNTED OUT: an integer between known bounds, with a remainder known, is one of a few numbers. They are
   * written down by going through the range, and known because that they are all is proved */
  private def counted(s: State): Option[Thm] =
    val known_ = known(s)
    val facts = known_.flatMap(t => Statement.parts(t.concl))
    val look = Examples(st.variables, integers, st.definitions)
    st.variables.iterator.filter(integers).flatMap { x =>
      def of(m: Statement.Mod) = m.of.free == Set(x) && facts.exists {
        case Eq(a, b) => Set(a, b).contains(m.rest) && (a.free ++ b.free).size == 1
        case _ => false
      }
      val los = facts.collect { case Le(Term.I(n), `x`) => n; case Lt(Term.I(n), `x`) => n + 1 }
      val his = facts.collect { case Le(`x`, Term.I(n)) => n; case Lt(`x`, Term.I(n)) => n - 1 }
      if los.isEmpty || his.isEmpty || his.min - los.max > 20_000 ||
        !st.definitions.exists { case m: Statement.Mod => of(m); case _ => false }
      then None
      else
        val ns = (los.max to his.min).iterator.filter { n =>
          val m = look.remainders(Map(x -> Rat(n)))
          facts.forall(look.truth(_, m) != Some(false))
        }.take(9).toList
        val fs = ns.map(n => Eq(x, literal(x, n)): Formula)
        if ns.isEmpty || ns.length > 8 || known_.exists(t => Statement.options(t.concl).forall(fs.contains)) then None
        else judge.prove(fs.reduceRight(Or(_, _)), known_, 2)
    }.nextOption()
  private def literal(x: V, n: BigInt): Term = if x.sort == Sort.Int then Term.I(n) else Term.D(BigDecimal(n))
  private def contradicted(s: State, no: Thm, v: Verdict): Next =
    s.frames.head.kind match
      case Kind.Root =>
        (Left(Outcome.Impossible(rests(no), no)), Verdict.Proved("the conditions contradict each other"))
      case _ => ended(s, no, v)
  private def closed(s: State): Either[Outcome, State] = after(s, Verdict.Opened(""))._1

  private def enter(s: State, k: Kind.Case): State =
    val f = Statement.options(k.all.concl)(k.ends.length)
    s.copy(
      frames = Frame(s"case ${show(f)}", List(Fact(s"s${s.count}", judge.assume(f))), k) :: s.frames,
      count = s.count + 1
    )

  /** the innermost branch came to `end` (a contradiction, or a conclusion): what it leaves to the one round it */
  private def ended(s: State, end: Thm, v: Verdict): Next =
    val frame = s.frames.head
    val outer = s.copy(frames = s.frames.tail)
    val said = if end.concl == False then s"${frame.about}: a contradiction" else s"${frame.about}: ${show(end.concl)}"
    def told(o: String) = Verdict.Proved(List(
      v match { case Verdict.Proved(w) => w; case _ => "" },
      said,
      o
    ).filter(_.nonEmpty).mkString("; "))
    // where that leaves the proposer: a branch closed is easily taken for all of them
    def out(o: String) = told(s.frames(1).kind match
      case Kind.Root => s"$o; no branch is open now: if this is all that is asked, answer"
      case _ => s"$o; you are still inside \"${s.frames(1).about}\"")
    frame.kind match
      case Kind.Root => sys.error("the root does not end")
      case Kind.Supposed(f) =>
        val t = judge.discharge(f, end)
        after(outer.learn(t), out(s"so ${show(t.concl)}"))
      case k: Kind.Case =>
        val ends = k.ends :+ end
        val options = Statement.options(k.all.concl)
        if ends.length < options.length then
          after(enter(outer, k.copy(ends = ends)), told(s"next, case ${show(options(ends.length))}"))
        else
          val survivors = ends.indices.filter(ends(_).concl != False)
          val merged = judge.merge(k.all, ends)
          val all =
            if survivors.length == 1 then List(judge.onlyLeft(k.all, ends, survivors.head), merged) else List(merged)
          if merged.concl == False then after(outer.learn(merged), told("no case is left"))
          else
            after(
              all.distinctBy(_.concl).foldLeft(outer)(_.learn(_)),
              out(s"so ${all.map(t => show(t.concl)).distinct.mkString(", ")}")
            )

  private def answer(s: State, text: String): Next =
    val givens = conditions.map(_._2)
    def bad(why: String): Next = (Right(s), Verdict.Unfit(why))
    def solved(t: Thm, es: List[Map[V, Rat]], of: List[Formula]): Next =
      shown = of
      (Left(Outcome.Solved(show(t.concl), es.map(show), rests(t), t)), Verdict.Proved(show(t.concl)))
    asked match
      case Left(why) => bad(why)
      case Right(Goal.Statement(g, open)) => judge.prove(g, known(s)) match
          case Some(t) => (Left(Outcome.Yes(t)), Verdict.Proved(show(g)))
          case None => examples(Statement.not(g) :: givens ++ definitions).headOption match
              case Some(e) if open =>
                shown = List(Statement.not(g))
                (Left(Outcome.No(show(e))), Verdict.NotSo(show(e)))
              case Some(e) => bad(s"what is to be proved is false: ${show(e)} fits every condition and breaks it")
              case None =>
                (Right(s), Verdict.Open("it does not follow yet from what is known: claim more on the way to it"))
      case Right(Goal.Values(vs)) => st.read(text).map(computed) match
          case Left(why) => bad(why)
          case Right(f) =>
            val options = Statement.options(f)
            if !options.forall(gives(vs, _)) then
              bad(
                s"an answer gives a number for each of ${vs.map(_.name).mkString(", ")} " +
                  s"(several answers: joined by 'or')"
              )
            else
              proved(s, f) { t =>
                val es = options.map(o => o -> examples(o :: givens ++ definitions).headOption)
                val real = if integers.isEmpty && es.exists(_._2.isEmpty) then reals(options) else None
                def impossible(o: Formula) =
                  judge.prove(False, judge.assume(o) :: (givens ++ definitions).map(judge.assume)).isDefined
                if real.nonEmpty then
                  roots = true
                  shown = options
                  (Left(Outcome.Solved(show(f), real.get, rests(t), t)), Verdict.Proved(show(f)))
                else es.collect { case (o, None) => o } match
                  case out if out.nonEmpty && out.forall(impossible) => bad(
                      "nothing else is possible, but these are not possible either: " +
                        s"${out.map(show).mkString("; ")}. Leave them out and answer the rest"
                    )
                  case o :: _ => (
                      Right(s),
                      Verdict.Open(
                        s"nothing else is possible, but no example with ${show(o)} was found " +
                          "that satisfies every condition: say every unknown's value there (claim them), " +
                            "or show that case impossible"
                      )
                    )
                  case Nil => solved(t, es.flatMap(_._2), options)
              }
      case Right(g: Goal.Bound) => bound(g, text) match
          case Left(why) => bad(why)
          case Right(f) => proved(s, f) { t =>
              val reached = f match { case Le(a, b) => Eq(a, b); case g => g }
              reaching(reached :: givens ++ definitions) match
                case Some(m) => solved(t, List(m), List(reached))
                case None =>
                  (Right(s), Verdict.Open("the bound is proved, but no example reaches it: is there a better one?"))
            }

  /** the values worked out: `x = 3*(5 + 1)` is `x = 18` */
  private def computed(f: Formula): Formula = f match
    case Or(a, b) => Or(computed(a), computed(b))
    case And(a, b) => And(computed(a), computed(b))
    case Eq(a, b) =>
      def value(v: Term, t: Term) = v match
        case x: V if t.free.isEmpty =>
          Examples(st.variables, integers).value(t, Map.empty).flatMap(n => st.read(s"${x.name} = $n").toOption)
        case _ => None
      value(a, b).orElse(value(b, a)).getOrElse(f)
    case _ => f

  /** each option shown possible by real numbers no fraction is: a solution of the conditions, which is one of the
   * options (that is proved) and cannot be another */
  private def reals(options: List[Formula]): Option[List[String]] =
    val found = Real(st.variables).solutions(conditions.map(_._2) ++ definitions)
    val whose = found.flatMap(m =>
      options.filter(Real.truth(_, m) != Some(false)) match
        case List(o) => Some(o -> m)
        case _ => None)
    Option.when(options.forall(o => whose.exists(_._1 == o)))(options.map { o =>
      val m = whose.find(_._1 == o).get._2
      val said = Statement.parts(o).collect { case Eq(v: V, _) => v }
      (Statement.parts(o).map(show) ++ st.variables.filterNot(said.contains).map(v => s"${v.name} ≈ ${m(v).about}"))
        .mkString(", ")
    })

  /** the end was shown possible by such numbers */
  private var roots = false

  /** the bound an answer states, however its number is written: "14", "x + y = 14" */
  private def bound(g: Goal.Bound, text: String): Either[String, Formula] =
    raw"-?\d+(?:\.\d+)?(?:\s*/\s*\d+)?\s*$$".r.findFirstIn(text.trim).toRight("the answer is a number").flatMap(n =>
      st.read(s"(${show(Eq(g.e, g.e)).split(" = ").head}) ${if g.most then "<=" else ">="} $n")
    )

object Steps:
  val Again: Verdict =
    Verdict.Unfit("this very step was refused already and nothing new is known: take another way")

  /** the task made ready, or why it cannot be read */
  def of(task: Task, judge: Judge = Judge()): Either[String, Steps] =
    val sort = if task.unknowns.forall(_.integer) then Sort.Int else Sort.Dec
    val st = Statement(task.unknowns.map(_.name), sort)
    val read = task.givens.map(g => st.read(g.says).map(g.quote -> _))
    read.collectFirst { case Left(why) => why }.orElse(task.ask match
      case Ask.Find(ns) => ns.find(n => !st.names.contains(n)).map(n => s"'$n' is asked and is not one of the unknowns")
      case Ask.Prove(s) => st.read(s).left.toOption
      case Ask.Decide(s) => st.read(s).left.toOption
      case Ask.Max(s) => st.readTerm(s).left.toOption
      case Ask.Min(s) => st.readTerm(s).left.toOption) match
      case Some(why) => Left(why)
      case None => Right(Steps(task, st, read.collect { case Right(x) => x }, judge))

  private enum Goal:
    case Values(vs: List[V])
    case Statement(f: Formula, open: Boolean)
    case Bound(e: Term, most: Boolean)

  private final case class Fact(id: String, thm: Thm)
  private enum Kind:
    case Root
    case Supposed(f: Formula)

    /** the cases, all of them proved to cover everything; the ends of those gone through */
    case Case(all: Thm, ends: List[Thm])
  private final case class Frame(about: String, facts: List[Fact], kind: Kind)
  private final case class State(
      frames: List[Frame],
      turns: List[Turn],
      count: Int,
      best: Option[(Rat, String)] = None
  ):
    def learnOutside(t: Thm): State =
      val root = frames.last
      copy(frames = frames.init :+ root.copy(facts = Fact(s"s$count", t) :: root.facts), count = count + 1)
    def learn(t: Thm): State =
      if frames.exists(_.facts.exists(_.thm.concl == t.concl)) then this
      else
        copy(
          frames = frames.head.copy(facts = Fact(s"s$count", t) :: frames.head.facts) :: frames.tail,
          count = count + 1
        )
