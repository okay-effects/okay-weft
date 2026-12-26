package weft.steps

import okay.proof.{Formula, Sort}
import okay.proof.Formula.*
import okay.proof.Kernel.Thm
import okay.proof.Term.V

/** A TASK SOLVED STEP BY STEP (specs/steps.md): the proposer moves, the judge decides what became known. Here is the
 * machine alone, state and move in, state and verdict out: the branches, what is known in each, how one ends. The task
 * is `Posed`, what is seen of it `Observed`, an answer is judged by `Answers`, the other readings by `Settled` */
final class Steps private (posed: Posed):
  import Posed.*
  import Steps.*
  import posed.*
  private val observed = Observed(posed)
  private val answers = Answers(posed)
  private val settled = Settled(posed)
  import answers.{gives, valued}
  import observed.{better, found, tried, whole}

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

  /** the best value met is a bound proved for the whole task */
  private def unbeaten(s: State, n: Rat): Boolean = asked match
    case Right(g: Goal.Bound) => bound(g, n.toString).exists(f => s.frames.last.facts.exists(_.thm.concl == f))
    case _ => false

  /** THE FIRST STEP is plain, where the search has found examples: that there are no others, or none better. Made here,
   * judged as any step; a better one shown against it is taken in its place. Not proved, the proposer goes on */
  private def plainly(s: State): Option[(Move, String)] =
    val says = asked match
      case Right(_: Goal.Values) if s.turns.isEmpty && found.nonEmpty => Some(found.map(f => s"($f)").mkString(" or "))
      case Right(g: Goal.Bound) if s.turns.length < 3 && s.turns.forall(_.verdict.isInstanceOf[Verdict.NotSo]) =>
        s.best.flatMap((n, _) => bound(g, n.toString).toOption).map(show)
      case _ => None
    says.map(t => (Move.Claim(t), "the search found no other, or none better"))

  /** `plain`: the first step made without the proposer, where it is plain. `freely`: asked where the conditions
   * contradict each other: an answer found by another route, None if there is none (`Settled`) */
  def solve(next: Proposer, budget: Int = 40, heard: Turn => Unit = _ => (), plain: Boolean = false,
      freely: () => Option[String] = () => None): Run =
    @annotation.tailrec
    def go(s: State, left: Int): Run =
      if left <= 0 then Run(Outcome.Unknown(s.frames.last.facts.reverse.map(f => show(f.thm.concl))), s.turns.reverse)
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
          case Left(end) => Run(settled(end, freely), (turn :: s.turns).reverse)
          case Right(n) =>
            go(n.copy(turns = turn :: s.turns, best = better(s.best, move)), if own.isEmpty then left - 1 else left)
    closed(State(List(Frame("", givenFacts.reverse, Kind.Root)), Nil, 1, observed.best)) match
      case Left(end) => Run(settled(end, freely), Nil)
      case Right(s) => go(s, budget)

  /** the move was made since the last thing learnt, and came to nothing */
  private def refused(s: State, m: Move): Boolean =
    s.turns.takeWhile(_.verdict match
      case Verdict.Proved(_) | Verdict.Opened(_) => false
      case _ => true).exists(_.move == m)

  private type Next = (Either[End, State], Verdict)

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

  /** `f` proved here, or why it is not known */
  private def proved(s: State, f: Formula)(next: Thm => Next): Next =
    def against(e: Map[V, Rat]): Next =
      // several things claimed at once: which of them is wrong
      val parts = Statement.parts(f)
      val wrong = parts.filter(look.truth(_, look.remainders(e)).contains(false))
      val which =
        if parts.length < 2 || wrong.isEmpty then "" else s" [not so there: ${wrong.map(show).mkString("; ")}]"
      (Right(s), Verdict.NotSo(seen(e) + which))
    if whole.exists(_.concl == f) then next(whole.get)
    else
      engines.find(Question.Follows(f, known(s))) match
        case Some(Found.Proved(t)) => next(t)
        case Some(Found.Against(e)) => against(e)
        case None => (Right(s), Verdict.Open("no proof found and no example against it: take a smaller step"))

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
        follows(f, known(root))
      ).flatten
      outside match
        case Some(t) => after(s.learnOutside(t), Verdict.Proved(s"${show(f)} (in every case, not only here)"))
        case None => proved(s, f)(t => after(s.learn(t), Verdict.Proved(show(f))))

  /** the state after a move, its innermost branch closed if it contradicts itself, or if it is a case that leaves one
   * value for everything asked, or nothing better than the best example: such a case is done, and saying so is no step
   * of the task */
  private def after(before: State, verdict: Verdict): Next =
    val next = went(before, verdict)
    next._1.toOption.flatMap(answered).fold(next.copy(_1 = next._1.map(_.looked)))(end =>
      (Left(end), next._2 match
        case Verdict.Proved(w) => Verdict.Proved(s"$w; that is the whole answer")
        case Verdict.Opened(w) => Verdict.Proved(s"$w; the whole answer is known".stripPrefix("; "))
        case v => v))

  /** WHAT IS ASKED IS KNOWN, AND SHOWN POSSIBLE: the task is over, and saying so is no step of it. (Left to the
   * proposer, an answer known before its first step was gone over until the steps ran out) */
  private def answered(s: State): Option[End] =
    val root = s.copy(frames = s.frames.takeRight(1))
    val whole = asked match
      // a statement: each time something new is known of the whole task, whether it follows now
      case Right(Goal.Statement(g, open)) if root.frames.last.facts.length != s.asOf =>
        val against =
          if s.asOf < 0 && open then examples(given_(Statement.not(g))).headOption
          else None
        return against.map(e => End(Outcome.Determined(Answer.No(show(e))), List(Statement.not(g))))
          .orElse(follows(g, known(root)).map(t => End(Outcome.Determined(Answer.Yes(t)))))
      case Right(Goal.Values(vs)) =>
        root.frames.last.facts.take(3).map(_.thm.concl)
          .filter(f => Statement.options(f).forall(o => gives(vs, o) && valued(vs, o))).map(show)
      case Right(_: Goal.Bound) => s.best.map(_._1).filter(unbeaten(s, _)).map(_.toString).toList
      case _ => Nil
    whole.iterator.flatMap(answer(root, _)._1.left.toOption).nextOption()

  private def went(before: State, verdict: Verdict): Next =
    val (s, v) = (before, verdict)
    val known_ = known(s)
    examples(known_.map(_.concl), 2) match
      case Nil => follows(False, known_) match
          case None => (Right(s), v)
          case Some(no) => contradicted(s, no, v)
      case List(m) => (s.frames.head.kind, asked) match
          case (_: Kind.Case, Right(Goal.Values(vs))) if vs.forall(m(_).whole) =>
            val f = vs.map(x => Eq(x, literal(x, m(x).n))).reduceRight[Formula](And(_, _))
            follows(f, known_).fold((Right(s), v): Next)(ended(s, _, v))
          case _ => settledCase(s, known_, v)
      case ms => (s.frames.head.kind, asked) match
          // examples without end, and what is asked the same in all of them
          case (_: Kind.Case, Right(Goal.Values(vs)))
              if vs.forall(v => ms.map(_(v)).distinct.length == 1 && ms.head(v).whole) =>
            val f = vs.map(x => Eq(x, literal(x, ms.head(x).n))).reduceRight[Formula](And(_, _))
            if examples(Statement.not(f) :: known_.map(_.concl)).nonEmpty then (Right(s), v)
            else follows(f, known_).fold((Right(s), v): Next)(ended(s, _, v))
          case _ => settledCase(s, known_, v)
  /** a case where what is asked is so already, or where nothing better is: done */
  private def settledCase(s: State, known_ : List[Thm], v: Verdict): Next = (s.frames.head.kind, asked) match
    case (_: Kind.Case, Right(Goal.Statement(g, _))) =>
      follows(g, known_).fold((Right(s), v): Next)(ended(s, _, v))
    case _ => noBetter(s, known_, v)
  private def noBetter(s: State, known_ : List[Thm], v: Verdict): Next =
    (s.frames.head.kind, asked, s.best) match
      case (_: Kind.Case, Right(g: Goal.Bound), Some((n, _))) if !unbeaten(s, n) =>
        bound(g, n.toString).toOption.flatMap(follows(_, known_)).fold((Right(s), v): Next)(ended(s, _, v))
      case _ => (Right(s), v)

  private def contradicted(s: State, no: Thm, v: Verdict): Next =
    s.frames.head.kind match
      case Kind.Root =>
        (Left(End(Outcome.Contradictory(rests(no), no))), Verdict.Proved("the conditions contradict each other"))
      case _ => ended(s, no, v)
  private def closed(s: State): Either[End, State] = after(s, Verdict.Opened(""))._1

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
    def judged(t: Thm): Next = answers.shown(t) match
      case Left(why) => (Right(s), why)
      case Right(end) => (Left(end), Verdict.Proved(show(t.concl)))
    (asked, answers.read(text)) match
      case (_, Left(why)) => (Right(s), Verdict.Unfit(why))
      case (Right(Goal.Statement(g, open)), _) => follows(g, known(s)).map(judged).getOrElse(
          examples(given_(Statement.not(g))).headOption match
            case Some(e) if open =>
              (Left(End(Outcome.Determined(Answer.No(show(e))), List(Statement.not(g)))), Verdict.NotSo(show(e)))
            case Some(e) => (Right(s),
                Verdict.Unfit(s"what is to be proved is false: ${show(e)} fits every condition and breaks it"))
            case None =>
              (Right(s), Verdict.Open("it does not follow yet from what is known: claim more on the way to it")))
      case (_, Right(f)) => proved(s, f)(judged)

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
      case None => Right(Steps(Posed(task, st, read.collect { case Right(x) => x }, judge)))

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
      best: Option[(Rat, String)] = None,
      /** the facts of the whole task there were when it was last looked whether the statement asked follows */
      asOf: Int = -1
  ):
    def looked: State = copy(asOf = frames.last.facts.length)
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
