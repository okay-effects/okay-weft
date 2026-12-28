package weft.abilities

import okay.effects.json.Json
import weft.graph.loop.{LoopDoor, Solve, Ty}
import weft.organs.door.{Domain, Door, Models}

import java.nio.file.{Files, Path}
import java.time.LocalDate

/** THE LOOP AS AN ABILITY: a task told in words alone, its meaning WRITTEN as typed data and validated against the
 * words, then solved exactly (specs/loop.md). `run`: the loop on a text, waited for to its end */
final class Prose(run: String => Json) extends Ability:
  def name = "tasks"
  def about =
    "a task in words with an exact answer: a number, a count, a value from a table, a program's output, a puzzle"
  def takes(task: Task) = task.facts.isEmpty
  def solve(task: Task) =
    val r = run(task.text)
    def words(j: Json) = j match { case Json.Str(s) => s; case other => other.render }
    r.field("answer") match
      // worked out and checked by models alone: a wrong one misled the model that read it (33.44 for 29.65), marked
      // "NOT exact" as it was, so it is not told
      case Some(_) if !r.field("by").contains(Json.Str("solver")) =>
        Reply.Cannot("no solver takes this task as it was put")
      case Some(a) =>
        // `h1`: the loop's own name of a hypothesis, nothing to a reader
        val because = r.field("because").map(_.list.toVector.map(words)).getOrElse(Vector.empty)
        // the engine is exact, the model of the words was only checked for what can be checked: a memory written as a
        // cache was once "exact" and wrong. So how the task was understood is shown, and the answer is exact for that
        Reply.Answered(r.field("model").fold("")(Abilities.shown(_, task.text)), because.filterNot(_.matches("h\\d+")), words(a),
          Sure.Read)
      case None => r.field("exit").orElse(r.field("state")).fold("no answer")(words) match
        // solved, and more than one answer fits: that IS the answer. Told as a finding, or left to a program, the model
        // still named one of them
        case why if why.endsWith(Solve.undecided) => Reply.Answered(r.field("model").fold("")(Abilities.shown(_, task.text)),
          Vector("solved exactly: there is no single answer"), why, Sure.Read)
        case why => Reply.Cannot(why)

/** A DOMAIN OF ORGANS AS AN ABILITY: facts as data, the meaning CHOSEN among the domain's relations, the answer
 * datalog's */
final class Relations(door: Door, domain: Domain, unconfirmed: String => Boolean) extends Ability:
  def name = domain.name
  def about = s"${domain.about}: ${domain.words.mkString(", ")}"
  def takes(task: Task) =
    task.facts.nonEmpty && task.facts.forall(f => domain.base.exists((p, _) => f.headOption.contains(p)))
  def solve(task: Task) =
    val (said, bad) = door.call("organ_ask", Json.obj("organ" -> Json.Str(name), "question" -> Json.Str(task.text),
      "facts" -> Json.Arr(task.facts.map(f => Json.Arr(f.map(Json.Str(_)))))))
    if bad then Reply.Cannot(said)
    else
      val j = Json.fromText(said)
      def list(key: String) = j.field(key).map(_.list.toVector.map(_.string)).getOrElse(Vector.empty)
      j("state").string match
        case "answered" =>
          val understood = j("understood").string
          val sure =
            if domain.words.exists(w => understood.startsWith(s"the $w of ") && unconfirmed(w)) then Sure.Provisional
            else if j.field("calibrated").contains(Json.Bool(true)) then Sure.Checked
            else Sure.Read
          val answer = list("answer")
          Reply.Answered(understood, Vector.empty,
            if answer.isEmpty then "nobody and nothing" else answer.mkString(", "), sure)
        case "unsure" => Reply.Unsure(list("candidates"))
        case _ => Reply.Cannot(s"no relation of `$name` is what was asked (it knows ${domain.words.mkString(", ")}). " +
          "`teach` adds one from examples")

/** what computes something a message asks for, and whether that is all it asks (`whole`) */
final case class Need(by: Calculator, whole: Boolean)

/** one computation of a message's plan: who was given what, and what came of it; what its value is, in words */
private final case class Step(by: Calculator, task: String, reply: Reply, name: String):
  def value: Option[String] = Abilities.value(reply)

/** what the abilities made of a message before the model answers it */
enum Seen:
  case Nothing
  /** the whole answer */
  case Answer(text: String)
  /** what was computed, or why it could not be: the model goes on from it */
  case Findings(text: String)
  /** all that was asked, computed by a program written for it: the model has only to say it */
  case Computed(text: String)

/**
 * ALL A LOCAL MODEL CAN DO EXACTLY, AS ONE THING (specs/abilities.md): `solve` for a task, `teach` for what is
 * missing. Which ability a task is for follows from its data; the model is asked only for what `Models` has —
 * to weigh options, which any model can — and to write rules, where examples are the judge.
 *
 * `loop`: a task and the classes it may be of, solved. `reply`: what the model writes when only a text of a type can be
 * written — one option of a few, a list of parts. `note`: which calculator was chosen and why a solver refused, for a log;
 * never the message. `used`: each use as it is counted (§4.2). `today`: the date a message counts from when
 * it says none. `proved`: the solver of tasks of conditions, with the model it reads with; none: that calculator is not offered.
 */
final class Abilities(root: Path, models: Models, loop: (String, List[String]) => Json, reply: Abilities.Typed,
    note: String => Unit = _ => (), used: Use => Unit = _ => (),
    today: () => LocalDate = () => weft.graph.Now.local.toLocalDate, proved: Option[Proved] = None):
  import Json.{Arr, Obj, Str}

  private val door = Door(root, models, plain = true)
  val taught = Taught(root)
  import taught.{catalogue, unconfirmed}

  def all: Vector[Ability] =
    val open = unconfirmed.toSet
    val off = taught.off
    Prose(loop(_, weft.graph.loop.Problem.classes)) +:
      domains.filterNot(d => off(d.name)).map(d => Relations(door, d, w => open(s"${d.name}/$w")))

  /** for a task in words alone the model chooses its calculator and, for a domain, writes the facts down. A fact is kept only if its names are in the words; the facts are said back,
   * because one the model missed cannot be found by checking */
  def solve(task: Task): Reply =
    if task.facts.nonEmpty then exact(task)
    else Programs.inside(task.text).fold(
      worded(task, chosen(task.text).getOrElse(Calculator.arithmetic), Use.How.Asked))(
      t => { printed(Use.How.Asked); ran(task.text, t) })

  /** a message with its program in it: run at once, whatever calculator was chosen */
  private def printed(how: Use.How): Unit = used(Use(Calculator.solvers.head.name, how, Use.End.Answered, 0))

  /** the program in a text run: the value the text asks for is chosen among all the run shows; when it is none of them,
   * they are all told */
  private def ran(text: String, t: weft.graph.Prog.Trace): Reply =
    val values = Programs.values(t)
    val options = values.map(_._1) :+ "none"
    val scores = models.score(Vector(message("system", "A program in a message was run. You say which of the values " +
      "it gave is the whole answer to the message. Answer `none` when the answer is not one of them: it must be " +
      "worked out from them, it is about a changed program, or a reason is asked for."),
      message("user", s"The message:\n\n$text\n\nThe values:\n" + values.map((n, v) => s"- $n: ${v.take(200)}")
        .mkString("\n") + "\n- none\n\nAnswer with one name and nothing else.")), options)
    values.lift(scores.indexOf(scores.max)) match
      case Some((name, value)) =>
        Reply.Answered(s"$name, the program given run exactly", Vector.empty, value, Sure.Checked)
      case None => partly(t)

  private def partly(t: weft.graph.Prog.Trace) =
    Reply.Partly("the program given was run exactly as it is", Programs.told(t), Sure.Checked)

  /** a task told in words alone, by the calculator chosen for it. One of dates that counts from today is told what
   * day it is: a model asked "3 weeks from today" took a June of its training for it */
  private def worded(task: Task, by: Calculator, how: Use.How): Reply =
    val now = today()
    val dated = if by.name == "dates" then Abilities.dated(task.text, now) else task.text
    if dated == task.text then counted(task, by, how)
    else
      val because = s"${Abilities.day(now)}, by this machine's clock"
      counted(task.copy(text = dated), by, how) match
        case a: Reply.Answered => a.copy(because = because +: a.because)
        case p: Reply.Partly => p.copy(found = because +: p.found)
        case _ => Reply.Partly("the day a message counts from", Vector(because), Sure.Checked)

  /** a program is what `arithmetic` is; for another calculator it is what was done instead */
  private def counted(task: Task, by: Calculator, how: Use.How): Reply =
    val started = System.nanoTime()
    val said = computed(task, by)
    used(Use(by.name, how, said match
      case _: Reply.Answered => Use.End.Answered
      case _: Reply.Partly => if by.name == Calculator.arithmetic.name then Use.End.Answered else Use.End.Program
      case _ => Use.End.Refused, (System.nanoTime() - started) / 1_000_000))
    said

  private def computed(task: Task, by: Calculator): Reply =
    val facts = domains.find(_.name == by.name).fold(Vector.empty)(told(_, task.text))
    val made = catalogue.usable.find(_.name == by.name)
    val byProof = by.name == Calculator.conditions.name && proved.nonEmpty
    // `arithmetic` has no solver: a program is what it is
    val program = by.classes.isEmpty && made.isEmpty && !byProof
    val solved =
      if facts.nonEmpty then exact(task.copy(facts = facts)) match
        case a: Reply.Answered =>
          val from = facts.map(f => s"${f.head}(${f.tail.mkString(", ")})").mkString("FROM: ", ", ", "")
          a.copy(because = from +: a.because, sure = if a.sure == Sure.Checked then Sure.Read else a.sure)
        case other => other
      else if made.nonEmpty then making.solve(made.get, task.text)
      else if by.classes.nonEmpty then Prose(loop(_, by.classes)).solve(task)
      else if byProof then proved.get.solve(task)
      else Reply.Cannot("no program could be written that computes it")
    solved match
      // no solver takes it: what a program computes of it. Why the solver did not is told too
      case no: Reply.Cannot if facts.isEmpty =>
        note(if program then s"${by.name}: a program"
          else s"${by.name} refused: ${no.why.linesIterator.nextOption().getOrElse("").take(160)}")
        Programs.written(task.text, models.write)
          .map(p => if program then p else p.copy(found = p.found :+ s"THE SOLVER SAID: ${no.why}"))
          .getOrElse(no)
      case other => other

  /** the part a model has in the calculators it makes */
  private val making = Making(catalogue, reply, (Calculator.solvers.map(_.name) ++
    Vector(Calculator.conditions.name, Calculator.arithmetic.name, Calculator.none)).toSet)

  private def domains: Vector[Domain] = door.domains.flatMap(door.domain(_).toOption).filter(_.relations.nonEmpty)

  private def related: Vector[Calculator] =
    domains.map(d => Calculator(d.name, s"who is related to whom in ${d.about}, from given facts"))

  private def solvers: Vector[Calculator] = Calculator.solvers ++ proved.map(_ => Calculator.conditions)

  /** all that is offered for a message told in words: what a person switched off is not */
  def calculators: Vector[Calculator] =
    val off = taught.off
    (solvers ++ related).filterNot(c => off(c.name)) ++
      catalogue.usable.map(m => Calculator(m.name, m.about)) :+ Calculator.arithmetic

  /** EVERY CALCULATOR FOR A PERSON (§4.2): what it is, whether it is used, how often it was. What is made is told as
   * its file has it, with its state */
  def overview(uses: Vector[Use]): Json =
    val off = taught.off
    val by = uses.filter(_.how != Use.How.Message).groupBy(_.calculator)
    def entry(name: String, kind: String, about: String, state: String, more: (String, Json)*) =
      Obj(Vector("name" -> Str(name), "kind" -> Str(kind), "about" -> Str(about), "state" -> Str(state),
        "usage" -> Usage.of(by.getOrElse(name, Vector.empty))) ++ more)
    def switched(c: Calculator, kind: String) = entry(c.name, kind, c.about, if off(c.name) then "off" else "on")
    val made = catalogue.all.map(m => entry(m.name, "made", m.about, m.state match
      case Made.State.Provisional => "waiting"
      case other => other.toString.toLowerCase,
      "definition" -> Str(m.definition), "made" -> Made.json(m)))
    Json.obj("days" -> Json.num(Usage.days.toLong), "messages" -> Usage.messages(uses), "calculators" -> Arr(made ++
      unconfirmed.map(r => entry(r, "relation", "a relation taught from examples", "waiting")) ++
      related.map(switched(_, "domain")) ++ solvers.map(switched(_, "solver")) ++ Vector(
        entry(Calculator.arithmetic.name, "program", Calculator.arithmetic.about, "on"),
        entry(Abilities.compute, "program", "a program the model wrote itself in the middle of its answer", "on"))))

  private def option(system: String, user: String, options: Vector[String]): String =
    reply(Vector(message("system", system), message("user", user)), Ty.Enum(options.toList))

  /** which calculator a message is for */
  private def chosen(text: String): Option[Calculator] =
    val all = calculators
    val name = option(Calculator.offered(all), s"The message:\n\n$text\n\n${Calculator.which}",
      all.map(_.name) :+ Calculator.none)
    all.find(_.name == name)

  /** what a message needs, asked before the model answers it: which calculator, whether its result is wanted, whether
   * that is all. Each is a choice among a few options, so any model can make it — one that calls no tools too, and out
   * of an agent's long prompt. A long message is judged by its two ends (`Abilities.ends`) */
  def need(text: String): Option[Need] =
    val all = calculators
    val said = Json.fromText(reply(Vector(message("system", Calculator.needs(all)),
      message("user", s"The message:\n\n${Abilities.ends(text)}\n\n${Calculator.need}")),
      Calculator.needed(all.map(_.name).toList :+ Calculator.none)))
    def is(field: String, value: String) = said.field(field).contains(Str(value))
    all.find(c => is("calculator", c.name)).filter(_ => is("wants", "result")).map { c =>
      val n = Need(c, is("alone", "yes"))
      note(s"${c.name}, ${if n.whole then "the whole answer" else "a part"}")
      n
    }

  private def told(d: Domain, text: String): Vector[Vector[String]] =
    val said = models.write(Vector(
      message("system", "You copy facts out of a text, one a line, and nothing else."),
      message("user", s"Forms:\n${d.base.map(_._2).mkString("\n")}\n\nGo through the text statement by statement. For " +
        "each statement that says one of these forms directly, write the fact; a statement may say it in other words " +
        "(\"X's child is Y\", \"Y was born to X\"): put the names in the order of the form. Never write what only " +
        "follows from several statements, and nothing from the question. Names as the text writes them, in their " +
        "basic form (the nominative).\n\nText:\n" +
        text)), 1)
    "([A-Za-z_][A-Za-z0-9_-]*)\\(([^()]*)\\)".r.findAllMatchIn(said).toVector
      .map(m => m.group(1) +: m.group(2).split(',').toVector.map(_.trim.stripPrefix("\"").stripSuffix("\"")))
      .filter(f => d.base.exists(_._1 == f.head) && f.size == 3 && f.tail.forall(Abilities.says(text, _))).distinct

  private def message(role: String, content: String) = Json.obj("role" -> Str(role), "content" -> Str(content))

  private def exact(task: Task): Reply =
    val fit = all.filter(_.takes(task))
    // several domains told in the same predicates: each is asked, the first that understands answers
    fit.iterator.map(_.solve(task)).foldLeft(Option.empty[Reply]) {
      case (Some(a: Reply.Answered), _) => Some(a)
      case (Some(u: Reply.Unsure), _: Reply.Cannot) => Some(u)
      case (_, r) => Some(r)
    }.getOrElse(Reply.Cannot("no ability takes facts told as " +
      s"${task.facts.flatMap(_.headOption).distinct.mkString(", ")}. `teach` makes one from examples"))

  /** A MESSAGE BEFORE THE MODEL ANSWERS IT: answered whole when the engines can; else what they could compute is told
   * to the model, which answers the rest and may ask `solve` again */
  def look(text: String): Seen =
    val started = System.nanoTime()
    turn = true
    val seen = looked(text, started)
    used(Use("", Use.How.Message, seen match
      case Seen.Nothing => Use.End.Nothing
      case _: Seen.Answer => Use.End.Answer
      case _: Seen.Findings | _: Seen.Computed => Use.End.Findings, (System.nanoTime() - started) / 1_000_000))
    seen

  private def looked(text: String, started: Long): Seen =
    Option(text).filterNot(_.isBlank).flatMap(need).fold(Seen.Nothing) { n =>
      val program = Programs.inside(text)
      // formulas alone are one program: listing their parts took as long as writing it
      val formulas = n.by.name == Calculator.arithmetic.name && Abilities.ends(text) == text
      val plan = if n.whole || program.nonEmpty then Vector.empty
        else if formulas then Vector(step(n.by, text, "")) else several(text)
      if plan.nonEmpty then planned(text, plan, started) else once(text, n, program)
    }

  /** a message of one thing to compute, or with a program in it to run */
  private def once(text: String, n: Need, program: Option[weft.graph.Prog.Trace]): Seen =
    val Need(by, whole) = n
    val how = if whole then Use.How.Whole else Use.How.Part
    val said = program match
      case Some(t) =>
        printed(how)
        if whole then ran(text, t) else partly(t)
      case None => worded(Task(text), by, how)
    said match
      case a: Reply.Answered if whole => answered(text, a)
      case Reply.Answered(understood, because, answer, sure) =>
        val found = Option.when(understood.nonEmpty)(s"UNDERSTOOD: $understood") ++: because :+ s"RESULT: $answer"
        rest(Reply.Partly(s"a part of the message, by `${by.name}`", found, sure))
      case p: Reply.Partly if !whole => rest(p)
      case _: Reply.Cannot if !whole => Seen.Nothing
      // computed by a program written for the message: nothing for `teach` to add in this turn. With the height on the
      // Moon printed, the model computed it once more, had a calculator tried, and worked it out by hand: 25 s
      case p: Reply.Partly if p.sure == Sure.Read && p.found.exists(_.startsWith("PRINTED: ")) =>
        complete(p, Abilities.done)
      case other => Seen.Findings(other.text)

  private def answered(text: String, a: Reply.Answered): Seen = Seen.Answer(Told.in(text).text(a, text))

  /** A PLAN MADE STEP BY STEP: when the parts listed first are computed, the model names what is still missing, seeing
   * the values, and that is computed, until nothing is. Nothing counts the steps but a limit far off (`most`): they
   * end when a task comes again, when two in turn give no new value, or when the time is over. What is then missing is
   * left to the model, with all that was found */
  private def planned(text: String, first: Vector[Step], started: Long): Seen =
    def values(steps: Vector[Step]) = steps.flatMap(_.value)
    def told(steps: Vector[Step]): Option[Reply.Partly] =
      val found = steps.map(s => s.reply -> s.task).collect {
        case (Reply.Answered(_, because, answer, _), task) => s"PART: $task" +: because :+ s"RESULT: $answer"
        case (Reply.Partly(how, found, _), task) => s"PART: $task" +: how +: found
      }
      Option.when[Reply.Partly](found.nonEmpty)(
        new Reply.Partly(s"${found.size} of the message's parts, each by a calculator", found.flatten, Sure.Read))
    def left(steps: Vector[Step], why: String) =
      note(s"the plan ends: $why")
      told(steps).fold[Seen](Seen.Nothing)(rest)
    @scala.annotation.tailrec def go(steps: Vector[Step], idle: Int): Seen =
      val known = values(steps)
      if steps.size >= Calculator.most then left(steps, s"${steps.size} steps")
      else if idle >= 2 then left(steps, "two steps gave nothing new")
      else if (System.nanoTime() - started) / 1_000_000_000 >= Calculator.seconds then left(steps, "the time is over")
      else missing(text, steps) match
        case Left(true) if known.nonEmpty =>
          note(s"every value it asks for is computed, ${steps.size} steps")
          told(steps).fold[Seen](Seen.Nothing)(complete(_, Abilities.all))
        case Left(_) => left(steps, "what is missing no calculator gives")
        case Right((by, task, _)) if steps.exists(s => s.by.name == by.name && s.task == task) =>
          left(steps, s"${by.name} was given this task already")
        case Right((by, task, name)) =>
          val next = step(by, task, name)
          val fresh = next.value.exists(!known.contains(_))
          go(steps :+ next, if fresh then 0 else idle + 1)
    first match
      case Vector(Step(_, `text`, a: Reply.Answered, _)) if nothingMore(text, a.answer) => answered(text, a)
      case Vector(s) if s.value.isEmpty && s.by.name == Calculator.arithmetic.name =>
        left(first, "there is nothing to compute from")
      case _ => go(first, if values(first).isEmpty then 1 else 0)

  private def step(by: Calculator, task: String, name: String) =
    Step(by, task, worded(Task(task), by, Use.How.Part), name)

  /** what is still to be computed of a message: a calculator, its task and what it finds; or `Left`: whether that is
   * because nothing is missing. Each value is told with what it is: of 1000, 1260 and 210 alone, a profit was taken
   * from the first two, 26 % for 47. A task with a number that neither the message nor a value has was worked out by
   * the model in its head (70 mugs left of 250 and 180): the message itself is given then, with the values and the
   * name of what is missing */
  private def missing(text: String, steps: Vector[Step]): Either[Boolean, (Calculator, String, String)] =
    val known = steps.flatMap(s => s.value.map(v => if s.name.isEmpty then v else s"${s.name} = $v"))
    val all = calculators
    val refused = steps.filter(_.value.isEmpty).map(s => s"${s.by.name}: ${s.task}")
    val said = Json.fromText(reply(Vector(message("system", Calculator.needs(all)),
      message("user", s"The message:\n\n$text\n\n${Calculator.next(known, refused)}")),
      Calculator.lacks(all.map(_.name).toList :+ Calculator.none)))
    def field(name: String) = said.field(name).collect { case Str(s) => s.trim }.getOrElse("")
    val name = field("missing").dropWhile(!_.isLetterOrDigit)
    val by = all.find(_.name == field("calculator"))
    note(s"missing: ${name.take(80)}, ${field("calculator")}")
    if name.toLowerCase.startsWith(Calculator.nothing) || name.isEmpty && by.isEmpty then Left(true)
    else
      val stated = Programs.stated((text +: known).mkString("\n"))
      by.map { c =>
        // one program computes all that is left, each value from the one before: a program a value took 8 steps for 5
        val rest = c.name == Calculator.arithmetic.name && Abilities.ends(text) == text
        val task = Some(field("task")).filter(t => !rest && t.nonEmpty && Programs.numbers(t).subsetOf(stated))
        (c, task.getOrElse(Calculator.only(text, known, if rest then Calculator.left else name)),
          if rest then "" else name)
      }.toRight(false)

  /** whether what was computed is ALL a message asks for, so that it is the answer and no model goes on from it. A
   * model given exact values computed them once more whatever it was told of them: 52 s of a turn of 103. The
   * values are not in question here: how a message was understood is told with them, as with a whole answer */
  private def nothingMore(text: String, value: String): Boolean =
    option(Calculator.enough, s"The message:\n\n$text\n\nThe values given:\n$value\n\n" +
      "Answer `all` or `more` and nothing else.", Vector("all", "more")) == "all"

  /** all that is asked, in values the model is left to say */
  private def complete(p: Reply.Partly, how: String): Seen =
    settled = true
    Seen.Computed(s"${p.text}\n$how")

  /** THE PARTS OF A MESSAGE that need nothing of each other, each a calculator and a task, computed at once: the first
   * steps of its plan. A task that has a number the message does not is not the message's; each is told as it was put,
   * for that is how the message was understood. An only part is given the message itself: put in the model's words,
   * "Anna, Boris and Clara" were three people. A long one is still put, not given whole. Asked under the words of
   * `need`, so what was just read, the message too, is not read again */
  private def several(text: String): Vector[Step] =
    val all = calculators
    val said = reply(Vector(message("system", Calculator.needs(all)),
      message("user", s"The message:\n\n$text\n\n${Calculator.parts}")), Calculator.listed(all.map(_.name).toList))
    val listed = scala.util.Try(Json.fromText(said)).toOption.toVector.flatMap(j =>
      j.field("first").toVector ++ j.field("others").toVector.flatMap(_.list)).take(Calculator.most)
    val alone = listed.size == 1 && Abilities.ends(text) == text
    val stated = Programs.stated(text)
    val put = for
      p <- listed
      by <- all.find(c => p.field("calculator").contains(Str(c.name)))
      task <- if alone then Some(text)
        else p.field("task").collect { case Str(t) if Programs.numbers(t).subsetOf(stated) => t }
    yield (by, task)
    // what formulas give is one program, however many values it prints
    val (plain, solved) = put.distinct.partition(_._1.name == Calculator.arithmetic.name)
    val program = plain.headOption.map((by, _) => (by, plain.map(_._2).mkString("\n")))
    (solved ++ program).grouped(Calculator.together).toVector.flatMap(
      Abilities.atOnce(_)((by, task) => step(by, task, if alone then "" else task)))

  /** this turn's message was computed from: nothing is missing that `teach` could add */
  @volatile private var settled = false
  /** a message is being answered (`look` saw it): not a person or an MCP client who asks for calculators one by one */
  @volatile private var turn = false
  /** what was refused in this turn already: each making is up to six replies of the model, and asked again in other
   * words it ended the same way ("a throw on the Moon": three makings, 40 s, nothing) */
  @volatile private var refused = false
  private def rest(p: Reply.Partly): Seen =
    settled = true
    Seen.Findings(p.text + "\nThe rest is yours. `solve` and `compute` do more.")

  /** what `solve` lacks: a relation when there are examples of facts, else a calculator for the question */
  def teach(args: Json): String =
    if settled then "NOT NEEDED: what this message asks to be computed was computed already. Answer from it."
    else learn(args)
  private def learn(args: Json): String =
    val question = args.field("question").collect { case Str(s) => s }.getOrElse("")
    if question.nonEmpty && args.field("examples").forall(_.list.isEmpty) then
      if turn && refused then s"NOT LEARNED: one was tried for this message already. ${Abilities.instead}"
      else
        val answer = args.field("answer").collect { case Str(s) if s.nonEmpty => s; case Json.Num(n) => n.toString }
        val said = make(question, answer)
        refused = said.startsWith("NOT LEARNED")
        if turn && refused then s"$said\n${Abilities.instead}" else said
    else relation(question, args)

  /** a calculator for the questions of this one's kind, made by the model and checked by code */
  def make(question: String, answer: Option[String]): String = making.make(question, answer) match
    case Left(why) => s"NOT LEARNED: $why"
    case Right(m) if catalogue.find(m.name).nonEmpty => s"KNOWN ALREADY: ${m.name} - ${m.about}\n${m.definition}"
    case Right(m) =>
      catalogue.put(m); note(s"${m.name}: made")
      s"LEARNED: ${m.name} - ${m.about}\n${m.definition}\nIts units fit and a formula written apart gives the same" +
        s"${if answer.isEmpty then "" else ", and so does the answer given"}. Until a person confirms it, its answers " +
        "say so."

  /** a relation from examples: an author writes the rules, the examples decide (organs.md §15) */
  private def relation(question: String, args: Json): String =
    val given_ = args.field("examples").map(_.list.toVector).getOrElse(Vector.empty)
    val read = given_.map(Domain.example)
    val examples = read.collect { case Right(e) => e }.distinct
    val predicates = examples.flatMap(_.facts).map(_.predicate).distinct
    val wrong = read.collectFirst { case Left(why) => why }
      .orElse(Option.when(question.isEmpty)("`question` is needed"))
      .orElse(Option.when(examples.size < Abilities.enough)(s"${Abilities.enough} different examples are needed, " +
        s"${examples.size} given: fewer let wrong rules through"))
      .orElse(Option.when(!examples.exists(_.expected.nonEmpty))("no example expects anybody"))
      .orElse(Option.when(!examples.exists(_.expected.isEmpty))("one example must expect nobody (\"expected\": [])"))
    wrong.fold {
      val known = door.domains.flatMap(door.domain(_).toOption)
        .find(d => predicates.forall(p => d.base.exists(_._1 == p))).map(d => Right(d.name))
      val meanings = args.field("predicates").collect { case Obj(fs) => fs.toMap }.getOrElse(Map.empty)
      val domain = known.getOrElse {
        val unsaid = predicates.filterNot(meanings.contains)
        if unsaid.nonEmpty then Left(s"say what ${unsaid.mkString(", ")} means in `predicates`: " +
          "{\"reports\": \"reports(A, B): A reports to B\"}")
        else
          val name = predicates.map(_.replaceAll("[^A-Za-z0-9_-]", "-")).sorted.mkString("-")
          val (said, bad) = door.call("organ_define", Json.obj("organ" -> Str(name),
            "about" -> args.field("about").getOrElse(Str(predicates.mkString(", "))),
            "base" -> Obj(predicates.map(p => p -> meanings(p)))))
          if bad then Left(said) else Right(name)
      }
      domain.fold(why => s"NOT LEARNED: $why", name => grow(name, question, given_))
    }(why => s"NOT LEARNED: $why.")

  private def grow(domain: String, question: String, examples: Vector[Json]): String =
    val (said, bad) = door.call("organ_grow",
      Json.obj("organ" -> Str(domain), "question" -> Str(question), "examples" -> Arr(examples)))
    if bad then s"NOT LEARNED: $said"
    else
      val j = Json.fromText(said)
      def of(key: String) = j.field(key).map(_.string).getOrElse("")
      of("state") match
        case "grown" =>
          taught.mark(unconfirmed :+ s"$domain/${of("relation")}")
          s"LEARNED: ${of("relation")} - ${of("meaning")}\n${of("rules").trim}\nIt gives every example. Until a " +
            "person confirms it, its answers say so."
        case "known" => s"KNOWN ALREADY: ${of("relation")} - ${of("meaning")}"
        case _ => s"NOT LEARNED: ${of("why")}"

  // --- as tools

  private def string(about: String) = Json.obj("type" -> Str("string"), "description" -> Str(about))
  private def array(about: String, items: Json) =
    Json.obj("type" -> Str("array"), "description" -> Str(about), "items" -> items)
  private def schema(required: String*)(fields: (String, Json)*) = Json.obj("type" -> Str("object"),
    "properties" -> Json.obj(fields*), "required" -> Arr(required.toVector.map(Str(_))))

  private def facts(j: Json): Vector[Vector[String]] =
    j.field("facts").map(_.list.toVector.map(_.list.toVector.map { case Str(s) => s; case o => o.render }))
      .getOrElse(Vector.empty)

  /** what the model itself is given: these three, however many abilities there are */
  val tools: Vector[Tool] = Vector[Tool](
    Tool("solve", "Get an EXACT answer: a number, a count, a value from a table, a program's output, a puzzle, or " +
      "who is related to whom. Use it instead of calculating or deducing yourself. Give the whole task in its " +
      "own words.",
      schema("task")("task" -> string("the task, with all its data and what it asks"),
        "facts" -> array("only when the task is about relations: each fact as [predicate, a, b], e.g. " +
          "[\"parent\", \"Olga\", \"Anna\"]", array("", Json.obj("type" -> Str("string"))))),
      a => solve(Task(a.field("task").collect { case Str(s) => s }.getOrElse(""), facts(a))).text),
    Tool(Abilities.compute, "Run a short Python program exactly and see what it prints. For any arithmetic, count, " +
      "date or trace: never work out numbers in your head. No files, no network, no imports but math, itertools and " +
      "datetime. Only for a value you need: code you write for the user is not tried out here.",
      schema("program")("program" -> string("the program; print every value you need, with its name")),
      a =>
        val started = System.nanoTime()
        val run = Programs.run(a.field("program").collect { case Str(s) => s }.getOrElse(""))
        used(Use(Abilities.compute, Use.How.Asked, if run.isRight then Use.End.Answered else Use.End.Refused,
          (System.nanoTime() - started) / 1_000_000))
        run.fold(why => s"NOT RUN: $why. ${Abilities.python}",
          t => (Programs.told(t) :+ "SURE: exact for this program").mkString("\n"))),
    Tool("teach", "Add what `solve` lacks. For a value that follows by a formula give the question alone: a " +
      "calculator for all questions of its kind is written and checked for you. For who is related to whom give " +
      s"examples, ${Abilities.enough} or more, one of them expecting nobody.",
      schema("question")("question" -> string("a question that could not be answered, with all its data"),
        "answer" -> string("its right answer, only if it was given to you: never one of your own"),
        "examples" -> array("only for a relation: {facts, of, expected}: over `facts`, who the question's answer is for `of`",
          Json.obj("type" -> Str("object"))),
        "predicates" -> Json.obj("type" -> Str("object"), "description" ->
          Str("for predicates not known yet, what each means: {\"reports\": \"reports(A, B): A reports to B\"}"))),
      teach)).map(t => t.copy(call = args =>
        val said = t.call(args)
        // a call inside a turn is seen by nobody: how it ended is noted, not what it was about
        note(s"the model called ${t.name}: ${said.takeWhile(c => c != ':' && c != '\n').take(20)}")
        said))

  /** what an MCP client has besides: a person's side */
  val managing: Vector[Tool] = Vector(
    Tool("abilities", "What the local models can do exactly, and what was taught and waits for a person's word.",
      schema()(), _ => (calculators.map(c => s"${c.name}: ${c.about}") ++
        taught.waiting.map((n, what) => s"waits for a person (`okay-mlx confirm $n` in a terminal): $n: $what"))
        .mkString("\n")),
    Tool("suspend", "When a result of a calculator that was taught is said to be wrong: it is not used any more.",
      schema("name", "why")("name" -> string("its name in `abilities`"), "why" -> string("what was wrong")),
      a => taught.suspend(a("name").string, a("why").string)))

object Abilities:
  /** as much of a message as says what it asks: whole up to twice `end` characters, else its first and last `end`. A
   * file or a log pasted between them was read for the choice alone: 7842 tokens, 26 s, and nothing to compute */
  private[abilities] def ends(text: String, end: Int = 3000): String =
    if text.length <= 2 * end then text
    else s"${text.take(end)}\n[... ${text.length - 2 * end} characters left out ...]\n${text.takeRight(end)}"

  /** the value of a part alone, as the next part and the question whether it is all asked are told it */
  private[abilities] def value(r: Reply): Option[String] = r match
    case a: Reply.Answered => Some(a.answer)
    case p: Reply.Partly =>
      val printed = "PRINTED: "
      p.found.find(_.startsWith(printed)).map(_.stripPrefix(printed))
    case _ => None

  /** the tool that runs a program of the model's own */
  val compute = "compute"
  /** what is said beside values a program printed for a message that asks one value */
  private val done = "If a printed value is what the message asks, answer with it, and with the formula in a line if " +
    "it helps: do not compute it again, by a tool or by hand. Write in the language of the message."
  /** the same beside the values of a plan that came to its end */
  private val all = "Every value the message asks for is among these RESULTS, exact: use them, do not compute them " +
    "again. Now answer everything the message asks, in its language."
  /** what is left when no calculator could be made for a message */
  private val instead = s"Do not call `teach` for this message again: compute what it needs with `$compute`, or " +
    "say what the message does not state."

  /** the figures of the message the answer was computed without: who reads it can tell that one of them matters */
  private def unused(model: Json): Option[String] =
    model.field("unused").toVector.flatMap(_.list).flatMap(_.field("text")).collect { case Json.Str(t) => t }
      .filter(_.exists(_.isDigit)).reduceOption((a, b) => s"$a, $b")

  /** a model of a task in words a person can check: its class and what it holds, the JSON's marks left out. An address
   * the text does not state is not told: "how many hosts in a /28" was understood as 0.0.0.0/28, and nobody said that */
  private[abilities] def shown(model: Json, text: String): String =
    def invented(v: Json) = v match
      case Json.Str(s) => s.matches("\\d{1,3}(\\.\\d{1,3}){3}") && !text.contains(s)
      case _ => false
    def say(j: Json): String = j match
      case Json.Str(s) => s
      case Json.Arr(xs) if xs.forall { case _: Json.Obj | _: Json.Arr => false; case _ => true } =>
        xs.map(say).mkString(", ")
      case Json.Arr(xs) => xs.map(x => s"(${say(x)})").mkString(" ")
      case Json.Obj(fs) => fs.map((k, v) => s"$k ${v match { case _: Json.Obj => s"(${say(v)})"; case _ => say(v) }}")
        .mkString(", ")
      case other => other.render
    model match
      case Json.Obj(fs) =>
        val held = fs.filterNot((k, v) => Set("class", "ask", "unused")(k) || invented(v)).map((k, v) => s"$k: ${say(v)}")
        s"${model.field("class").fold("")(say)}; ${held.mkString("; ")}; asked: " +
          model.field("ask").flatMap(_.field("what")).fold("")(say) +
          unused(model).fold("")(u => s"; stated, not used: $u")
      case other => say(other)

  private[abilities] val python = "Only Python with math, itertools and datetime runs here"

  /** `f` of each at the same time, the first on this thread; in their order. One that fails fails them all, but only
   * when every one has ended: none is left running behind the caller */
  private[abilities] def atOnce[A, B, C](xs: Vector[(A, B)])(f: (A, B) => C): Vector[C] =
    val done = Array.fill[Option[scala.util.Try[C]]](xs.size)(None)
    // whatever is thrown is kept: a request given up (`CancellationException`) must end the caller too
    def run(i: Int): Unit =
      done(i) = Some(try scala.util.Success(f(xs(i)._1, xs(i)._2)) catch case e: Throwable => scala.util.Failure(e))
    val others = xs.indices.drop(1).map { i =>
      val t = Thread(null, () => run(i), s"part-$i", 16L << 20)
      t.setDaemon(true); t.start(); t }
    if xs.nonEmpty then run(0)
    others.foreach(_.join())
    done.toVector.flatten.map(_.get)

  private def day(d: LocalDate) = s"Today is $d, a ${d.getDayOfWeek.toString.toLowerCase.capitalize}"
  /** days said in a word, by how far they are from today; the longer ones first */
  private val days: Vector[(Int, weft.graph.Around)] = Vector(2 -> "day after tomorrow|послезавтра|післязавтра|pojutrze",
    -2 -> "day before yesterday|позавчера|позавчора|przedwczoraj", 1 -> "tomorrow|завтра|jutro",
    -1 -> "yesterday|вчера|вчора|wczoraj", 0 -> "today|сегодня|сьогодні|dzisiaj|dziś|dzis")
    .map((n, words) => n -> weft.graph.Around(words.r, !_.isLetterOrDigit, !_.isLetterOrDigit))
  private val counting = weft.graph.Around(("now|this (?:week|month|year)|сегодняшн[а-я]*|сейчас|зараз|teraz").r,
    !_.isLetterOrDigit, !_.isLetterOrDigit)

  /** days of the year known by a name, the longer first. Рождество is no such day: 25 December or 7 January */
  private val named: Vector[((Int, Int), weft.graph.Around)] = Vector(
    (12, 31) -> "new year['’]?s eve|sylwest(?:er|ra|rze)", (12, 24) -> "christmas eve|wigili[aięą]",
    (1, 1) -> ("new year(?:['’]?s)?(?: day)?|нов(?:ый|ого|ому|ым) год(?:а|у|ом)?|" +
      "нов(?:ий|ого|ому|им) р(?:ік|оку|оком)|" +
      "now(?:y|ego|ym) rok(?:u|iem)?"), (12, 25) -> "christmas(?: day)?")
    .map((d, words) => d -> weft.graph.Around(words.r, !_.isLetterOrDigit, !_.isLetterOrDigit))
  private val gone = "(?:since|after|from|с|со|после|від|після|od|po)(?: the)?\\s+$".r

  /** "until New Year (2027-01-01)": the next one, or after "since" the last. A task that states a year has its own */
  private def holidays(text: String, today: LocalDate): String =
    val low = text.toLowerCase
    val said = named.foldLeft(Vector.empty[(Int, Int, LocalDate)]) { case (found, ((month, day), words)) =>
      found ++ words.all(low).collect { case (_, from, to) if !found.exists((a, b, _) => from < b && a < to) =>
        val at = LocalDate.of(today.getYear, month, day)
        val past = gone.findFirstIn(low.substring(0, from)).exists(w =>
          from == w.length || !low.charAt(from - w.length - 1).isLetter)
        (from, to, if past then (if at.isAfter(today) then at.minusYears(1) else at)
          else if at.isBefore(today) then at.plusYears(1) else at) } }.sortBy(_._1)
    if said.isEmpty || low.length != text.length || "\\d{4}".r.findFirstIn(text).nonEmpty then text
    else
      val out = StringBuilder()
      val end = said.foldLeft(0) { case (at, (_, to, d)) => out ++= text.substring(at, to) ++= s" ($d)"; to }
      (out ++= text.substring(end)).toString

  /** a question of dates with the days it counts from written as dates: "tomorrow (2026-12-24)", and what day it is when
   * it names none. A date that is stated must be held (`Validate`): told only what day it is, a model held "the day
   * after tomorrow" as no days from today, and the answer was exact and wrong */
  private[abilities] def dated(asked: String, today: LocalDate): String =
    val text = holidays(asked, today)
    val low = text.toLowerCase
    val said = days.foldLeft(Vector.empty[(Int, Int, Int)]) { case (found, (n, words)) =>
      found ++ words.all(low).collect { case (_, from, to) if !found.exists((a, b, _) => from < b && a < to) =>
        (from, to, n) } }.sortBy(_._1)
    val date = "\\d{4}-\\d{1,2}-\\d{1,2}|\\d{1,2}[./]\\d{1,2}[./]\\d{4}".r
    if said.nonEmpty && low.length == text.length then
      val out = StringBuilder()
      val end = said.foldLeft(0) { case (at, (_, to, n)) =>
        out ++= text.substring(at, to) ++= s" (${today.plusDays(n)})"; to }
      (out ++= text.substring(end)).toString
    else if text != asked || counting.in(low) || date.findFirstIn(weft.graph.loop.Plain.dates(text)).isEmpty then
      s"$text\n(${day(today)}.)"
    else text

  /** a name is in the text, as it is or, in a language that inflects names, with another ending (Анны, Анна) */
  private[abilities] def says(text: String, name: String): Boolean =
    Door.says(text, name) || name.length > 2 && name.exists(_ > 0x24f) && {
      val stem = name.init.toLowerCase
      text.toLowerCase.split("[^\\p{L}]+").exists(w => w.startsWith(stem) && w.length <= name.length + 2)
    }

  /** the reply of a model that can only write a text of the type: an option of `Ty.Enum` as it is, else its JSON */
  type Typed = (Vector[Json], Ty) => String

  /** fewer examples let wrong rules through: one family 5 of 28, four none of 23 (organs.md §15) */
  val enough = 4

  /** the loop asked of a model behind an endpoint, for `seconds` at most: a user waits */
  def loop(url: String, model: String, seconds: Int = 120): (String, List[String]) => Json = (text, classes) =>
    val until = System.nanoTime() + seconds * 1_000_000_000L
    LoopDoor.solve(text, seconds * 1000L,
      host = weft.graph.loop.ChatHost(weft.graph.Chat(url, model), until = Some(until)),
      classes = classes, proved = true)
