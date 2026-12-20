package weft.graph.loop

import weft.graph.Prog as P

/** A TABLE IS ANSWERED BY A QUERY (specs/loop.md §5.2): a table has no solver of its own — what to compute is the
 * question's — so a hypothesis over a table is a PROGRAM in Weft's `Prog` that reads the rows and sets `answer`. Running it
 * is exact: the arithmetic is the machine's, and the reading of the question is code a check can read (s12b groupby-L3:
 * a free answer summed the wrong group and a model check agreed with the sum).
 *
 * The program is given `columns` (the names, in order), `rows` (each row a tuple, one cell per column) and `records`
 * (each row a dict by column name). A cell is its column's value: an integer, an exact fraction (a decimal, a percent),
 * a boolean, else its text. */
object TableQuery:
  def cell(v: Val): P.V = v match
    case Val.VInt(n) => P.I(n)
    case Val.VBool(b) => P.B(b)
    case Val.VText(s) => P.S(s)
    case other => other.number match
      case Some(r) if r.d == 1 => P.I(r.n)
      case Some(r) => P.Q(r.n, r.d)
      case None => P.S(other.show)

  def input(t: Table): Map[String, P.V] =
    val names = t.columns.map(_.name)
    Map(
      "columns" -> P.L(names.map(P.S(_)).toVector),
      "rows" -> P.L(t.rows.map(r => P.L(r.map(cell).toVector, tuple = true)).toVector),
      "records" -> P.L(t.rows.map(r => P.D(names.map(P.S(_): P.V).zip(r.map(cell)).toMap)).toVector))

  /** a program's value as a value of the loop */
  def value(v: P.V): Either[String, Val] = v match
    case P.I(n) => Right(Val.VInt(n))
    case P.Q(n, d) => Right(if d == 1 then Val.VInt(n) else Val.VFrac(okay.calc.Rational(n, d)))
    case P.F(x) => Right(Val.dec(BigDecimal(x)))
    case P.B(b) => Right(Val.VBool(b))
    case P.S(s) => Right(Val.VText(s))
    case P.NoneV => Left("the program's answer is None")
    case other => Right(Val.VText(other.toString))

  /** run a query over the table: its answer, in the type the question asks where it asks one */
  def run(t: Table, python: List[String]): Either[String, Val] =
    val source = python.mkString("\n")
    if !"""(?m)^\s*answer\s*=""".r.findFirstIn(source.linesIterator.map(Program.uncomment).mkString("\n")).isDefined then
      Left("the query never sets `answer`")
    else P.run(source, input(t)).left.map("the query fails: " + _).flatMap(d => value(d.value)).flatMap(a =>
      t.ask.kind match
        case AskKind.Typed(ty) => Solve.coerce(ty, a)
        case AskKind.Count | AskKind.Index(_) => Solve.coerce(Ty.Int, a)
        case _ => Right(a))
