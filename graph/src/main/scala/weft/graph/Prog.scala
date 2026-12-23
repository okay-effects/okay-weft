package weft.graph

import scala.collection.immutable.VectorMap
import scala.collection.mutable

/** A SMALL, EXACT PROGRAMMING LANGUAGE AS A SUBAGENT (SPEC §17.8): the part of Python a model writes for a computation —
 * integers of any size, floats, booleans, strings, lists, tuples, dicts, sets, comprehensions, `def`, `for`, `while`, `if`,
 * `lambda`, and a few library functions (`math`, `itertools`, `Fraction`, `datetime`). A model reads a problem and WRITES a program; this
 * runs it, exactly, within a step budget: the number is the machine's, not the model's. No files, no network, no imports of
 * anything else. The value of the program is what `answer` holds, else its last expression, else its last `print`. */
object Prog:
  final case class Error(message: String) extends RuntimeException(message)

  // ---- values
  sealed trait V
  final case class I(v: BigInt) extends V
  final case class F(v: Double) extends V
  final case class B(v: Boolean) extends V
  final case class S(v: String) extends V
  final case class L(v: Vector[V], tuple: Boolean = false) extends V
  final case class D(v: Map[V, V]) extends V
  final case class St(v: Set[V]) extends V
  final case class Q(n: BigInt, d: BigInt) extends V   // an exact fraction, d > 0 and lowest terms
  case object NoneV extends V
  final case class Fn(name: String, params: List[(String, Option[Expr])], body: List[Stmt], closure: Env) extends V
  final case class Builtin(name: String, f: List[V] => V) extends V
  final case class Module(name: String) extends V
  /** a date with its time, or (`date`) a date alone; a period of time */
  final case class At(v: java.time.LocalDateTime, date: Boolean) extends V
  final case class Took(micros: BigInt) extends V
  /** a type that is called to make a value and has functions of its own (`date.today()`) */
  final case class Cls(name: String, make: List[V] => V, has: Map[String, V]) extends V
  /** keyword arguments given to a builtin: the last argument it receives */
  final case class Kw(v: Map[String, V]) extends V

  // ---- syntax
  sealed trait Expr
  final case class Lit(v: V) extends Expr
  final case class Name(n: String) extends Expr
  final case class Bin(op: String, a: Expr, b: Expr) extends Expr
  final case class Un(op: String, a: Expr) extends Expr
  final case class BoolOp(and: Boolean, a: Expr, b: Expr) extends Expr
  final case class Cmp(first: Expr, rest: List[(String, Expr)]) extends Expr
  final case class IfE(c: Expr, a: Expr, b: Expr) extends Expr
  final case class Call(f: Expr, args: List[Expr], kw: List[(String, Expr)]) extends Expr
  final case class Attr(a: Expr, n: String) extends Expr
  final case class Index(a: Expr, i: Expr) extends Expr
  final case class Slice(a: Expr, lo: Option[Expr], hi: Option[Expr], step: Option[Expr]) extends Expr
  final case class ListE(xs: List[Expr], tuple: Boolean) extends Expr
  final case class DictE(kv: List[(Expr, Expr)]) extends Expr
  final case class SetE(xs: List[Expr]) extends Expr
  final case class Comp(kind: String, elt: Expr, value: Option[Expr], gens: List[(Expr, Expr, List[Expr])]) extends Expr
  final case class Lambda(params: List[String], body: Expr) extends Expr
  final case class Star(a: Expr) extends Expr

  sealed trait Stmt
  final case class Assign(targets: List[Expr], value: Expr) extends Stmt
  final case class AugAssign(target: Expr, op: String, value: Expr) extends Stmt
  final case class ExprS(e: Expr) extends Stmt
  final case class If(c: Expr, a: List[Stmt], b: List[Stmt]) extends Stmt
  final case class While(c: Expr, body: List[Stmt]) extends Stmt
  final case class For(target: Expr, it: Expr, body: List[Stmt]) extends Stmt
  final case class Def(name: String, params: List[(String, Option[Expr])], body: List[Stmt]) extends Stmt
  final case class Return(e: Option[Expr]) extends Stmt
  case object Break extends Stmt
  case object Continue extends Stmt
  case object Pass extends Stmt
  final case class Assert(c: Expr, msg: Option[Expr]) extends Stmt
  /** modules, each with the name it is given: one that is not known here is an error where it is used */
  final case class Import(names: List[(String, String)]) extends Stmt
  final case class ImportFrom(module: String, names: List[(String, String)]) extends Stmt

  // ---- lexer (with indentation)
  private enum T:
    case Num(s: String)
    case Str(s: String)
    case FStr(s: String)
    case Id(s: String)
    case Op(s: String)
    case NL
    case Indent
    case Dedent
    case End

  private val ops3 = List("**=", "//=", ">>=", "<<=")
  private val ops2 = List("==", "!=", "<=", ">=", "**", "//", "<<", ">>", "+=", "-=", "*=", "/=", "%=", "&=", "|=", "^=", "->")

  private def lex(src: String): Vector[T] =
    val out = Vector.newBuilder[T]
    val indents = mutable.Stack(0)
    var depth = 0
    for raw <- src.replace("\r", "").split("\n", -1) do
      val line = raw
      val trimmed = line.trim
      if trimmed.isEmpty || trimmed.startsWith("#") then ()
      else
        if depth == 0 then
          val ind = line.takeWhile(c => c == ' ' || c == '\t').map(c => if c == '\t' then 4 else 1).sum
          if ind > indents.top then { indents.push(ind); out += T.Indent }
          else while ind < indents.top do { indents.pop(); out += T.Dedent }
          if ind != indents.top then throw Error("inconsistent indentation")
        var i = line.indexOf(trimmed.head)
        while i < line.length do
          val c = line(i)
          if c == ' ' || c == '\t' then i += 1
          else if c == '#' then i = line.length
          else if c.isDigit || (c == '.' && i + 1 < line.length && line(i + 1).isDigit) then
            val st = i
            while i < line.length && (line(i).isLetterOrDigit || line(i) == '.' || line(i) == '_' ||
              ((line(i) == '-' || line(i) == '+') && (line(i - 1) == 'e' || line(i - 1) == 'E') && !line.substring(st, i).startsWith("0x"))) do i += 1
            out += T.Num(line.substring(st, i).replace("_", ""))
          else if c.isLetter || c == '_' then
            val st = i
            while i < line.length && (line(i).isLetterOrDigit || line(i) == '_') do i += 1
            val word = line.substring(st, i)
            if (word == "f" || word == "F") && i < line.length && (line(i) == '"' || line(i) == '\'') then
              val q = line(i); i += 1
              val sb = StringBuilder()
              while i < line.length && line(i) != q do { sb += line(i); i += 1 }
              if i >= line.length then throw Error("unterminated string")
              i += 1
              out += T.FStr(sb.toString)
            else out += T.Id(word)
          else if c == '"' || c == '\'' then
            val q = c; i += 1
            val sb = StringBuilder()
            while i < line.length && line(i) != q do
              if line(i) == '\\' && i + 1 < line.length then
                line(i + 1) match
                  case 'n' => sb += '\n'; case 't' => sb += '\t'; case ch => sb += ch
                i += 2
              else { sb += line(i); i += 1 }
            if i >= line.length then throw Error("unterminated string")
            i += 1
            out += T.Str(sb.toString)
          else
            val three = line.substring(i, math.min(i + 3, line.length))
            val two = line.substring(i, math.min(i + 2, line.length))
            val op = if ops3.contains(three) then three else if ops2.contains(two) then two else c.toString
            if !"+-*/%<>=!&|^~()[]{},:.;@".contains(op.head) then throw Error(s"unexpected character `$c`")
            if "([{".contains(op) then depth += 1
            if ")]}".contains(op) then depth -= 1
            out += T.Op(op); i += op.length
        if depth == 0 then out += T.NL
    while indents.top > 0 do { indents.pop(); out += T.Dedent }
    out += T.End
    out.result()

  // ---- parser
  private final class Parser(ts: Vector[T]):
    var p = 0
    def peek: T = ts(p)
    def next(): T = { val t = ts(p); p += 1; t }
    def isOp(s: String): Boolean = peek == T.Op(s)
    def isId(s: String): Boolean = peek == T.Id(s)
    def accept(s: String): Boolean = if isOp(s) then { p += 1; true } else false
    def acceptId(s: String): Boolean = if isId(s) then { p += 1; true } else false
    def expect(s: String): Unit = if !accept(s) then throw Error(s"expected `$s`, found ${show(peek)}")
    def show(t: T): String = t match
      case T.Num(s) => s; case T.Str(s) => s"'$s'"; case T.FStr(s) => s"f'$s'"; case T.Id(s) => s; case T.Op(s) => s
      case T.NL => "end of line"; case T.Indent => "indent"; case T.Dedent => "dedent"; case T.End => "end"

    def program(): List[Stmt] =
      val b = List.newBuilder[Stmt]
      while peek != T.End do
        if peek == T.NL then p += 1 else b ++= statement()
      b.result()

    def block(): List[Stmt] =
      expect(":")
      if peek == T.NL then
        p += 1
        if next() != T.Indent then throw Error("expected an indented block")
        val b = List.newBuilder[Stmt]
        while peek != T.Dedent && peek != T.End do if peek == T.NL then p += 1 else b ++= statement()
        if peek == T.Dedent then p += 1
        b.result()
      else simpleLine()

    def simpleLine(): List[Stmt] =
      val b = List.newBuilder[Stmt]
      b += simple()
      while accept(";") do if peek != T.NL then b += simple()
      if peek == T.NL then p += 1
      // `val d = 1`, another language's: two statements it was, the second one good
      else if peek != T.Dedent && peek != T.End then throw Error(s"invalid syntax at `${show(peek)}`")
      b.result()

    def statement(): List[Stmt] = peek match
      case T.Id("if") => p += 1; List(ifRest())
      case T.Id("while") => p += 1; val c = expr(); List(While(c, block()))
      case T.Id("for") =>
        p += 1; val t = targets(); if !acceptId("in") then throw Error("expected `in`"); val it = exprList(); List(For(t, it, block()))
      case T.Id("def") =>
        p += 1
        val name = ident(); expect("(")
        val ps = List.newBuilder[(String, Option[Expr])]
        while !isOp(")") do
          val n = ident(); ps += n -> (if accept("=") then Some(expr()) else None); if !isOp(")") then expect(",")
        expect(")"); if accept("->") then expr()
        List(Def(name, ps.result(), block()))
      case _ => simpleLine()

    def ifRest(): Stmt =
      val c = expr(); val a = block()
      if acceptId("elif") then If(c, a, List(ifRest()))
      else if acceptId("else") then If(c, a, block())
      else If(c, a, Nil)

    def ident(): String = next() match { case T.Id(s) => s; case t => throw Error(s"expected a name, found ${show(t)}") }

    def targets(): Expr =
      val first = orExpr()
      if isOp(",") then
        val xs = mutable.ListBuffer(first)
        while accept(",") && !isId("in") do xs += orExpr()
        ListE(xs.toList, true)
      else first

    def simple(): Stmt = peek match
      case T.Id("return") => p += 1; Return(if peek == T.NL || isOp(";") then None else Some(exprList()))
      case T.Id("break") => p += 1; Break
      case T.Id("continue") => p += 1; Continue
      case T.Id("pass") => p += 1; Pass
      case T.Id("assert") =>
        p += 1
        val c = expr()
        Assert(c, if accept(",") then Some(expr()) else None)
      case T.Id("import") =>
        p += 1
        val names = List.newBuilder[(String, String)]
        while
          val n = ident()
          while accept(".") do ident()
          names += n -> (if acceptId("as") then ident() else n)
          accept(",")
        do ()
        Import(names.result())
      case T.Id("from") =>
        p += 1
        val mod = ident()
        while accept(".") do ident()
        if !acceptId("import") then throw Error("expected `import`")
        val names = List.newBuilder[(String, String)]
        if accept("*") then names += (("*", "*"))
        else
          val paren = accept("(")
          var go = true
          while go do
            val n = ident(); val alias = if acceptId("as") then ident() else n
            names += ((n, alias)); go = accept(",") && !(paren && isOp(")"))
          if paren then expect(")")
        ImportFrom(mod, names.result())
      case _ =>
        val e = exprList()
        peek match
          case T.Op(op) if op.length >= 2 && op.endsWith("=") && !Set("==", "!=", "<=", ">=").contains(op) =>
            p += 1; AugAssign(e, op.dropRight(1), exprList())
          case T.Op("=") =>
            val ts = mutable.ListBuffer(e)
            var v = e
            while accept("=") do { v = exprList(); ts += v }
            Assign(ts.dropRight(1).toList, ts.last)
          case _ => ExprS(e)

    /** an f-string: the text, and each `{expr}` or `{expr:spec}` formatted by `__fmt` */
    def fstring(s: String): Expr =
      val parts = scala.collection.mutable.ListBuffer.empty[Expr]
      val text = StringBuilder()
      var j = 0
      def flush(): Unit = if text.nonEmpty then { parts += Lit(S(text.toString)); text.clear() }
      while j < s.length do
        if s(j) == '{' && j + 1 < s.length && s(j + 1) == '{' then { text += '{'; j += 2 }
        else if s(j) == '}' && j + 1 < s.length && s(j + 1) == '}' then { text += '}'; j += 2 }
        else if s(j) == '{' then
          val end = s.indexOf('}', j)
          if end < 0 then throw Error("an f-string `{` is not closed")
          val inner = s.substring(j + 1, end)
          // the format of a date has colons of its own: {d:%H:%M}
          val colon = Some(inner.indexOf(":%")).filter(_ >= 0).getOrElse(inner.lastIndexOf(':'))
          val (code, spec) = if colon >= 0 && !inner.substring(0, colon).endsWith("!") then (inner.take(colon), inner.drop(colon + 1)) else (inner, "")
          flush()
          val sub = new Parser(lex(code.trim) :+ T.NL)
          parts += Call(Name("__fmt"), List(sub.expr(), Lit(S(spec))), Nil)
          j = end + 1
        else { text += s(j); j += 1 }
      flush()
      parts.toList match
        case Nil => Lit(S(""))
        case h :: t => t.foldLeft(h)((a, b) => Bin("+", Call(Name("str"), List(a), Nil), Call(Name("str"), List(b), Nil)))

    def exprList(): Expr =
      val first = if isOp("*") then { p += 1; Star(expr()) } else expr()
      if isOp(",") then
        val xs = mutable.ListBuffer(first)
        while accept(",") && !(peek == T.NL || isOp("=") || isOp(")") || isOp("]") || peek == T.End) do xs += expr()
        ListE(xs.toList, true)
      else first

    def expr(): Expr =
      if acceptId("lambda") then
        val ps = mutable.ListBuffer.empty[String]
        while !isOp(":") do { ps += ident(); if !isOp(":") then expect(",") }
        expect(":"); Lambda(ps.toList, expr())
      else
        val a = orTest()
        if acceptId("if") then { val c = orTest(); if !acceptId("else") then throw Error("expected `else`"); IfE(c, a, expr()) } else a

    def orTest(): Expr = { var a = andTest(); while acceptId("or") do a = BoolOp(false, a, andTest()); a }
    def andTest(): Expr = { var a = notTest(); while acceptId("and") do a = BoolOp(true, a, notTest()); a }
    def notTest(): Expr = if acceptId("not") then Un("not", notTest()) else comparison()
    def orExpr(): Expr = bitOr()

    def comparison(): Expr =
      val first = bitOr()
      val rest = List.newBuilder[(String, Expr)]
      var go = true
      while go do
        val op = peek match
          case T.Op(o) if Set("==", "!=", "<", ">", "<=", ">=").contains(o) => p += 1; Some(o)
          case T.Id("in") => p += 1; Some("in")
          case T.Id("not") if ts(p + 1) == T.Id("in") => p += 2; Some("not in")
          case T.Id("is") => p += 1; Some(if acceptId("not") then "is not" else "is")
          case _ => None
        op match
          case Some(o) => rest += o -> bitOr()
          case None => go = false
      val r = rest.result()
      if r.isEmpty then first else Cmp(first, r)

    private def left(next: () => Expr, ops: Set[String]): Expr =
      var a = next()
      var go = true
      while go do peek match
        case T.Op(o) if ops.contains(o) => p += 1; a = Bin(o, a, next())
        case _ => go = false
      a
    def bitOr(): Expr = left(() => bitXor(), Set("|"))
    def bitXor(): Expr = left(() => bitAnd(), Set("^"))
    def bitAnd(): Expr = left(() => shift(), Set("&"))
    def shift(): Expr = left(() => arith(), Set("<<", ">>"))
    def arith(): Expr = left(() => term(), Set("+", "-"))
    def term(): Expr = left(() => factor(), Set("*", "/", "//", "%"))
    def factor(): Expr =
      if accept("-") then Un("-", factor()) else if accept("+") then factor() else if accept("~") then Un("~", factor()) else power()
    def power(): Expr =
      val b = postfix()
      if accept("**") then Bin("**", b, factor()) else b

    def args(): (List[Expr], List[(String, Expr)]) =
      val pos = List.newBuilder[Expr]; val kw = List.newBuilder[(String, Expr)]
      while !isOp(")") do
        (peek, ts(p + 1)) match
          case (T.Id(n), T.Op("=")) => p += 2; kw += n -> expr()
          case _ =>
            if accept("*") then pos += Star(expr())
            else
              val e = expr()
              if isId("for") then pos += comprehension("gen", e, None) else pos += e
        if !isOp(")") then expect(",")
      expect(")")
      (pos.result(), kw.result())

    def comprehension(kind: String, elt: Expr, value: Option[Expr]): Expr =
      val gens = List.newBuilder[(Expr, Expr, List[Expr])]
      while acceptId("for") do
        val t = targets()
        if !acceptId("in") then throw Error("expected `in`")
        val it = orTest()
        val conds = List.newBuilder[Expr]
        while isId("if") do { p += 1; conds += orTest() }
        gens += ((t, it, conds.result()))
      Comp(kind, elt, value, gens.result())

    def postfix(): Expr =
      var a = atom()
      var go = true
      while go do
        if accept("(") then { val (ps, kw) = args(); a = Call(a, ps, kw) }
        else if accept(".") then a = Attr(a, ident())
        else if accept("[") then
          def part(): Option[Expr] = if isOp(":") || isOp("]") then None else Some(expr())
          val lo = part()
          if accept(":") then
            val hi = part(); val st = if accept(":") then part() else None
            expect("]"); a = Slice(a, lo, hi, st)
          else
            val items = mutable.ListBuffer(lo.get)
            while accept(",") do if !isOp("]") then items += expr()
            expect("]"); a = Index(a, if items.length == 1 then items.head else ListE(items.toList, true))
        else go = false
      a

    def atom(): Expr = next() match
      case T.Num(s) =>
        if s.startsWith("0x") then Lit(I(BigInt(s.drop(2), 16)))
        else if s.startsWith("0b") then Lit(I(BigInt(s.drop(2), 2)))
        else if s.contains('.') || s.contains('e') || s.contains('E') then Lit(F(s.toDouble))
        else Lit(I(BigInt(s)))
      case T.FStr(s) => fstring(s)
      case T.Str(s) =>
        var r = s
        while peek.isInstanceOf[T.Str] do r += (next() match { case T.Str(x) => x; case _ => "" })
        Lit(S(r))
      case T.Id("True") => Lit(B(true))
      case T.Id("False") => Lit(B(false))
      case T.Id("None") => Lit(NoneV)
      case T.Id(n) => Name(n)
      case T.Op("(") =>
        if accept(")") then ListE(Nil, true)
        else
          val first = if isOp("*") then { p += 1; Star(expr()) } else expr()
          if isId("for") then { val c = comprehension("gen", first, None); expect(")"); c }
          else if isOp(",") then
            val xs = mutable.ListBuffer(first)
            while accept(",") do if !isOp(")") then xs += expr()
            expect(")"); ListE(xs.toList, true)
          else { expect(")"); first }
      case T.Op("[") =>
        if accept("]") then ListE(Nil, false)
        else
          val first = if isOp("*") then { p += 1; Star(expr()) } else expr()
          if isId("for") then { val c = comprehension("list", first, None); expect("]"); c }
          else
            val xs = mutable.ListBuffer(first)
            while accept(",") do if !isOp("]") then xs += (if isOp("*") then { p += 1; Star(expr()) } else expr())
            expect("]"); ListE(xs.toList, false)
      case T.Op("{") =>
        if accept("}") then DictE(Nil)
        else
          val k = expr()
          if accept(":") then
            val v = expr()
            if isId("for") then { val c = comprehension("dict", k, Some(v)); expect("}"); c }
            else
              val kv = mutable.ListBuffer(k -> v)
              while accept(",") do if !isOp("}") then { val kk = expr(); expect(":"); kv += kk -> expr() }
              expect("}"); DictE(kv.toList)
          else if isId("for") then { val c = comprehension("set", k, None); expect("}"); c }
          else
            val xs = mutable.ListBuffer(k)
            while accept(",") do if !isOp("}") then xs += expr()
            expect("}"); SetE(xs.toList)
      case t => throw Error(s"unexpected ${show(t)}")

  // ---- environment and control flow
  final class Env(val vars: mutable.HashMap[String, V], val parent: Option[Env]):
    def get(n: String): Option[V] = vars.get(n).orElse(parent.flatMap(_.get(n)))
    def set(n: String, v: V): Unit = vars(n) = v
    /** a changed object rebound where its name lives (a list appended to inside a comprehension or a function) */
    def update(n: String, v: V): Unit =
      if vars.contains(n) || !parent.exists(_.get(n).isDefined) then vars(n) = v else parent.foreach(_.update(n, v))

  private sealed trait Flow extends scala.util.control.ControlThrowable
  private final case class ReturnF(v: V) extends Flow
  private case object BreakF extends Flow
  private case object ContinueF extends Flow

  // ---- the machine
  final class Machine(fuel: Long, val input: Map[String, V] = Map.empty, deadline: Long = Long.MaxValue,
      watch: Boolean = false):
    private var steps = 0L
    def stepsTaken: Long = steps
    private var depth = 0
    val out = mutable.ArrayBuffer.empty[String]
    /** a line begun by `print(…, end=" ")` and not ended yet */
    private var line = ""
    def print(s: String, end: String): Unit =
      val all = line + s + end
      if all.endsWith("\n") then { out += all.dropRight(1); line = "" } else line = all
    /** how often each loop's body was begun, by the statement itself */
    val passes = java.util.IdentityHashMap[Stmt, Long]()
    private def pass(s: Stmt): Unit = { passes.put(s, passes.getOrDefault(s, 0L) + 1); () }

    // WHERE THIS MACHINE IS NOT PYTHON. Its lists, dicts and sets are values, Python's are objects: two names of one
    // object see each other's changes there and not here. So the names that may hold one object are kept together, and
    // a change through one of them is a doubt; a set's order is one too. Only `trace` asks: it says "exactly"
    var doubt: Option[String] = None
    private def doubted(why: String): Unit = if watch && doubt.isEmpty then doubt = Some(why)
    /** a set's order is Python's own: seen by whatever goes through one or shows one */
    private def ordered(v: V): Unit = v match
      case St(xs) if xs.size > 1 => doubted("it depends on the order of a set")
      case L(xs, _) if watch => xs.foreach(ordered)
      case _ => ()
    private val Orderless = Set("sorted", "sum", "min", "max", "len", "set", "frozenset", "any", "all", "bool")
    private var together = Vector.empty[Set[String]]
    private val Elsewhere = "*"
    private def changeable(v: V): Boolean = v match
      case L(_, false) | D(_) | St(_) => true; case L(xs, _) => xs.exists(changeable); case _ => false
    private def holds(v: V): Boolean = v match
      case L(xs, _) => xs.exists(changeable); case D(m) => m.valuesIterator.exists(changeable); case _ => false
    private def names(e: Expr, env: Env): Set[String] = e match
      case Name(n) => if env.get(n).exists(changeable) then Set(n) else Set.empty
      case Index(a, _) => names(a, env)
      case Slice(a, _, _, _) => names(a, env)
      case Attr(a, _) => names(a, env)
      case Star(a) => names(a, env)
      case Bin(op, a, b) => 
        names(a, env) ++ names(b, env) ++ (if op == "*" && (nests(a) || nests(b)) then Set(Elsewhere) else Set.empty)
      case BoolOp(_, a, b) => names(a, env) ++ names(b, env)
      case IfE(_, a, b) => names(a, env) ++ names(b, env)
      case Call(f, as, kw) => names(f, env) ++ (as ++ kw.map(_._2)).flatMap(names(_, env))
      case ListE(xs, _) => xs.flatMap(names(_, env)).toSet
      case DictE(kv) => kv.flatMap((_, v) => names(v, env)).toSet
      case Comp(_, elt, value, gens) => (elt +: value.toList ++: gens.map(_._2)).flatMap(names(_, env)).toSet
      case _ => Set.empty
    /** a list written with something changeable in it: `[[0]] * 2` is one row twice */
    private def nests(e: Expr): Boolean = e match
      case ListE(xs, _) => xs.exists { case Lit(_) | Un(_, _) | Cmp(_, _) => false; case _ => true }
      case Bin(_, a, b) => nests(a) || nests(b)
      case _ => false
    /** the names whose object `v`, the value of `e`, is or has in it */
    private def from(e: Expr, v: V, env: Env): Set[String] =
      val made = e match
        case Name(_) | Index(_, _) | IfE(_, _, _) | BoolOp(_, _, _) | Call(_, _, _) => false
        case _ => true
      val copied = made || (e match
        case Call(Name("list" | "sorted" | "dict" | "set" | "tuple" | "reversed"), _, _) => true
        case _ => false)
      if watch && (if copied then holds(v) else changeable(v)) then names(e, env) else Set.empty
    private def tie(n: String, others: Set[String]): Unit =
      if others.exists(_ != n) then
        val (mine, rest) = together.partition(g => g(n) || g.exists(x => x != Elsewhere && others(x)))
        together = rest :+ (mine.foldLeft(others + n)(_ ++ _))
    private def untie(n: String): Unit = together = together.map(_ - n).filter(_.size > 1)
    private def root(e: Expr): Option[String] = e match
      case Name(n) => Some(n); case Index(a, _) => root(a); case Attr(a, _) => root(a)
      case Call(f, _, _) => root(f); case _ => None
    private def changed(t: Expr): Unit = if watch then root(t).filter(n => together.exists(_(n))).foreach(n =>
      doubted(s"`$n` is changed while another name may hold the same object"))
    private lazy val lib = new Lib(this)
    private val globals = Env(mutable.HashMap.empty[String, V], None)
    lib.all.foreach((k, v) => globals.set(k, v))
    input.foreach((k, v) => globals.set(k, v))

    private def tick(): Unit =
      steps += 1
      if steps > fuel then throw Error("out of steps (the program runs too long)")
      if (steps & 4095L) == 0L && System.nanoTime() > deadline then throw Error("out of time (the program runs too long)")

    def run(prog: List[Stmt]): Option[V] =
      var last: Option[V] = None
      prog.foreach {
        case ExprS(e) => last = Some(eval(e, globals))
        case s => exec(s, globals)
      }
      if line.nonEmpty then { out += line; line = "" }
      globals.get("answer").orElse(last.filter(_ != NoneV)).orElse(out.lastOption.map(S(_)))

    def printed: String = out.mkString("\n")
    /** the program's own names and what they hold at its end */
    def held: Map[String, V] = globals.vars.toMap.filter((k, v) => !input.contains(k) && (v match
      case _: Fn | _: Builtin | _: Module | _: Cls => false
      case _ => true))

    private def block(ss: List[Stmt], env: Env): Unit = ss.foreach(exec(_, env))

    private def exec(s: Stmt, env: Env): Unit =
      tick()
      s match
        case ExprS(e) => eval(e, env); ()
        case Assign(ts, v) => val x = eval(v, env); ts.foreach(assign(_, x, env))
          val of = from(v, x, env)
          ts.foreach(bound(_, of, ts.size > 1 && changeable(x)))
        case AugAssign(t, op, v) =>
          val cur = eval(t, env)
          val r = eval(v, env)
          if changeable(cur) then changed(t)
          // lists grow in place
          assign(t, if op == "+" then (cur, r) match { case (L(a, tu), L(b, _)) => L(a ++ b, tu); case _ => binary("+", cur, r) } else binary(op, cur, r), env)
        case If(c, a, b) => if truthy(eval(c, env)) then block(a, env) else block(b, env)
        case While(c, body) =>
          try while truthy(eval(c, env)) do
            tick(); pass(s)
            try block(body, env) catch case ContinueF => ()
          catch case BreakF => ()
        case For(t, it, body) =>
          val over = eval(it, env)
          if over.isInstanceOf[St] then ordered(over)
          val of = if watch && holds(over) then names(it, env) else Set.empty[String]
          try iterate(over).foreach { x =>
            tick(); pass(s); assign(t, x, env); bound(t, of, false)
            try block(body, env) catch case ContinueF => () }
          catch case BreakF => ()
        case Def(n, ps, body) => env.set(n, Fn(n, ps.map((a, d) => (a, d)), body, env))
        case Assert(c, msg) =>
          if !truthy(eval(c, env)) then
            throw Error("assertion failed" + msg.fold("")(m => ": " + show(eval(m, env))))
        case Return(e) => throw ReturnF(e.fold(NoneV: V)(eval(_, env)))
        case Break => throw BreakF
        case Continue => throw ContinueF
        case Pass => ()
        case Import(names) => names.foreach((n, alias) => lib.module(n).foreach(env.set(alias, _)))
        case ImportFrom(mod, names) =>
          val src = lib.times.modules.getOrElse(mod, if mod == "math" then lib.mathLib else lib.all)
          names.foreach {
            case ("*", _) => src.foreach((k, v) => env.set(k, v))
            case (n, alias) => env.set(alias, src.getOrElse(n, lib.all.getOrElse(n, throw Error(s"cannot import `$n` from $mod"))))
          }

    /** the names in `t` given a value that `of` may hold too */
    private def bound(t: Expr, of: Set[String], twice: Boolean): Unit = if watch then t match
      case Name(n) => untie(n); tie(n, if twice then of + Elsewhere else of)
      case ListE(ts, _) => ts.foreach(bound(_, of, twice))
      case Star(a) => bound(a, of, twice)
      case other => root(other).foreach(tie(_, if twice then of + Elsewhere else of))

    private def assign(t: Expr, v: V, env: Env): Unit = t match
      case Name(n) => env.set(n, v)
      case ListE(ts, _) =>
        val xs = iterate(v).toVector
        val star = ts.indexWhere(_.isInstanceOf[Star])
        if star < 0 then
          if xs.length != ts.length then throw Error(s"cannot unpack ${xs.length} values into ${ts.length}")
          ts.zip(xs).foreach((a, b) => assign(a, b, env))
        else
          val after = ts.length - star - 1
          ts.take(star).zip(xs).foreach((a, b) => assign(a, b, env))
          ts(star) match { case Star(x) => assign(x, L(xs.slice(star, xs.length - after)), env); case _ => () }
          ts.drop(star + 1).zip(xs.takeRight(after)).foreach((a, b) => assign(a, b, env))
      case Index(a, i) =>
        val key = eval(i, env)
        val container = eval(a, env)
        val updated = container match
          case L(xs, tu) =>
            if tu then throw Error("a tuple cannot be changed")
            L(xs.updated(norm(key, xs.length), v))
          case D(m) => D(m.updated(key, v))
          case x => throw Error(s"cannot assign into ${typeName(x)}")
        mutate(a, updated, env)
      case x => throw Error("cannot assign to this")

    /** the object a name or an item holds is changed (`t.update(...)`, `t[k] = v`): Python changes the object, so the
     * new value is rebound where the name lives, not in the scope of the change (tq3: an update in a comprehension
     * left the outer dict empty) */
    private def mutate(t: Expr, v: V, env: Env): Unit =
      changed(t)
      t match
        case Name(n) => env.update(n, v)
        case other => assign(other, v, env)

    private def norm(i: V, n: Int): Int = i match
      case I(k) => val j = if k < 0 then k + n else k; if j < 0 || j >= n then throw Error("index out of range") else j.toInt
      case B(b) => if b then 1 else 0
      case x => throw Error(s"index must be an integer, not ${typeName(x)}")

    def typeName(v: V): String = v match
      case I(_) => "int"; case F(_) => "float"; case B(_) => "bool"; case S(_) => "str"; case L(_, t) => if t then "tuple" else "list"
      case D(_) => "dict"; case St(_) => "set"; case Q(_, _) => "Fraction"; case NoneV => "None"
      case At(_, d) => if d then "date" else "datetime"; case Took(_) => "timedelta"; case _ => "function"

    def truthy(v: V): Boolean = v match
      case B(b) => b; case I(i) => i != 0; case F(f) => f != 0; case S(s) => s.nonEmpty; case L(xs, _) => xs.nonEmpty
      case D(m) => m.nonEmpty; case St(s) => s.nonEmpty; case Q(n, _) => n != 0; case NoneV => false
      case Took(us) => us != 0; case _ => true

    def iterate(v: V): Iterator[V] = v match
      case L(xs, _) => xs.iterator
      case S(s) => s.iterator.map(c => S(c.toString))
      case D(m) => m.keysIterator
      case St(s) => s.iterator
      case x => throw Error(s"${typeName(x)} is not iterable")

    def eval(e: Expr, env: Env): V =
      tick()
      e match
        case Lit(v) => v
        case Name(n) => env.get(n).getOrElse(throw Error(s"name `$n` is not defined"))
        case Bin(op, a, b) => binary(op, eval(a, env), eval(b, env))
        case Un("not", a) => B(!truthy(eval(a, env)))
        case Un("-", a) => eval(a, env) match
          case I(i) => I(-i); case F(f) => F(-f); case B(b) => I(if b then -1 else 0); case Q(n, d) => Q(-n, d)
          case Took(us) => Took(-us)
          case x => throw Error(s"bad operand for -: ${typeName(x)}")
        case Un("~", a) => eval(a, env) match { case I(i) => I(-i - 1); case x => throw Error("bad operand for ~") }
        case Un(_, a) => eval(a, env)
        case BoolOp(and, a, b) => val x = eval(a, env); if and then (if truthy(x) then eval(b, env) else x) else (if truthy(x) then x else eval(b, env))
        case Cmp(first, rest) =>
          var l = eval(first, env); var ok = true; val it = rest.iterator
          while ok && it.hasNext do
            val (op, re) = it.next(); val r = eval(re, env)
            ok = compare(op, l, r); l = r
          B(ok)
        case IfE(c, a, b) => if truthy(eval(c, env)) then eval(a, env) else eval(b, env)
        case Call(f, as, kw) =>
          val fv = f match
            case Attr(obj, n) => method(eval(obj, env), n, obj, env)
            case _ => eval(f, env)
          val args = as.flatMap { case Star(x) => iterate(eval(x, env)).toList; case x => List(eval(x, env)) }
          val named = kw.map((k, v) => k -> eval(v, env))
          if watch && fv.isInstanceOf[Builtin] && !(f match { case Name(n) => Orderless(n); case _ => false }) then
            args.foreach(ordered)
          val r = apply(fv, args, named)
          fv match
            // what is put into a container is held by it
            case _: Builtin if watch => f match
              case Attr(obj, "append" | "add" | "insert" | "extend" | "update" | "setdefault") =>
                as.zip(args).foreach((e, v) => root(obj).foreach(tie(_, from(e, v, env))))
              case _ => ()
            case _ => ()
          r
        case Attr(a, n) => attr(eval(a, env), n)
        case Index(a, i) => index(eval(a, env), eval(i, env))
        case Slice(a, lo, hi, st) => slice(eval(a, env), lo.map(eval(_, env)), hi.map(eval(_, env)), st.map(eval(_, env)))
        case ListE(xs, tu) =>
          L(xs.flatMap { case Star(x) => iterate(eval(x, env)).toList; case x => List(eval(x, env)) }.toVector, tu)
        case DictE(kv) => D(kv.map((k, v) => eval(k, env) -> eval(v, env)).to(VectorMap))
        case SetE(xs) => St(xs.map(eval(_, env)).toSet)
        case Comp(kind, elt, value, gens) =>
          val res = Vector.newBuilder[V]; val kvs = mutable.LinkedHashMap.empty[V, V]
          def go(gs: List[(Expr, Expr, List[Expr])], scope: Env): Unit = gs match
            case Nil =>
              kind match
                case "dict" => kvs(eval(elt, scope)) = eval(value.get, scope)
                case _ => res += eval(elt, scope)
            case (t, it, conds) :: rest =>
              val over = eval(it, scope)
              if over.isInstanceOf[St] then ordered(over)
              iterate(over).foreach { x =>
                tick()
                val inner = Env(mutable.HashMap.empty, Some(scope)); assign(t, x, inner)
                if conds.forall(c => truthy(eval(c, inner))) then go(rest, inner) }
          if elt.isInstanceOf[Lambda] then doubted("functions made in a comprehension share its variable")
          go(gens, env)
          kind match
            case "dict" => D(kvs.to(VectorMap))
            case "set" => St(res.result().toSet)
            case _ => L(res.result())
        case Lambda(ps, body) => Fn("<lambda>", ps.map(_ -> None), List(Return(Some(body))), env)
        case Star(_) => throw Error("misplaced *")

    def apply(f: V, args: List[V], kw: List[(String, V)] = Nil): V = f match
      case Builtin(_, g) => g(if kw.isEmpty then args else args :+ Kw(kw.toMap))
      case Cls(_, make, _) => make(if kw.isEmpty then args else args :+ Kw(kw.toMap))
      case Fn(name, ps, body, closure) =>
        depth += 1
        if depth > 400 then { depth = 0; throw Error("recursion too deep") }
        try
          val local = Env(mutable.HashMap.empty, Some(closure))
          val supplied = args.iterator
          ps.foreach { (n, d) =>
            val v: V = if supplied.hasNext then supplied.next() else kw.find(_._1 == n).map(_._2)
              .orElse(d.map(eval(_, closure))).getOrElse(throw Error(s"$name() misses `$n`"))
            local.set(n, v)
            // a parameter holds its caller's object, or its default's, one for all calls
            if watch then
              untie(n)
              if changeable(v) then tie(n, Set(Elsewhere)) }
          try { block(body, local); NoneV } catch case ReturnF(v) => v
        finally depth -= 1
      case x => throw Error(s"${typeName(x)} is not callable")

    private def attr(v: V, n: String): V = v match
      case Module("math") => lib.mathLib.getOrElse(n, throw Error(s"math has no `$n`"))
      case Module(m) => lib.times.modules.getOrElse(m, lib.all).getOrElse(n, throw Error(s"$m has no `$n`"))
      case Q(a, b) if n == "numerator" => I(a)
      case Q(a, b) if n == "denominator" => I(b)
      // a method named, not called (`max(t, key=t.get)`): the bound method is the value
      case x => lib.times.field(x, n).orElse(lib.bound(x, n))
        .getOrElse(throw Error(s"${typeName(x)} has no attribute `$n`"))

    /** a method of a value: a function bound to it (a list's `append` returns the new list, and the name it was called on is assigned) */
    private def method(obj: V, n: String, target: Expr, env: Env): V = obj match
      case Module(_) | Cls(_, _, _) => attr(obj, n)
      case L(xs, tu) if !tu && Set("append", "extend", "pop", "insert", "remove", "sort", "reverse", "clear").contains(n) =>
        Builtin(n, args =>
          val (res, ret): (Vector[V], V) = n match
            case "append" => (xs :+ args.head, NoneV)
            case "extend" => (xs ++ iterate(args.head), NoneV)
            case "insert" => val i = norm1(args.head, xs.length); (xs.patch(i, List(args(1)), 0), NoneV)
            case "pop" =>
              val i = if args.isEmpty then xs.length - 1 else norm(args.head, xs.length)
              if xs.isEmpty then throw Error("pop from empty list")
              (xs.patch(i, Nil, 1), xs(i))
            case "remove" => val i = xs.indexWhere(equal(_, args.head)); if i < 0 then throw Error("not in list") else (xs.patch(i, Nil, 1), NoneV)
            case "sort" => (xs.sortWith((a, b) => compare("<", a, b)), NoneV)
            case "reverse" => (xs.reverse, NoneV)
            case _ => (Vector.empty, NoneV)
          mutate(target, L(res), env)
          ret)
      case D(m) if Set("update", "pop", "setdefault").contains(n) =>
        Builtin(n, args =>
          n match
            case "update" => mutate(target, D(m ++ (args.head match { case D(o) => o; case _ => Map.empty })), env); NoneV
            case "pop" => val r = m.getOrElse(args.head, throw Error("key not found")); mutate(target, D(m - args.head), env); r
            case _ => val r = m.getOrElse(args.head, args(1)); mutate(target, D(m.updated(args.head, r)), env); r)
      case St(s) if Set("add", "discard", "remove").contains(n) =>
        Builtin(n, args => { mutate(target, St(if n == "add" then s + args.head else s - args.head), env); NoneV })
      case x => lib.bound(x, n).getOrElse(throw Error(s"${typeName(x)} has no method `$n`"))

    private def norm1(i: V, n: Int): Int = i match { case I(k) => math.max(0, math.min(n, (if k < 0 then k + n else k).toInt)); case _ => n }

    private def index(a: V, i: V): V = a match
      case L(xs, _) => xs(norm(i, xs.length))
      case S(s) => S(s(norm(i, s.length)).toString)
      // a defaultdict / Counter is a map with a default (Map.withDefault): its missing key gives the default
      case D(m) => try m(i) catch case _: NoSuchElementException => throw Error(s"key $i not found")
      case x => throw Error(s"${typeName(x)} cannot be indexed")

    private def slice(a: V, lo: Option[V], hi: Option[V], st: Option[V]): V =
      val n = a match { case L(xs, _) => xs.length; case S(s) => s.length; case x => throw Error(s"${typeName(x)} cannot be sliced") }
      def bound(v: Option[V], dflt: Int): Int = v match
        case Some(I(k)) => val j = if k < 0 then k + n else k; math.max(0, math.min(n, j.toInt)); case _ => dflt
      val step = st match { case Some(I(k)) if k != 0 => k.toInt; case _ => 1 }
      val idx =
        if step > 0 then (bound(lo, 0) until bound(hi, n) by step)
        else (st.flatMap(_ => lo).map(v => bound(Some(v), n - 1)).getOrElse(n - 1) until hi.map(v => bound(Some(v), -1)).getOrElse(-1) by step)
      a match
        case L(xs, tu) => L(idx.filter(k => k >= 0 && k < n).map(xs(_)).toVector, tu)
        case S(s) => S(idx.filter(k => k >= 0 && k < n).map(s(_)).mkString)
        case _ => NoneV

    // ---- arithmetic
    private def num(v: V): V = v match { case B(b) => I(if b then 1 else 0); case x => x }
    private def toD(v: V): Double = num(v) match
      case I(i) => i.toDouble; case F(f) => f; case Q(n, d) => n.toDouble / d.toDouble; case x => throw Error(s"${typeName(x)} is not a number")
    private def mkQ(n: BigInt, d: BigInt): V =
      if d == 0 then throw Error("division by zero")
      val g = n.gcd(d); val s = if d < 0 then -1 else 1
      Q(s * n / g, s * d / g)
    private def asQ(v: V): Option[(BigInt, BigInt)] = num(v) match { case I(i) => Some((i, BigInt(1))); case Q(n, d) => Some((n, d)); case _ => None }

    def binary(op: String, a0: V, b0: V): V =
      val (a, b) = (num(a0), num(b0))
      (op, a, b) match
        case ("%", S(_), _) if lib.times.takes(a, b) => S(lib.printf(show(a), List(b)))
        case (_, x, y) if lib.times.takes(x, y) => lib.times.binary(op, x, y)
        case ("+", S(x), S(y)) => S(x + y)
        case ("+", L(x, t), L(y, _)) => L(x ++ y, t)
        case ("*", L(x, t), I(k)) => if x.length * k > 5_000_000 then throw Error("too large") else L(Vector.fill(k.toInt)(x).flatten, t)
        case ("*", I(k), L(x, t)) => binary("*", b, a)
        case ("*", S(x), I(k)) => S(x * k.toInt)
        case ("%", S(x), y) => S(lib.printf(x, y match { case L(vs, true) => vs.toList; case v => List(v) }))
        case ("|", St(x), St(y)) => St(x ++ y)
        case ("&", St(x), St(y)) => St(x.intersect(y))
        case ("-", St(x), St(y)) => St(x -- y)
        case (_, I(x), I(y)) => op match
          case "+" => I(x + y); case "-" => I(x - y); case "*" => I(x * y)
          case "/" => if y == 0 then throw Error("division by zero") else if (x % y) == 0 && false then I(x / y) else F(x.toDouble / y.toDouble)
          case "//" => if y == 0 then throw Error("division by zero") else I(floorDiv(x, y))
          case "%" => if y == 0 then throw Error("modulo by zero") else I(x - y * floorDiv(x, y))
          case "**" =>
            if y >= 0 then { if y > 100000 && x.abs > 1 then throw Error("exponent too large"); I(x.pow(y.toInt)) }
            else F(math.pow(x.toDouble, y.toDouble))
          case "&" => I(x & y); case "|" => I(x | y); case "^" => I(x ^ y)
          case "<<" => I(x << y.toInt); case ">>" => I(x >> y.toInt)
          case _ => throw Error(s"bad operator $op")
        case (_, _, _) if (asQ(a).isDefined && asQ(b).isDefined && (a.isInstanceOf[Q] || b.isInstanceOf[Q])) =>
          val (n1, d1) = asQ(a).get; val (n2, d2) = asQ(b).get
          op match
            case "+" => mkQ(n1 * d2 + n2 * d1, d1 * d2); case "-" => mkQ(n1 * d2 - n2 * d1, d1 * d2)
            case "*" => mkQ(n1 * n2, d1 * d2); case "/" => mkQ(n1 * d2, d1 * n2)
            case "**" => b match
              case I(k) if k >= 0 => mkQ(n1.pow(k.toInt), d1.pow(k.toInt))
              case I(k) => mkQ(d1.pow((-k).toInt), n1.pow((-k).toInt))
              case _ => F(math.pow(toD(a), toD(b)))
            case _ => F(binaryD(op, toD(a), toD(b)))
        case _ => F(binaryD(op, toD(a), toD(b)))

    private def floorDiv(x: BigInt, y: BigInt): BigInt =
      val (q, r) = x /% y
      if r != 0 && ((r < 0) != (y < 0)) then q - 1 else q

    private def binaryD(op: String, x: Double, y: Double): Double = op match
      case "+" => x + y; case "-" => x - y; case "*" => x * y
      case "/" => if y == 0 then throw Error("division by zero") else x / y
      case "//" => if y == 0 then throw Error("division by zero") else math.floor(x / y)
      case "%" => if y == 0 then throw Error("modulo by zero") else x - y * math.floor(x / y)
      case "**" => math.pow(x, y)
      case _ => throw Error(s"bad operator $op for floats")

    def equal(a: V, b: V): Boolean = (num(a), num(b)) match
      case (I(x), I(y)) => x == y
      case (L(x, _), L(y, _)) => x.length == y.length && x.zip(y).forall(equal(_, _))
      case (x, y) if asQ(x).isDefined && asQ(y).isDefined => asQ(x) == asQ(y)
      case (x @ (F(_) | I(_) | Q(_, _)), y @ (F(_) | I(_) | Q(_, _))) => toD(x) == toD(y)
      case (x, y) => x == y

    def compare(op: String, a: V, b: V): Boolean = op match
      case "==" => equal(a, b)
      case "!=" => !equal(a, b)
      case "is" => a == b || (a == NoneV && b == NoneV)
      case "is not" => !(a == b)
      case "in" => b match
        case L(xs, _) => xs.exists(equal(_, a)); case St(s) => s.contains(a); case D(m) => m.contains(a)
        case S(s) => a match { case S(x) => s.contains(x); case _ => false }
        case x => throw Error(s"cannot test membership in ${typeName(x)}")
      case "not in" => !compare("in", a, b)
      case _ =>
        val c = (num(a), num(b)) match
          case (I(x), I(y)) => x.compare(y)
          case (S(x), S(y)) => x.compareTo(y)
          case (x, y) if lib.times.takes(x, y) => lib.times.compare(x, y)
          case (L(x, _), L(y, _)) =>
            val i = x.zip(y).iterator.map((p, q) => if equal(p, q) then 0 else if compare("<", p, q) then -1 else 1).find(_ != 0)
            i.getOrElse(x.length.compare(y.length))
          case (x, y) if asQ(x).isDefined && asQ(y).isDefined =>
            val ((n1, d1), (n2, d2)) = (asQ(x).get, asQ(y).get); (n1 * d2).compare(n2 * d1)
          case (x, y) => toD(x).compare(toD(y))
        op match { case "<" => c < 0; case ">" => c > 0; case "<=" => c <= 0; case ">=" => c >= 0; case _ => throw Error(s"bad comparison $op") }

  /** a result as the text a node's value is read from */
  def show(v: V): String = v match
    case I(i) => i.toString
    case F(f) => float(f)
    case B(b) => if b then "True" else "False"
    case S(s) => s
    case L(xs, t) => (if t then "(" else "[") + xs.map(showIn).mkString(", ") + (if t then (if xs.length == 1 then ",)" else ")") else "]")
    case D(m) => m.map((k, x) => showIn(k) + ": " + showIn(x)).mkString("{", ", ", "}")
    case St(s) => s.map(showIn).mkString("{", ", ", "}")
    case Q(n, d) => if d == 1 then n.toString else s"$n/$d"
    case NoneV => "None"
    case At(d, date) => ProgTime.show(d, date)
    case Took(us) => ProgTime.show(us)
    case _ => "<function>"
  /** as Python writes it: no exponent from 1e-4 to 1e16, else `1e-07`, `2e+16` */
  private def float(f: Double): String =
    if f.isNaN then "nan" else if f.isInfinite then (if f > 0 then "inf" else "-inf")
    else if f == 0 then (if 1 / f < 0 then "-0.0" else "0.0")
    else
      val d = new java.math.BigDecimal(f.toString).stripTrailingZeros
      val e = d.precision - d.scale - 1
      if e >= -4 && e < 16 then { val s = d.toPlainString; if s.contains('.') then s else s + ".0" }
      else
        val digits = d.unscaledValue.abs.toString
        (if f < 0 then "-" else "") + digits.head + (if digits.length > 1 then "." + digits.tail else "") + "e" +
          (if e < 0 then "-" else "+") + (if e.abs < 10 then "0" else "") + e.abs
  private def showIn(v: V): String = v match
    case S(s) => "'" + s + "'"
    case At(d, date) => ProgTime.inner(d, date)
    case Took(us) => ProgTime.inner(us)
    case x => show(x)

  /** the outcome of a program: its value (as text and number if it is one) and what it printed, or why it failed */
  final case class Done(value: V, printed: String)

  /** the source looked at without running it */
  def parse(source: String): Either[String, Unit] =
    try { new Parser(lex(source)).program(); Right(()) } catch
      case Error(msg) => Left(msg)
      case _: IndexOutOfBoundsException | _: NoSuchElementException => Left("the program ends too early (a bracket not closed?)")

  enum Failure:
    case Parse(w: String)
    case Runtime(w: String)
    case Budget(w: String)
    def why: String = this match { case Parse(w) => w; case Runtime(w) => w; case Budget(w) => w }

  /** WHAT A PROGRAM DID: its value, what it printed, its own names at the end in the order they are met in the source,
   * and how often each of its loops went round */
  final case class Trace(value: Option[V], printed: String, names: Vector[(String, V)], passes: Vector[(String, Long)])

  /** a program run to be told of as "run exactly": refused where this machine is known to differ from Python
   * (`doubt`) */
  def trace(source: String, fuel: Long = 3_000_000L, millis: Long = 5_000L): Either[String, Trace] =
    def loops(ss: List[Stmt]): List[Stmt] = ss.flatMap {
      case w @ While(_, b) => w :: loops(b); case f @ For(_, _, b) => f :: loops(b)
      case If(_, a, b) => loops(a) ++ loops(b); case Def(_, _, b) => loops(b); case _ => Nil }
    val main = Map("__name__" -> (S("__main__"): V))
    val m = new Machine(fuel, main, System.nanoTime() + millis * 1_000_000L, watch = true)
    attempt(source)(ast => { val v = m.run(ast); (v, ast) }).left.map(_.why).flatMap { (v, ast) =>
      val all = loops(ast)
      val label = all.map { case For(Name(n), _, _) => s"for $n"; case For(_, _, _) => "for"; case _ => "while" }
      val many = label.groupBy(identity).collect { case (l, ls) if ls.size > 1 => l }.toSet
      def met(n: String) = s"\\b\\Q$n\\E\\b".r.findFirstMatchIn(source).fold(Int.MaxValue)(_.start)
      val held = m.held.toVector.sortBy((n, _) => met(n))
      m.doubt.toLeft(Trace(v, m.printed, held, label.zipWithIndex.map((l, i) =>
        (if many(l) then s"$l (loop ${i + 1})" else l) -> m.passes.getOrDefault(all(i), 0L)).toVector))
    }

  /** the program run within `fuel` steps and `millis` milliseconds: its value, what it printed, the steps it took */
  def execute(source: String, input: Map[String, V], fuel: Long, millis: Long): Either[Failure, (V, String, Long)] =
    val m = new Machine(fuel, input, System.nanoTime() + millis * 1_000_000L)
    attempt(source)(ast => m.run(ast)).flatMap {
      case Some(v) => Right((v, m.printed, m.stepsTaken))
      case None => Left(Failure.Runtime("the program gives no value: put the result in `answer`, or print it"))
    }

  private def attempt[A](source: String)(run: List[Stmt] => A): Either[Failure, A] =
    // a source that ends inside a call or a bracket ran the parser past its tokens (tq7: `answer = sum(`)
    val ast = try new Parser(lex(source)).program() catch
      case Error(msg) => return Left(Failure.Parse(msg))
      case _: IndexOutOfBoundsException | _: NoSuchElementException =>
        return Left(Failure.Parse("the program ends too early (a bracket not closed?)"))
    try Right(run(ast))
    catch
      case Error(msg) if msg.startsWith("out of steps") || msg.startsWith("out of time") => Left(Failure.Budget(msg))
      case Error(msg) => Left(Failure.Runtime(msg))
      case _: StackOverflowError => Left(Failure.Runtime("recursion too deep"))
      case e: ArithmeticException => Left(Failure.Runtime(e.getMessage))
      case _: IndexOutOfBoundsException => Left(Failure.Runtime("index out of range"))
      case _: NoSuchElementException => Left(Failure.Runtime("missing value"))
      case _: OutOfMemoryError => Left(Failure.Runtime("too large"))

  def run(source: String, input: Map[String, V] = Map.empty, fuel: Long = 3_000_000L): Either[String, Done] =
    execute(source, input, fuel, 10_000L).map((v, out, _) => Done(v, out)).left.map(_.why)
