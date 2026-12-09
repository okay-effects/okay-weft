package weft.graph

/** EXACT ARITHMETIC AS A TOOL: a node with `how = Tool("calc")` is an expression, computed, not asked of a model. Numbers,
 * + - * / ^, parentheses, `sqrt ln exp abs min max`, and `$id` for the value of an earlier node. */
object Calc:
  def eval(expr: String, vars: Map[String, Double]): Either[String, Double] =
    try
      val p = new Parser(expr, vars); val v = p.expr(); p.end(); Right(v)
    catch case e: IllegalArgumentException => Left(e.getMessage)

  private final class Parser(s: String, vars: Map[String, Double]):
    private var i = 0
    private def ws(): Unit = while i < s.length && s(i).isWhitespace do i += 1
    private def peek: Char = { ws(); if i < s.length then s(i) else '\u0000' }
    private def fail(m: String) = throw new IllegalArgumentException(s"$m at $i in `$s`")
    def end(): Unit = if peek != '\u0000' then fail("unexpected " + s(i))
    def expr(): Double =
      var v = term()
      while peek == '+' || peek == '-' do { val op = s(i); i += 1; val r = term(); v = if op == '+' then v + r else v - r }
      v
    private def term(): Double =
      var v = power()
      while peek == '*' || peek == '/' do { val op = s(i); i += 1; val r = power(); v = if op == '*' then v * r else v / r }
      v
    private def power(): Double =
      val b = unary()
      if peek == '^' then { i += 1; math.pow(b, power()) } else b
    private def unary(): Double =
      if peek == '-' then { i += 1; -unary() } else if peek == '+' then { i += 1; unary() } else atom()
    private def atom(): Double =
      val c = peek
      if c == '(' then { i += 1; val v = expr(); if peek != ')' then fail("expected )"); i += 1; v }
      else if c == '$' then
        i += 1; val st = i
        while i < s.length && (s(i).isLetterOrDigit || s(i) == '_') do i += 1
        val name = s.substring(st, i); vars.getOrElse(name, fail(s"no value for $$$name"))
      else if c.isDigit || c == '.' then
        val st = i
        while i < s.length && (s(i).isDigit || s(i) == '.') do i += 1
        if i < s.length && (s(i) == 'e' || s(i) == 'E') && i + 1 < s.length && (s(i + 1).isDigit || s(i + 1) == '-') then
          i += 2; while i < s.length && s(i).isDigit do i += 1
        s.substring(st, i).toDouble
      else if c.isLetter then
        val st = i
        while i < s.length && s(i).isLetter do i += 1
        val f = s.substring(st, i)
        if peek != '(' then fail(s"expected ( after $f")
        i += 1
        val args = scala.collection.mutable.ListBuffer(expr())
        while peek == ',' do { i += 1; args += expr() }
        if peek != ')' then fail("expected )"); i += 1
        (f, args.toList) match
          case ("sqrt", List(x)) => math.sqrt(x)
          case ("ln", List(x)) => math.log(x)
          case ("exp", List(x)) => math.exp(x)
          case ("abs", List(x)) => math.abs(x)
          case ("min", List(a, b)) => math.min(a, b)
          case ("max", List(a, b)) => math.max(a, b)
          case _ => fail(s"unknown function $f/${args.size}")
      else fail("a number, `$id`, `(` or a function was expected")
