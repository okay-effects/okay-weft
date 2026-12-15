package weft.graph

import weft.Constraint

/** THE PROGRAM'S GRAMMAR (SPEC §17.8): the characters of a program a model writes for a `prog` node, one at a time, so
 * that every text it accepts parses by `Prog.parse`. It follows `Prog`'s own lexer and parser instead of inventing a
 * language: tokens exactly as its lexer makes them (maximal munch, Indent/Dedent from a line's indent), then its rules
 * (statement, simpleLine, the expression precedence, atoms, comprehensions).
 *
 * The grammar is a SUBSET of what the parser takes, in the shape a model writes: four spaces per indent, one statement
 * per line (a `;` line too), expressions on one line, single-line strings, no f-strings, and a final newline. What it
 * does not take (a form the subset leaves out) is refused, never misread: anything it accepts, `Prog.parse` accepts.
 *
 * A `Mode` is a state; `next` moves it by one character or says the character is impossible; `done` says the program
 * may end here - a line boundary of a complete program, where it may always go on with another statement too.
 */
object ProgGrammar:
  sealed trait Mode extends GrammarMode:
    def next(c: Char): Option[Mode]
    override def done: Boolean = false

  def start: Mode = Read(List(progLoop), 0, 0, atStart = true, cur = Cur.None)

  /** the grammar of a PROGRAM WRITER: the same, but the text may end only after the program has named `answer` (or
   * printed): a model that wrote `import itertools` and stopped gave a program with no value, again and again */
  def startForWriter: Mode = Read(List(progLoop), 0, 0, atStart = true, cur = Cur.None, seen = false)

  // ---- the tokens `Prog`'s lexer makes
  private enum Tok:
    case Id(s: String)
    case Num(s: String)
    case Str(s: String)
    case Op(s: String)
    case NL
    case Indent
    case Dedent
    case End

  // ---- the parser's continuations: a stack of what may come next, fed one token at a time
  private sealed trait F
  private case class OpT(s: String) extends F
  private case class IdT(s: String) extends F
  private case object NameT extends F
  private case object NumT extends F
  private case object StrT extends F
  private case object NLT extends F
  private case object IndentT extends F
  private case object DedentT extends F
  private case object EndT extends F
  /** looks at the token, does not consume it: the chosen continuation is fed the same token */
  private case class On(f: Tok => Option[List[F]]) extends F
  /** the token matched, consumed by the loop: the body goes on after it */
  private case class Loop(pred: Tok => Boolean, body: () => List[F]) extends F
  /** a block's body at one level: statements until a Dedent (or the End) */
  private case class BlockMore(cont: List[F]) extends F
  private case class IndentBlock(cont: List[F]) extends F
  private case class BlockAfter(cont: List[F]) extends F
  /** every token up to (not including) the NL */
  private case object SkipLine extends F

  /** a token's continuation: one frame, or a list of them */
  private def ok(f: F): Option[List[F]] = Some(List(f))
  private def ok(fs: List[F]): Option[List[F]] = Some(fs)

  /** one token through the stack: the stack after it, or none where the parser would refuse it */
  private def feed(st: List[F], t: Tok): Option[List[F]] = st match
    case Nil => None
    case OpT(s) :: rest => t match
      case Tok.Op(o) if o == s => Some(rest)
      case _ => None
    case IdT(s) :: rest => t match
      case Tok.Id(o) if o == s => Some(rest)
      case _ => None
    case NameT :: rest => t match
      case Tok.Id(_) => Some(rest)
      case _ => None
    case NumT :: rest => t match
      case Tok.Num(_) => Some(rest)
      case _ => None
    case StrT :: rest => t match
      case Tok.Str(_) => Some(rest)
      case _ => None
    case NLT :: rest => t match
      case Tok.NL => Some(rest)
      case _ => None
    case IndentT :: rest => t match
      case Tok.Indent => Some(rest)
      case _ => None
    case DedentT :: rest => t match
      case Tok.Dedent => Some(rest)
      case _ => None
    case EndT :: rest => t match
      case Tok.End => Some(rest)
      case _ => None
    case On(f) :: rest => f(t).flatMap(fs => feed(fs ::: rest, t))
    case Loop(pred, body) :: rest =>
      if pred(t) then Some(body() ::: Loop(pred, body) :: rest)
      else feed(rest, t)
    case BlockMore(cont) :: rest => t match
      case Tok.Dedent => Some(cont ::: rest)
      case Tok.End => Some(cont ::: rest)
      case _ => feed(statement ::: BlockMore(cont) :: rest, t)
    case IndentBlock(cont) :: rest => t match
      case Tok.Indent => Some(BlockMore(cont) :: rest)
      case _ => None
    case BlockAfter(cont) :: rest => t match
      case Tok.NL => Some(IndentBlock(cont) :: rest)
      case _ => feed(simpleLine ::: cont ::: rest, t)
    case SkipLine :: rest => t match
      case Tok.NL | Tok.Op(";") | Tok.End => feed(rest, t)   // the line's end is the statement's (semiLoop) to take
      case _ => Some(SkipLine :: rest)

  // ---- the rules, as `Prog`'s Parser has them
  private lazy val progLoop: F = On {
    case Tok.End => ok(List(EndT))
    case _ => ok(statement ::: List(progLoop))
  }

  private lazy val statement: List[F] = List(On {
    case Tok.Id("if") => ok(List(IdT("if")) ::: expr ::: List(OpT(":"), BlockAfter(ifTail)))
    case Tok.Id("while") => ok(List(IdT("while")) ::: expr ::: List(OpT(":"), BlockAfter(Nil)))
    case Tok.Id("for") =>
      ok(List(IdT("for")) ::: targets ::: List(IdT("in")) ::: exprList ::: List(OpT(":"), BlockAfter(Nil)))
    case Tok.Id("def") => ok(List(IdT("def")) ::: defRest)
    case _ => ok(simpleLine)
  })

  private lazy val ifTail: List[F] = List(On {
    case Tok.Id("elif") => ok(List(IdT("elif")) ::: expr ::: List(OpT(":"), BlockAfter(ifTail)))
    case Tok.Id("else") => ok(List(IdT("else"), OpT(":"), BlockAfter(Nil)))
    case _ => ok(Nil)
  })

  private lazy val defRest: List[F] =
    List(NameT, OpT("(")) ::: defParams ::: List(OpT(")"), returnAnn, OpT(":"), BlockAfter(Nil))

  private lazy val returnAnn: F = On {
    case Tok.Op("->") => ok(OpT("->") :: expr)
    case _ => ok(Nil)
  }

  private lazy val defParams: List[F] = List(On {
    case Tok.Op(")") => ok(Nil)
    case _ => ok(NameT :: defDefault ::: defParamSep)
  })

  private lazy val defDefault: List[F] = List(On {
    case Tok.Op("=") => ok(OpT("=") :: expr)
    case _ => ok(Nil)
  })

  private lazy val defParamSep: List[F] = List(On {
    case Tok.Op(",") => ok(OpT(",") :: defParams)
    case _ => ok(Nil)
  })

  /** `for` targets: an orExpr, then a tuple's items by commas (a trailing comma before `in` is the parser's too) */
  private lazy val targets: List[F] = orExpr ::: List(targetTail)

  private lazy val targetTail: F = On {
    case Tok.Op(",") => ok(List(OpT(","), On {
      case Tok.Id("in") => ok(Nil)
      case _ => ok(orExpr ::: List(targetTail))
    }))
    case _ => ok(Nil)
  }

  private lazy val simpleLine: List[F] = simple ::: List(semiLoop)

  private lazy val semiLoop: F = On {
    case Tok.Op(";") => ok(List(OpT(";"), On {
      case Tok.NL => ok(NLT)
      case _ => ok(simple ::: List(semiLoop))
    }))
    case Tok.NL => ok(NLT)
    // a statement ends at its line (`Prog.parse` would take `a b` for two statements, so prose "parsed": a model that
    // had finished its program went on writing sentences, and the grammar allowed them to the token limit)
    case Tok.End => ok(Nil)
    case _ => None
  }

  private lazy val simple: List[F] = List(On {
    case Tok.Id("return") => ok(List(IdT("return"), On {
      case Tok.NL | Tok.Op(";") => ok(Nil)
      case _ => ok(exprList)
    }))
    case Tok.Id("break") => ok(IdT("break"))
    case Tok.Id("continue") => ok(IdT("continue"))
    case Tok.Id("pass") => ok(IdT("pass"))
    case Tok.Id("import") => ok(List(IdT("import"), SkipLine))
    case Tok.Id("from") => ok(List(IdT("from"), NameT) ::: dotted ::: List(IdT("import")) ::: fromNames)
    case _ => ok(exprList ::: List(afterExprList))
  })

  private lazy val dotted: List[F] = List(On {
    case Tok.Op(".") => ok(List(OpT("."), NameT) ::: dotted)
    case _ => ok(Nil)
  })

  private lazy val fromNames: List[F] = List(On {
    case Tok.Op("*") => ok(OpT("*"))
    case Tok.Op("(") => ok(List(OpT("("), NameT) ::: aliasOpt ::: fromParen)
    case _ => ok(NameT :: aliasOpt ::: List(fromTail))
  })

  private lazy val aliasOpt: List[F] = List(On {
    case Tok.Id("as") => ok(List(IdT("as"), NameT))
    case _ => ok(Nil)
  })

  private lazy val fromTail: F = On {
    case Tok.Op(",") => ok(List(OpT(","), NameT) ::: aliasOpt ::: List(fromTail))
    case _ => ok(Nil)
  }

  private lazy val fromParen: List[F] = List(On {
    case Tok.Op(")") => ok(OpT(")"))
    case Tok.Op(",") => ok(List(OpT(","), On {
      case Tok.Op(")") => ok(OpT(")"))
      case _ => ok(NameT :: aliasOpt ::: fromParen)
    }))
    case _ => None
  })

  private lazy val afterExprList: F = On {
    case Tok.Op(op) if op.length >= 2 && op.endsWith("=") && !Set("==", "!=", "<=", ">=").contains(op) =>
      ok(OpT(op) :: exprList)
    case Tok.Op("=") => ok(assignRest)
    case _ => ok(Nil)
  }

  private lazy val assignRest: List[F] = List(OpT("=")) ::: assignValue

  private lazy val assignValue: List[F] = exprList ::: List(On {
    case Tok.Op("=") => ok(OpT("=") :: assignValue)
    case _ => ok(Nil)
  })

  private lazy val exprList: List[F] = List(On {
    case Tok.Op("*") => ok(OpT("*") :: expr ::: List(exprListTail))
    case _ => ok(expr ::: List(exprListTail))
  })

  private lazy val exprListTail: F = On {
    case Tok.Op(",") => ok(List(OpT(","), On {
      case Tok.NL | Tok.Op("=") | Tok.Op(")") | Tok.Op("]") | Tok.End => ok(Nil)
      case _ => ok(expr ::: List(exprListTail))
    }))
    case _ => ok(Nil)
  }

  private lazy val expr: List[F] = List(On {
    case Tok.Id("lambda") => ok(List(IdT("lambda"), lambdaParams))
    case _ => ok(orTest ::: List(exprTail))
  })

  private lazy val exprTail: F = On {
    case Tok.Id("if") => ok(List(IdT("if")) ::: orTest ::: List(IdT("else")) ::: expr)
    case _ => ok(Nil)
  }

  private lazy val lambdaParams: F = On {
    case Tok.Op(":") => ok(OpT(":") :: expr)
    case _ => ok(List(NameT, On {
      case Tok.Op(":") => ok(OpT(":") :: expr)
      case _ => ok(List(OpT(","), lambdaParams))
    }))
  }

  private lazy val orTest: List[F] = andTest ::: List(orLoop)

  /** the parser's `orExpr`: a bit-or expression, the shape of a `for` target */
  private lazy val orExpr: List[F] = bitOr

  private lazy val andTest: List[F] = notTest ::: List(andLoop)

  private lazy val orLoop: F = Loop(t => t == Tok.Id("or"), () => andTest)
  private lazy val andLoop: F = Loop(t => t == Tok.Id("and"), () => notTest)

  private lazy val notTest: List[F] = List(On {
    case Tok.Id("not") => ok(IdT("not") :: notTest)
    case _ => ok(comparison)
  })

  private lazy val comparison: List[F] = bitOr ::: List(cmpLoop)

  private val cmpOps = Set("==", "!=", "<", ">", "<=", ">=")

  private lazy val cmpLoop: F = On {
    case Tok.Op(o) if cmpOps(o) => ok(List(OpT(o)) ::: bitOr ::: List(cmpLoop))
    case Tok.Id("in") => ok(List(IdT("in")) ::: bitOr ::: List(cmpLoop))
    case Tok.Id("not") => ok(List(IdT("not"), IdT("in")) ::: bitOr ::: List(cmpLoop))
    case Tok.Id("is") => ok(List(IdT("is"), On {
      case Tok.Id("not") => ok(List(IdT("not")) ::: bitOr ::: List(cmpLoop))
      case _ => ok(bitOr ::: List(cmpLoop))
    }))
    case _ => ok(Nil)
  }

  private def binLoop(ops: Set[String], next: => List[F]): F =
    Loop(t => t match { case Tok.Op(o) => ops(o); case _ => false }, () => next)

  private lazy val bitOr: List[F] = bitXor ::: List(bitOrLoop)
  private lazy val bitXor: List[F] = bitAnd ::: List(bitXorLoop)
  private lazy val bitAnd: List[F] = shift ::: List(bitAndLoop)
  private lazy val shift: List[F] = arith ::: List(shiftLoop)
  private lazy val arith: List[F] = term ::: List(arithLoop)
  private lazy val term: List[F] = factor ::: List(termLoop)

  private lazy val bitOrLoop: F = binLoop(Set("|"), bitXor)
  private lazy val bitXorLoop: F = binLoop(Set("^"), bitAnd)
  private lazy val bitAndLoop: F = binLoop(Set("&"), shift)
  private lazy val shiftLoop: F = binLoop(Set("<<", ">>"), arith)
  private lazy val arithLoop: F = binLoop(Set("+", "-"), term)
  private lazy val termLoop: F = binLoop(Set("*", "/", "//", "%"), factor)

  private lazy val factor: List[F] = List(On {
    case Tok.Op("-") => ok(OpT("-") :: factor)
    case Tok.Op("+") => ok(OpT("+") :: factor)
    case Tok.Op("~") => ok(OpT("~") :: factor)
    case _ => ok(power)
  })

  private lazy val power: List[F] = postfix ::: List(powerTail)

  private lazy val powerTail: F = On {
    case Tok.Op("**") => ok(OpT("**") :: factor)
    case _ => ok(Nil)
  }

  private lazy val postfix: List[F] = atom ::: List(postfixLoop)

  private lazy val postfixLoop: F = On {
    case Tok.Op("(") => ok(List(OpT("(")) ::: args ::: List(postfixLoop))
    case Tok.Op(".") => ok(List(OpT("."), NameT, postfixLoop))
    case Tok.Op("[") => ok(List(OpT("[")) ::: subscript ::: List(postfixLoop))
    case _ => ok(Nil)
  }

  /** what continues an expression after its first atom was read (the kwarg of a call is decided there) */
  private lazy val exprAfterAtom: List[F] = List(postfixLoop, powerTail, termLoop, arithLoop, shiftLoop,
    bitAndLoop, bitXorLoop, bitOrLoop, cmpLoop, andLoop, orLoop, exprTail)

  private lazy val args: List[F] = List(argsLoop)

  private lazy val argsLoop: F = On {
    case Tok.Op(")") => ok(OpT(")"))
    case _ => ok(argItem ::: List(argSep))
  }

  private lazy val argSep: F = On {
    case Tok.Op(")") => ok(OpT(")"))
    case Tok.Op(",") => ok(List(OpT(","), argsLoop))
    case _ => None
  }

  private lazy val argItem: List[F] = List(On {
    case Tok.Op("*") => ok(OpT("*") :: expr ::: List(compTail))
    case Tok.Id(n) if !keywords(n) => ok(IdT(n) :: List(On {
      case Tok.Op("=") => ok(OpT("=") :: expr)
      case _ => ok(exprAfterAtom ::: List(compTail))
    }))
    case _ => ok(expr ::: List(compTail))
  })

  private lazy val compTail: F = On {
    case Tok.Id("for") => ok(IdT("for") :: compGens)
    case _ => ok(Nil)
  }

  /** a comprehension's generators: `for` targets `in` an orTest, conditions, again */
  private lazy val compGens: List[F] = targets ::: List(IdT("in")) ::: orTest ::: List(compMore)

  private lazy val compMore: F = On {
    case Tok.Id("if") => ok(List(IdT("if")) ::: orTest ::: List(compMore))
    case Tok.Id("for") => ok(IdT("for") :: compGens)
    case _ => ok(Nil)
  }

  private lazy val subscript: List[F] = List(On {
    case Tok.Op(":") => ok(List(OpT(":"), subPart) ::: sliceTail)
    case Tok.Op("]") => None
    case _ => ok(expr ::: List(subAfter))
  })

  private lazy val subPart: F = On {
    case Tok.Op(":") | Tok.Op("]") => ok(Nil)
    case _ => ok(expr)
  }

  private lazy val subAfter: F = On {
    case Tok.Op(":") => ok(List(OpT(":"), subPart) ::: sliceTail)
    case Tok.Op(",") => ok(List(OpT(","), indexMore))
    case _ => ok(OpT("]"))
  }

  private lazy val sliceTail: List[F] = List(On {
    case Tok.Op(":") => ok(List(OpT(":"), subPart, OpT("]")))
    case _ => ok(OpT("]"))
  })

  private lazy val indexMore: F = On {
    case Tok.Op("]") => ok(OpT("]"))
    case _ => ok(expr ::: List(On {
      case Tok.Op(",") => ok(List(OpT(","), indexMore))
      case _ => ok(OpT("]"))
    }))
  }

  private lazy val atom: List[F] = List(On {
    case Tok.Num(_) => ok(NumT)
    case Tok.Str(_) => ok(StrT)
    case Tok.Id(_) => ok(NameT)
    case Tok.Op("(") => ok(List(OpT("("), parenRest))
    case Tok.Op("[") => ok(List(OpT("["), bracketRest))
    case Tok.Op("{") => ok(List(OpT("{"), braceRest))
    case _ => None
  })

  /** the item of a list or tuple: a starred expression, or one */
  private lazy val item: F = On {
    case Tok.Op("*") => ok(OpT("*") :: expr)
    case _ => ok(expr)
  }

  private lazy val parenRest: F = On {
    case Tok.Op(")") => ok(OpT(")"))
    case _ => ok(List(item, parenAfter))
  }

  private lazy val parenAfter: F = On {
    case Tok.Id("for") => ok(List(IdT("for")) ::: compGens ::: List(OpT(")")))
    case Tok.Op(",") => ok(List(OpT(","), tupleMore))
    case _ => ok(OpT(")"))
  }

  private lazy val tupleMore: F = On {
    case Tok.Op(")") => ok(OpT(")"))
    case _ => ok(expr ::: List(tupleSep))
  }

  private lazy val tupleSep: F = On {
    case Tok.Op(",") => ok(List(OpT(","), tupleMore))
    case _ => ok(OpT(")"))
  }

  private lazy val bracketRest: F = On {
    case Tok.Op("]") => ok(OpT("]"))
    case _ => ok(List(item, bracketAfter))
  }

  private lazy val bracketAfter: F = On {
    case Tok.Id("for") => ok(List(IdT("for")) ::: compGens ::: List(OpT("]")))
    case Tok.Op(",") => ok(List(OpT(","), listMore))
    case _ => ok(OpT("]"))
  }

  private lazy val listMore: F = On {
    case Tok.Op("]") => ok(OpT("]"))
    case _ => ok(List(item, On {
      case Tok.Op(",") => ok(List(OpT(","), listMore))
      case _ => ok(OpT("]"))
    }))
  }

  private lazy val braceRest: F = On {
    case Tok.Op("}") => ok(OpT("}"))
    case _ => ok(expr ::: List(afterBraceKey))
  }

  private lazy val afterBraceKey: F = On {
    case Tok.Op(":") => ok(List(OpT(":")) ::: expr ::: List(afterBraceValue))
    case Tok.Id("for") => ok(List(IdT("for")) ::: compGens ::: List(OpT("}")))
    case Tok.Op(",") => ok(List(OpT(","), setMore))
    case _ => ok(OpT("}"))
  }

  private lazy val afterBraceValue: F = On {
    case Tok.Id("for") => ok(List(IdT("for")) ::: compGens ::: List(OpT("}")))
    case Tok.Op(",") => ok(List(OpT(","), dictMore))
    case _ => ok(OpT("}"))
  }

  private lazy val dictMore: F = On {
    case Tok.Op("}") => ok(OpT("}"))
    case _ => ok(expr ::: List(OpT(":")) ::: expr ::: List(On {
      case Tok.Op(",") => ok(List(OpT(","), dictMore))
      case _ => ok(OpT("}"))
    }))
  }

  private lazy val setMore: F = On {
    case Tok.Op("}") => ok(OpT("}"))
    case _ => ok(expr ::: List(On {
      case Tok.Op(",") => ok(List(OpT(","), setMore))
      case _ => ok(OpT("}"))
    }))
  }

  // ---- the words and operators the parser knows, for the lexer's choices
  private val keywords = Set("if", "elif", "else", "while", "for", "in", "def", "return", "break", "continue",
    "pass", "and", "or", "not", "is", "lambda", "import", "from", "as", "True", "False", "None")
  private val ops3 = Set("**=", "//=", ">>=", "<<=")
  private val ops2 = Set("==", "!=", "<=", ">=", "**", "//", "<<", ">>", "+=", "-=", "*=", "/=", "%=", "&=", "|=",
    "^=", "->")
  private val opChars = "+-*/%<>=!&|^~()[]{},:.;@"
  private val allOps: Set[String] = ops2 ++ ops3 ++ opChars.map(_.toString)

  // ---- numbers: only forms `Prog`'s atom reads as a number, and only where its scanner would end them there
  private def consumes(buf: String, c: Char): Boolean =
    c.isLetterOrDigit || c == '.' || c == '_' ||
      ((c == '-' || c == '+') && buf.nonEmpty && (buf.last == 'e' || buf.last == 'E') && !buf.startsWith("0x"))

  private def numValid(s: String): Boolean =
    s.matches("([0-9]+(\\.[0-9]*)?|\\.[0-9]+)([eE][+-]?[0-9]+)?")

  /** `s` is the beginning of some valid number */
  private def numPrefixOk(s: String): Boolean =
    List("", "0", "e0", "e+0", "e-0").exists(sfx => numValid(s + sfx))

  // ---- the lexer: what a line is reading now, with the parser's stack
  private enum Cur:
    case None
    case Id(buf: String, exact: Set[String], generic: Boolean)
    case Num(buf: String)
    case Op(buf: String, viable: Set[String])
    case Str(q: Char, buf: String, esc: Boolean)
    case Dot
    case Comment

  private final case class Read(st: List[F], level: Int, spaces: Int, atStart: Boolean, cur: Cur,
      seen: Boolean = true, afterAnswer: Boolean = false) extends Mode:
    def next(c: Char): Option[Mode] =
      if c == '\r' then Some(this)
      else if atStart then lineStart(c)
      else if c == '\n' then endLine
      else advance(c)

    /** the program may end here: a line boundary, the stack closed by the dedents of every open block and the End */
    override def done: Boolean =
      // the last line needs no newline: a model ends right after `answer = x` (a stop is not allowed there, it wrote
      // the newline and a next statement instead, to the token limit)
      if !atStart then endLine.exists(_.done)
      else seen && (cur == Cur.None || cur == Cur.Comment) && {
        val end = (0 until level).foldLeft(Option(st))((s, _) => s.flatMap(feed(_, Tok.Dedent)))
        end.flatMap(s => feed(s, Tok.End)).contains(Nil)
      }

    private def lineStart(c: Char): Option[Mode] = cur match
      case Cur.Comment => if c == '\n' then Some(copy(cur = Cur.None, spaces = 0)) else Some(this)
      case _ =>
        if c == ' ' then
          if spaces < 4 * (level + 1) then Some(copy(spaces = spaces + 1)) else None
        else if c == '\n' then Some(copy(spaces = 0))  // a blank line: the lexer skips it
        else if c == '#' then None   // no comments: free text the grammar cannot bound (a model rambled in one to the limit)
        else if spaces % 4 != 0 then None
        else
          val t = spaces / 4
          if t == level then open(c, st, level)
          else if t == level + 1 then feed(st, Tok.Indent).flatMap(s => open(c, s, level + 1))
          else if t < level then
            (t until level).foldLeft(Option(st))((s, _) => s.flatMap(feed(_, Tok.Dedent)))
              .flatMap(s => open(c, s, t))
          else None

    private def open(c: Char, st2: List[F], lvl: Int): Option[Mode] =
      lexStart(c, st2).map(k => Read(st2, lvl, 0, atStart = false, k, seen))

    private def advance(c: Char): Option[Mode] = cur match
      case Cur.Comment => Some(this)
      case Cur.None =>
        if c == ' ' || c == '\t' then Some(this)
        else lexStart(c, st).map(k => copy(cur = k))
      case Cur.Id(buf, exact, generic) =>
        if c.isLetterOrDigit || c == '_' then
          val b = buf + c
          val still = exact.filter(_.startsWith(b))
          if still.nonEmpty || generic then Some(copy(cur = Cur.Id(b, still, generic))) else None
        else if (buf == "f" || buf == "F") && (c == '"' || c == '\'') then None  // an f-string: not here
        else emit(Tok.Id(buf), c)
      case Cur.Num(buf) =>
        if consumes(buf, c) then
          if numPrefixOk(buf + c) then Some(copy(cur = Cur.Num(buf + c))) else None
        else if numValid(buf) then emit(Tok.Num(buf), c)
        else None
      case Cur.Op(buf, viable) =>
        val b = buf + c
        val still = viable.filter(_.startsWith(b))
        if still.nonEmpty then Some(copy(cur = Cur.Op(b, still)))
        else if allOps.exists(_.startsWith(b)) then None  // the lexer would go on to an op we cannot take
        else emit(Tok.Op(buf), c)
      case Cur.Str(q, buf, esc) =>
        if esc then Some(copy(cur = Cur.Str(q, buf, false)))
        else if c == '\\' then Some(copy(cur = Cur.Str(q, buf, true)))
        else if c == q then put(Tok.Str(buf))
        else Some(copy(cur = Cur.Str(q, buf, false)))
      case Cur.Dot =>
        if c >= '0' && c <= '9' then
          if feed(st, Tok.Num("0")).isDefined then Some(copy(cur = Cur.Num("." + c))) else None
        else emit(Tok.Op("."), c)

    private def put(t: Tok): Option[Mode] = feed(st, t).map(s => copy(st = s, cur = Cur.None))

    /** the token is over: the parser takes it, and `c` starts the next one */
    private def emit(t: Tok, c: Char): Option[Mode] =
      feed(st, t).flatMap(s => Read(s, level, spaces, atStart, Cur.None, seen || t == Tok.Id("print") || (afterAnswer && t == Tok.Op("=")),
        afterAnswer = t == Tok.Id("answer")).advance(c))

    private def endLine: Option[Mode] =
      val flushed: Option[List[Tok]] = cur match
        case Cur.None | Cur.Comment => Some(Nil)
        case Cur.Id(buf, _, _) => Some(List(Tok.Id(buf)))
        case Cur.Num(buf) => if numValid(buf) then Some(List(Tok.Num(buf))) else None
        case Cur.Op(buf, _) => Some(List(Tok.Op(buf)))
        case Cur.Dot => Some(List(Tok.Op(".")))
        case Cur.Str(_, _, _) => None  // an unterminated string: the lexer would refuse the line
      flushed.flatMap(ts =>
        ts.foldLeft(Option(st))((s, t) => s.flatMap(feed(_, t)))
          .flatMap(s => feed(s, Tok.NL))
          .map(s => Read(s, level, 0, atStart = true, Cur.None, seen || ts.contains(Tok.Id("print")))))

  /** the first token of a text at the stack: only a kind some accepted token starts with, so no token is begun that
   * cannot be finished (`done` of a mode is never a dead end) */
  private def lexStart(c: Char, st: List[F]): Option[Cur] =
    if c.isLetter || c == '_' then
      val exact = keywords.filter(k => feed(st, Tok.Id(k)).isDefined)
      val generic = feed(st, Tok.Id("zz")).isDefined
      if generic || exact.exists(_.startsWith(c.toString)) then Some(Cur.Id(c.toString, exact, generic)) else None
    else if c >= '0' && c <= '9' then
      if feed(st, Tok.Num("0")).isDefined then Some(Cur.Num(c.toString)) else None
    else if c == '.' then
      if feed(st, Tok.Op(".")).isDefined || feed(st, Tok.Num("0")).isDefined then Some(Cur.Dot) else None
    else if c == '"' || c == '\'' then
      if feed(st, Tok.Str("")).isDefined then Some(Cur.Str(c, "", false)) else None
    else if c == '#' then None
    else
      val ops = allOps.filter(o => feed(st, Tok.Op(o)).isDefined)
      val from = ops.filter(_.startsWith(c.toString))
      if from.nonEmpty then Some(Cur.Op(c.toString, from)) else None

/** The constraint of a program's decoding: like `PlanConstraint`, but a stop token is allowed at every line boundary
 * where the program is complete, and the program may go on there too (another statement). */
final class ProgConstraint(text: Int => String, stops: Set[Int]) extends Constraint:
  private var mode: ProgGrammar.Mode = ProgGrammar.startForWriter
  /** `text` is the caller's to make cheap (the backend decodes each token once): no table of strings a constraint */
  private def chars(t: Int): String = try text(t) catch case _: Exception => ""

  /** the mode after a token's characters, or none */
  private def through(t: Int): Option[ProgGrammar.Mode] =
    val s = chars(t)
    if s.isEmpty then None
    else s.foldLeft(Option(mode))((m, c) => m.flatMap(_.next(c)))

  def allows(t: Int): Boolean = if stops.contains(t) then mode.done else through(t).isDefined
  def commit(t: Int): Unit = if !stops.contains(t) then through(t).foreach(m => mode = m)
  def complete: Boolean = mode.done
