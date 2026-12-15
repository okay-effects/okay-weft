package weft.graph

class LiteralSuite extends munit.FunSuite:
  test("a program that is only `answer = <literal>` is a guess, not a computation") {
    for src <- Seq("answer = \"7\"", "answer = '115.8'", "answer = 8", "  answer = -2.5e3\n", "answer=\"x\"")
    do assert(Written.isLiteral(src), src)
  }
  test("a program that computes is run") {
    for src <- Seq("answer = str(x)", "answer = 7 + 1", "x = 1\nanswer = \"7\"", "answer = str(len([1]))",
      "t = [0] * 11\nfor k in [1]:\n    t[k] = k\nanswer = str(t[1])")
    do assert(!Written.isLiteral(src), src)
  }
