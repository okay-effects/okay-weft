package weft.graph.loop

/** A PROGRAM THE TASK STATES: the model is the program in Weft's exact Python subset, one line an item; the solver
 * runs it */
class ProgramSuite extends munit.FunSuite:
  private val ask = Ask("what it prints", AskKind.Typed(Ty.Int))
  private def answer(p: Program, prose: String): Either[String, Val] =
    val issues = Validate.check(p, prose)
    if issues.nonEmpty then Left(issues.mkString("; ")) else Solve(p).map(_.answer)
  private def lines(s: String) = s.split("\n").toList

  test("a trace: the program's answer is what it prints"):
    val prose = "A program: x = 64; repeat 22 times: if x is even then x = x / 2 (integer) else x = x * 5 + 1; " +
      "then print x. What does it print?"
    val py = "x = 64\nfor _ in range(22):\n    if x % 2 == 0:\n        x = x // 2\n    else:\n        x = x * 5 + 1\nanswer = x"
    assertEquals(answer(Program(lines(py), ask), prose), Right(Val.int(3)))

  test("a loop count: a counter of the statement's runs; numbers in comments are not the model's"):
    val prose = "How many times is the statement count += 1 executed in: for i in 0 until 25: for j in i until 25: " +
      "if (i + j) % 3 == 1: count += 1 ?"
    val py = "count = 0  # 24 inclusive\nfor i in range(0, 25):\n    for j in range(i, 25):  # j up to 24\n" +
      "        if (i + j) % 3 == 1:\n            count += 1\nanswer = count  # '#' in a comment"
    assertEquals(answer(Program(lines(py), Ask("how many times", AskKind.Typed(Ty.Int))), prose), Right(Val.int(108)))

  test("a program that holds the answer, never sets it (or only in a comment), or does not parse is refuted"):
    val prose = "How many times is count += 1 executed in: for i in 0 until 16: count += 1 ?"
    assert(answer(Program(List("answer = 16"), ask), prose).isRight)   // 16 is the prose's: the check is by numbers
    assert(answer(Program(List("answer = 45"), ask), prose).left.exists(_.contains("45")))
    assert(answer(Program(List("count = 16  # answer = count"), ask), prose).left.exists(_.contains("never sets")))
    assert(answer(Program(List("answer = (16"), ask), prose).left.exists(_.contains("does not parse")))
    assertEquals(Program.uncomment("""s = "a # b"  # c"""), """s = "a # b"""")

  test("the class is one of the model's: JSON round trip and its grammar"):
    val p = Program(List("x = 16", "answer = x"), ask)
    val text = ModelJson.encode(p).render
    assertEquals(ModelJson.decode(text).map(_.toString), Right(p.toString))
    assert(G.matches(G.of(Problem.typed.ty), text), text)
