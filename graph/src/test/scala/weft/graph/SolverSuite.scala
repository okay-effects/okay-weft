package weft.graph

class SolverSuite extends munit.FunSuite:
  import Solver.*

  test("the controller's reply is read as an action, in prose or in a fence") {
    assert(action("""{"do":"think","goal":"what is 2+2"}""").isRight)
    assert(action("Sure.\n```json\n{\"do\":\"compute\",\"goal\":\"count\"}\n```").isRight)
    assert(action("""{"do":"answer","value":4}""").isRight)
  }

  test("a reply that is no action says why") {
    assert(action("I think it is 4").isLeft)
    assert(action("""{"do":"fly"}""").isLeft)
    assert(action("{not json}").isLeft)
  }

  test("the notes are short lines, one a step") {
    val ns = Vector(Note(1, "think", "q" * 400, Value.Num(8), "by a formula"), Note(2, "verify", "q", Value.Str("8"), "agrees"))
    val s = notes(ns)
    assertEquals(s.linesIterator.size, 2)
    assert(s.length < 500, s.length)
    assertEquals(notes(Vector.empty), "(none yet)")
  }

  test("with no answer chosen the value most programs agreed on is the answer, not the last words") {
    val ns = Vector(Note(1, "compute", "g", Value.Num(276), "2 of 3", 2), Note(2, "compute", "g", Value.Num(9), "1 of 3", 1),
      Note(3, "verify", "q", Value.Str("I need to count sequences"), "DIFFERS"))
    assertEquals(Hybrid.canon(Value.Str(fallback(ns))), "276")
    assertEquals(Hybrid.canon(Value.Str(fallback(Vector(Note(1, "think", "q", Value.Num(5), ""))))), "5")
  }

  test("a reasoning's rounding of a computed number is that number; a different number stays") {
    val ns = Vector(Note(1, "compute", "g", Value.Num(15.517241379310345), "", 1))
    assertEquals(Solver.unrounded(Value.Str("16"), ns), Value.Num(15.517241379310345))
    assertEquals(Solver.unrounded(Value.Str("15.5"), ns), Value.Num(15.517241379310345))
    assertEquals(Solver.unrounded(Value.Str("20"), ns), Value.Str("20"))
    assertEquals(Solver.unrounded(Value.Str("16"), Vector.empty), Value.Str("16"))
  }

  test("a rounding the problem allows is hidden from the program writer") {
    assertEquals(RemoteExec.unallowed("What current flows, in mA? Answer with the number, 2 significant digits are enough."),
      "What current flows, in mA? Answer with the number.")
    assertEquals(RemoteExec.unallowed("Answer with the number (2% tolerance)."), "Answer with the number (2% tolerance).")
  }

  test("a tie of witnesses goes to the earliest compute; a value two computes both wrote beats a single one") {
    val tie = Vector(Note(1, "compute", "g", Value.Num(3950), "1 of 3", 1), Note(2, "compute", "g", Value.Num(100), "1 of 3", 1))
    assertEquals(Hybrid.canon(Value.Str(fallback(tie))), "3950")
    val twice = Vector(Note(1, "compute", "g", Value.Num(7), "1 of 3", 1), Note(2, "compute", "g", Value.Num(9), "1 of 3", 1),
      Note(3, "compute", "g", Value.Num(9), "1 of 3", 1))
    assertEquals(Hybrid.canon(Value.Str(fallback(twice))), "9")
  }
