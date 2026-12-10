package weft.graph

class HybridSuite extends munit.FunSuite:
  import Hybrid.*

  test("a number written as words and a number compare equal") {
    assertEquals(canon(Value.Str("The answer is 391 km")), canon(Value.Num(391.0)))
    assertEquals(canon(Value.Num(3.0000001)), canon(Value.Str("3")))
    assertNotEquals(canon(Value.Num(3.1)), canon(Value.Num(3.2)))
  }

  test("words compare as words; a failed route has no vote") {
    assertEquals(canon(Value.Str("Carol.")), canon(Value.Str("carol")))
    assertEquals(canon(Value.Absent), "")
  }

  test("two routes that agree decide; the third breaks a tie; the first route wins a three-way split") {
    assertEquals(decide(List("cot" -> Value.Num(5), "prog" -> Value.Str("5"))).how, "cot+prog")
    assertEquals(decide(List("cot" -> Value.Num(5), "prog" -> Value.Num(6), "plan" -> Value.Num(6))).answer, "6")
    assertEquals(decide(List("cot" -> Value.Num(5), "prog" -> Value.Num(6), "plan" -> Value.Num(7))).answer, "5")
    assertEquals(decide(List("cot" -> Value.Absent, "prog" -> Value.Num(6), "plan" -> Value.Absent)).answer, "6")
    assertEquals(decide(List("cot" -> Value.Absent)).answer, "")
  }

  test("the routes plan passes the engine's own rules") {
    assertEquals(routes().check(Limits(tokens = 100000, minLevels = 1)), Nil)
    assertEquals(routes().levels.head.map(_.id.value).toSet, Set("cot", "prog"))
  }
