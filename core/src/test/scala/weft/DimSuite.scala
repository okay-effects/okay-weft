package weft

class DimSuite extends munit.FunSuite:
  val S = Dim.named("S")
  val H = Dim.named("H")
  val D = Dim.named("D")

  test("a dimension is a polynomial: equality is of normal forms"):
    assertEquals(H * D, D * H)
    assertEquals(Dim.lit(2) * (S + 1), S * 2 + 2)
    assertNotEquals(S + 1, S)
    assertEquals((S + 1) * (S + 1), S * S + S * 2 + 1)

  test("names bound to numbers give the number"):
    assertEquals((H * D + 1).bind(Map("H" -> 8L, "D" -> 64L)).value, Some(513L))
    assertEquals((H * D).bind(Map("H" -> 8L)).value, None)

  test("a shape is concrete when no name is left"):
    assertEquals(Shape(2, 3).concrete, Some(List(2L, 3L)))
    assertEquals(Shape(S, 3).concrete, None)
    assertEquals(Shape(S, 3).bind(Map("S" -> 5L)).concrete, Some(List(5L, 3L)))
