package weft.graph

class AroundSuite extends munit.FunSuite:
  test("a match with what stands beside it; replaced where it matched"):
    val digits = Around("\\d+".r, c => !c.isLetter, _ != '%')
    assertEquals(digits.all("a1 22 33% 4").map(_._1.matched), Vector("22", "4"))
    assertEquals(digits.replace("22 33% 4!", "n"), "n 33% n!")
    assert(Around.word("total").in("the total?") && !Around.word("total").in("subtotal_total"))
