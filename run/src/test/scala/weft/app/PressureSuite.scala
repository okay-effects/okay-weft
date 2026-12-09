package weft.app

class PressureSuite extends munit.FunSuite:
  test("the share of the budget: all with memory to spare, none when it is short, a line between"):
    assertEquals(Pressure.share(None), 1.0)
    assertEquals(Pressure.share(Some(80)), 1.0)
    assertEquals(Pressure.share(Some(40)), 1.0)
    assertEquals(Pressure.share(Some(30)), 0.5)
    assertEquals(Pressure.share(Some(20)), 0.0)
    assertEquals(Pressure.share(Some(5)), 0.0)
  test("the system says a percentage on this machine"):
    assume(sys.props("os.name").contains("Mac"))
    assert(Pressure.freePercent.exists(p => p >= 0 && p <= 100))
