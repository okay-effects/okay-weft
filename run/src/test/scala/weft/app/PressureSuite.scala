package weft.app

class PressureSuite extends munit.FunSuite:
  test("the share of the budget: all with memory to spare, none when it is short, a line between"):
    assertEquals(Pressure.shareOf(None), 1.0)
    assertEquals(Pressure.shareOf(Some(80)), 1.0)
    assertEquals(Pressure.shareOf(Some(40)), 1.0)
    assertEquals(Pressure.shareOf(Some(30)), 0.5)
    assertEquals(Pressure.shareOf(Some(20)), 0.0)
    assertEquals(Pressure.shareOf(Some(5)), 0.0)
  test("the system says a percentage on this machine"):
    assume(sys.props("os.name").contains("Mac"))
    assert(Pressure.freePercent.exists(p => p >= 0 && p <= 100))

class PiecesSuite extends munit.FunSuite:
  test("a prompt goes in pieces of at most the chunk, in order, never none"):
    val xs = Vector.range(0, 5000)
    val ps = weft.models.Lm.pieces(xs)
    assertEquals(ps.flatten.toVector, xs)
    assert(ps.forall(_.length <= weft.models.Lm.prefillChunk))
    assertEquals(weft.models.Lm.pieces(Vector(1)).length, 1)

class PressureHintSuite extends munit.FunSuite:
  test("a host's hint lowers the share, never raises it") {
    try
      Pressure.hint = () => Some(0.25)
      assert(Pressure.share(Some(90)) <= 0.25)
      Pressure.hint = () => Some(5.0)
      assertEquals(Pressure.share(Some(90)), 1.0)
      assertEquals(Pressure.share(Some(20)), 0.0)
    finally Pressure.hint = () => None
  }
