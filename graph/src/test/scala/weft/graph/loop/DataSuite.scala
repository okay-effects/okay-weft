package weft.graph.loop

import okay.calc.{Dim, Rational}
import Val.*

class DataSuite extends munit.FunSuite:
  private def ok(ty: Ty, text: String) = Ty.read(ty, text).fold(e => fail(e), identity)

  test("atomic types read their physical forms into logical values and show them back"):
    assertEquals(ok(Ty.Frac, "9/16"), VFrac(Rational(9, 16)))
    assertEquals(ok(Ty.Frac, "0.5625"), VFrac(Rational(9, 16)))          // a decimal is a fraction too
    assertEquals(ok(Ty.Pct, "2%"), VPct(Rational(1, 50)))
    assertEquals(ok(Ty.Pct, "2%").show, "2%")
    assertEquals(ok(Ty.Ip, "10.253.49.106").show, "10.253.49.106")
    assertEquals(ok(Ty.Cidr, "192.168.4.0/22"), VCidr(Ip4.parse("192.168.4.0").get, 22))
    assertEquals(ok(Ty.Date, "2026-12-18").show, "2026-12-18")
    assertEquals(ok(Ty.Date, "18.12.2026").show, "2026-12-18")           // another physical form, one logical value
    assertEquals(ok(Ty.Int, "-7"), VInt(BigInt(-7)))
    assertEquals(ok(Ty.Bool, "yes"), VBool(true))

  test("a text that is not the type is refused in words"):
    assert(Ty.read(Ty.Ip, "10.256.1.1").isLeft)
    assert(Ty.read(Ty.Ip, "10.1.1").isLeft)
    assert(Ty.read(Ty.Cidr, "10.0.0.0/33").isLeft)
    assert(Ty.read(Ty.Frac, "1/0").isLeft)
    assert(Ty.read(Ty.Pct, "2").isLeft)
    assert(Ty.read(Ty.Date, "2026-13-40").isLeft)
    assert(Ty.read(Ty.Int, "2.5").isLeft)
    assert(Ty.read(Ty.Qty(Some(Dim.mass)), "3 m").left.exists(_.contains("dimension")))

  test("a quantity keeps its dimension; numbers of different types agree by value"):
    assertEquals(ok(Ty.Qty(Some(Dim.mass)), "2 g").number.map(_.toBigDecimal.toDouble), Some(0.002))
    assert(agree(VFrac(Rational(1, 2)), VDec(Rational.parse("0.5").get)))
    assert(agree(VPct(Rational(1, 50)), VFrac(Rational(1, 50))))
    assert(agree(VDec(Rational.parse("10.1").get), VDec(Rational.parse("10").get), relTol = 0.02))
    assert(!agree(VDec(Rational.parse("12").get), VDec(Rational.parse("10").get), relTol = 0.02))
    assert(!agree(VText("a"), VText("b")))

  test("composite types hold atomic ones; a value tells its type"):
    val v = VRec(List("subnet" -> ok(Ty.Cidr, "10.0.0.0/8"), "hosts" -> VInt(BigInt(5)), "names" -> names(List("a", "b"))))
    assertEquals(v.show, "{subnet=10.0.0.0/8, hosts=5, names=a, b}")
    assertEquals(Val.tyOf(VInt(BigInt(5))), Ty.Int)
    assertEquals(Val.tyOf(v), Ty.Record(List("subnet" -> Ty.Cidr, "hosts" -> Ty.Int, "names" -> Ty.Many(Ty.Text))))
    assert(Ty.Many(Ty.Ip).atomic == false && Ty.Pct.atomic)
