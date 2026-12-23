package weft.graph.loop

class PlainSuite extends munit.FunSuite:
  test("figures as people write them"):
    def is(a: String, b: String) = assertEquals(Plain.figures(a), b)
    is("Положил 200 000 под 14% на 3 года", "Положил 200000 под 14% на 3 года")
    is("Станок стоит 900 тыс., приносит 1,5 млн в год", "Станок стоит 900000, приносит 1500000 в год")
    is("a 10k loan and 2 million people", "a 10000 loan and 2000000 people")
    is("1\u00a0250\u00a0000 USD", "1250000 USD")

  test("what is not one number stays as written"):
    List("Insert keys 5 120 300 into the table", "It is 5 km away", "f(1,2) and [3,4,5]", "points (1,5) and (2,7)",
      "числа 3, 5, 8", "10.0.0.0/22", "from 1.5 to 2.5").foreach(t => assertEquals(Plain.figures(t), t))

  test("small numbers in words, and money"):
    assertEquals(Plain.said("Две трубы и три насоса"), Set(BigDecimal(2), BigDecimal(3)))
    assertEquals(Plain.said("nothing here"), Set.empty[BigDecimal])
    List("руб", "USD", "$", "zł", "real dollars", "today's money").foreach(u => assert(Plain.isMoney(u), u))
    List("m", "thousand dollars", "тыс руб", "g/mol").foreach(u => assert(!Plain.isMoney(u), u))

  test("dates with the month in a word"):
    List("20 ноября 2026", "November 20th, 2026", "20 Nov 2026", "20 листопада 2026", "20 listopada 2026")
      .foreach(t => assertEquals(Plain.figures(s"from $t on"), "from 2026-11-20 on"))
    List("20 groszy 2026", "room 20 may 5").foreach(t => assertEquals(Plain.figures(t), t))

  test("units in Cyrillic"):
    def same(a: String, b: String) = assertEquals(Q.parse(a).map(_.quantity), Q.parse(b).map(_.quantity), a)
    same("95 км/ч", "95 km/h"); same("60 км/год", "60 km/h"); same("12 секунд", "12 s"); same("20 см2", "20 cm2")
    same("9.81 м/с^2", "9.81 m/s^2"); same("1.5 кВт·ч", "1.5 kW*h"); same("5 kg", "5 kg")
    assert(Q.parse("95 км/ч").nonEmpty && Q.parse("5 яблок").isEmpty)

  test("money and ohms are read as quantities"):
    assertEquals(Q.parse("1200000 rub").map(_.dim), Q.parse("1200000").map(_.dim))
    assertEquals(Q.parse("$1200").map(_.dim), Q.parse("1200").map(_.dim))
    assertEquals(Q.parse("$1,200").map(_.quantity), Q.parse("1200").map(_.quantity))
    assertEquals(Q.parse("0,250 kg").map(_.quantity), Q.parse("250 g").map(_.quantity))
    assertEquals(Q.parse("10 Ohm").map(_.dim), Q.parse("10 ohm").map(_.dim))
    assertEquals(Q.parse("4 кОм").map(_.dim), Q.parse("4 ohm").map(_.dim))
    assert(Q.parse("12 parsnips").isEmpty)
