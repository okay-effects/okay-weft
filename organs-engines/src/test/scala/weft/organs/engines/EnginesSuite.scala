package weft.organs.engines

import okay.calc.Rational
import weft.organs.Installed

class EnginesSuite extends munit.FunSuite:
  test("sums: the laws hold on the generated cases, and the value is exact") {
    assert(Installed.install(Sums.organ, Sums.cases(120, 1), Seq("en")).isRight)
    assertEquals(Sums.answer((), Sums.Term("divide", 1, 3)), Right(Rational(1, 3)))
    assert(Sums.answer((), Sums.Term("divide", 1, 0)).isLeft)
    assertEquals(Sums.Term.of("add", 9, 2), Sums.Term.of("add", 2, 9))
  }

  test("kin: the laws hold on the generated cases, and the answer is derived") {
    assert(Installed.install(Kin.organ, Kin.cases(120, 1), Seq("en")).isRight)
    def of(relation: String, person: String) = Kin.answer(Kin.family, Kin.Term(relation, person))
    assertEquals(of("grandparents", "Vera"), Right(Vector("Olga", "Petr")))
    assertEquals(of("siblings", "Anna"), Right(Vector("Boris")))
    assertEquals(of("descendants", "Anna"), Right(Vector("Dina", "Gleb", "Vera")))
    assertEquals(of("parents", "Olga"), Right(Vector.empty[String]))
  }
