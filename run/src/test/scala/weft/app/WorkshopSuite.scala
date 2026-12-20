package weft.app

import java.nio.file.Files

class WorkshopSuite extends munit.FunSuite:
  private def shop(gate: Workshop.Gate = Workshop.Open) = new Workshop(Files.createTempDirectory("workshop"), gate)

  test("a version is its content: the same text is the same version, a draft leaves the live one alone") {
    val w = shop()
    val a = w.commit("model a", None, "agent").toOption.get
    assertEquals(w.commit("model a", None, "agent"), Right(a))
    assertEquals(w.point("live", a, "owner", "first"), Right(()))
    val draft = w.commit("model a, broken", Some(a), "agent").toOption.get
    assertNotEquals(draft, a)
    assertEquals(w.alias("live"), Some(a))
    assertEquals(w.read(a), Some("model a"))
    assertEquals(w.read(draft), Some("model a, broken"))
  }

  test("promote and rollback are both in the log, and the alias is the fold of it") {
    val w = shop()
    val a = w.commit("a", None, "x").toOption.get
    val b = w.commit("b", Some(a), "x").toOption.get
    w.point("live", a, "owner", "start"); w.point("live", b, "agent", "passes the suite")
    assertEquals(w.alias("live"), Some(b))
    assertEquals(w.rollback("live", "owner", "regressed"), Right(a))
    assertEquals(w.alias("live"), Some(a))
    assertEquals(w.rollback("live", "owner", "again"), Left("`live` has nothing to go back to"))
    assertEquals(w.log.map(_("kind").string).toList, List("commit", "commit", "alias", "alias", "rollback"))
    assertEquals(w.log.map(_("seq").int).toList, List(1, 2, 3, 4, 5))
    val moved = w.log.filter(_("kind").string != "commit")
    assertEquals(moved.map(_("from").string).toList, List("", a, b))
  }

  test("unknown versions, bad names and a refusing gate change nothing") {
    val closed: Workshop.Gate = (n, _, _) => if n == "live" then Left("owner approval needed") else Right(())
    val w = shop(closed)
    val a = w.commit("a", None, "x").toOption.get
    assertEquals(w.commit("c", Some("0123456789abcdef"), "x"), Left("unknown parent version `0123456789abcdef`"))
    assert(w.point("live", "0123456789abcdef", "x", "").isLeft)
    assert(w.point("../live", a, "x", "").isLeft)
    assertEquals(w.point("live", a, "agent", "try"), Left("owner approval needed"))
    assertEquals(w.alias("live"), None)
    assertEquals(w.point("draft", a, "agent", "try"), Right(()))
    assertEquals(w.alias("draft"), Some(a))
  }

  test("the store survives a restart: another handle on the same directory sees the same state") {
    val dir = Files.createTempDirectory("workshop")
    val a = new Workshop(dir).commit("a", None, "x").toOption.get
    new Workshop(dir).point("live", a, "x", "")
    assertEquals(new Workshop(dir).alias("live"), Some(a))
  }
