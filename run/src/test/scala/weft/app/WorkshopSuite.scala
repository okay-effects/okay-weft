package weft.app

import java.nio.file.Files

class WorkshopSuite extends munit.FunSuite:
  private def shop(policy: Workshop.Policy = Workshop.Open) = new Workshop(Files.createTempDirectory("workshop"), policy)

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
    val closed = new Workshop.Policy:
      def gate(w: Workshop, n: String, from: Option[String], to: String) = if n == "live" then Left("owner approval needed") else Right(())
      def mayApprove(by: String) = false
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

  test("the standard policy: live needs a compare no worse than the reference, a program also an owner's approval") {
    val w = shop(new Workshop.Standard(Set("owner")))
    val plain = w.commit("""{"kind":"patch","from":"x"}""", None, "agent").toOption.get
    val code = w.commit("""{"kind":"program","from":"x"}""", None, "agent").toOption.get
    assert(w.point("draft", plain, "agent", "keep").isRight, "a free alias takes anything")
    assert(w.point("live", plain, "agent", "now").left.exists(_.contains("none for")))
    w.report(plain, "agent", false, "1/3 vs 2/3")
    assert(w.point("live", plain, "agent", "now").left.exists(_.contains("worse")))
    w.report(plain, "agent", true, "3/3 vs 2/3")
    assertEquals(w.point("live", plain, "agent", "passes"), Right(()))
    w.report(code, "agent", true, "3/3 vs 2/3")
    assert(w.point("live", code, "agent", "code").left.exists(_.contains("approval")))
    assertEquals(w.approve(code, "agent", "I approve myself"), Left("`agent` may not approve"))
    assertEquals(w.approve(code, "owner", "read it"), Right(()))
    assertEquals(w.point("live", code, "agent", "code"), Right(()))
    assertEquals(w.rollback("live", "owner", "slow"), Right(plain))
    assertEquals(w.alias("live"), Some(plain))
    assertEquals(w.log.map(_("kind").string).toList.filterNot(_ == "commit"),
      List("alias", "report", "report", "alias", "report", "approve", "alias", "rollback"))
  }

  test("an alias moves only after the version's model is made: a model that cannot be made leaves the alias where it was") {
    var made = Vector.empty[String]
    val w = new Workshop(Files.createTempDirectory("workshop"), Workshop.Open, (id, text) =>
      if text.contains("bad") then Left("cannot make it") else { made :+= id; Right(()) })
    val a = w.commit("good", None, "x").toOption.get
    val b = w.commit("bad", None, "x").toOption.get
    assertEquals(w.point("live", a, "x", ""), Right(()))
    assertEquals(w.point("live", b, "x", ""), Left("cannot make it"))
    assertEquals(w.alias("live"), Some(a))
    assertEquals(made, Vector(a))
    assertEquals(Workshop.modelOf(a), s"local/ws-$a")
  }
