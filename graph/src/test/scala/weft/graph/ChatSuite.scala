package weft.graph

import okay.effects.json.Json

class ChatSuite extends munit.FunSuite:
  private def format(body: String): Option[Json] = Json.fromText(body).field("response_format")
  private def name(body: String): Option[String] = format(body).flatMap(_.field("name")).map(_.string)

  test("a grammar is asked by name, with its kind") {
    val c = new Chat("http://127.0.0.1:1", "m")
    assertEquals(format(c.request("s", "u", 10)), None, "no grammar, no field")
    assertEquals(name(c.request("s", "u", 10, "", Some("prog"))), Some("prog"))
    val o = format(c.request("s", "u", 10, "yes,no", Some("options")))
    assertEquals(o.flatMap(_.field("kind")).map(_.string), Some("yes,no"))
  }

  test("a chat's own grammar is used, and a request's grammar wins") {
    val planner = new Chat("http://127.0.0.1:1", "m", Some("plan"))
    assertEquals(name(planner.request("s", "u", 10)), Some("plan"))
    assertEquals(name(planner.request("s", "u", 10, "", Some("prog"))), Some("prog"),
      "a prog write on a planner's chat")
  }

  test("n answers are one request: the field is sent only when more than one is asked") {
    val c = new Chat("http://127.0.0.1:1", "m")
    assertEquals(Json.fromText(c.request("s", "u", 10)).field("n"), None)
    assertEquals(Json.fromText(c.request("s", "u", 10, n = 3)).field("n").map(_.int), Some(3))
  }

  test("a level of the same request is one request for n answers, a different one its own") {
    val calls = scala.collection.mutable.ArrayBuffer.empty[Int]
    val chat = new Chat("http://fake", "fake"):
      override def askMany(system: String, user: String, maxTokens: Int, n: Int, kind: String,
          format: Option[String]): Vector[(String, Int)] =
        calls.synchronized(calls += n)
        Vector.tabulate(n)(i => (s"src$i", 1))
    val r = Write.Request("sys", "step", Vector.empty, "a number", "", 100)
    val out = new RemoteExec(chat, "problem").ask(Vector(r, r, r, r.copy(history = "told again")))
    assertEquals(calls.toList.sorted, List(1, 3))
    assertEquals(out.length, 4)
    assertEquals(out.take(3).map(_.text).toSet, Set("src0", "src1", "src2"))
  }
