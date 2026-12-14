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
