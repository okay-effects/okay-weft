package weft.graph

import okay.effects.json.Json

import java.net.ServerSocket
import java.nio.file.Files

/** THE DOOR'S OPERATIONS END TO END WITHOUT A MODEL: a stand-in OpenAI endpoint answers as the planner (a plan of exact `calc`
 * nodes), `Ops.solve` / `Ops.plan` go through `Chat`, the plan parser, the engine and `Disk` as the MCP door and the command line do */
class OpsSuite extends munit.FunSuite:
  // a planner's answer must rest on a proof: two routes to the same quantity, voted
  private val plan =
    """{"nodes":[{"id":"a","kind":"derive","goal":"9 / (470 + 220*220/(220+220)) * 1000","deps":[],"schema":"number","how":"calc","budget":0},""" +
    """{"id":"b","kind":"derive","goal":"9000 / (470 + 1/(1/220 + 1/220))","deps":[],"schema":"number","how":"calc","budget":0},""" +
    """{"id":"v","kind":"merge","goal":"vote","deps":["a","b"],"schema":"number","how":"vote","budget":0},""" +
    """{"id":"ans","kind":"answer","goal":"","deps":["v"],"schema":"number","how":"pick","budget":0}]}"""

  private def endpoint(reply: String): (ServerSocket, String) =
    val server = ServerSocket(0, 5, java.net.InetAddress.getLoopbackAddress)
    val body = Json.obj("choices" -> Json.arr(Json.obj("message" -> Json.obj("role" -> Json.str("assistant"), "content" -> Json.str(reply)))),
      "usage" -> Json.obj("completion_tokens" -> Json.num(5))).render.getBytes("UTF-8")
    val t = Thread(() =>
      try while true do
        val c = server.accept()
        try
          // read the whole request: the head, then Content-Length bytes of body
          val in = c.getInputStream; val buf = java.io.ByteArrayOutputStream()
          var head = ""; var need = -1; var n = 0; val b = new Array[Byte](8192)
          while need < 0 || buf.size < need do
            n = in.read(b); if n < 0 then need = 0 else { buf.write(b, 0, n)
              val txt = String(buf.toByteArray, "UTF-8"); val cut = txt.indexOf("\r\n\r\n")
              if cut >= 0 && need < 0 then
                head = txt.take(cut).toLowerCase
                need = cut + 4 + head.split("\r\n").find(_.startsWith("content-length:")).map(_.drop(15).trim.toInt).getOrElse(0) }
          c.getOutputStream.write(s"HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: ${body.length}\r\nConnection: close\r\n\r\n".getBytes("UTF-8"))
          c.getOutputStream.write(body); c.getOutputStream.flush()
        finally c.close()
      catch case _: java.io.IOException => ())
    t.setDaemon(true); t.start()
    (server, s"http://127.0.0.1:${server.getLocalPort}")

  test("solve: the planner's plan of exact nodes is run and the answer is exact, with the run on disk") {
    val (server, url) = endpoint(plan)
    try
      val m = Ops.Models(Chat.planner(url, "stand-in"), new Chat(url, "stand-in"))
      val d = new Disk(Files.createTempDirectory("opsrun"))
      val res = Ops.solve("9 V over 470 ohm in series with two 220 ohm in parallel: the current in mA", m, None, d)
      assertEquals(res("ending").string, "Answered", res.render)
      assertEquals(res("answer").string, "450/29")
      assertEquals(res("tokens")("planner").int, 5)
      assertEquals(res("tokens")("executors").int, 0)
      assert(Files.exists(d.dir.resolve("result.json")) && Files.exists(d.dir.resolve("plan.json")))
    finally server.close()
  }

  test("plan: only the plan comes back; a reply that is not a plan is NoPlan with the reason") {
    val (server, url) = endpoint(plan)
    try
      val got = Ops.plan("p", Ops.Models(Chat.planner(url, "stand-in"), new Chat(url, "stand-in")))
      assertEquals(got("plan")("nodes").list.size, 4)
    finally server.close()
    val (bad, badUrl) = endpoint("no plan here")
    try
      val got = Ops.plan("p", Ops.Models(Chat.planner(badUrl, "stand-in"), new Chat(badUrl, "stand-in")))
      assertEquals(got("ending").string, "NoPlan")
    finally bad.close()
  }
