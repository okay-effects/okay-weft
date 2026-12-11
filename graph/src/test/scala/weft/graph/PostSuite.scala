package weft.graph

import java.net.ServerSocket

/** A model service being restarted must not fail what waits on it */
class PostSuite extends munit.FunSuite:
  private def serve(port: Int, answers: List[String]): Thread =
    val body: Runnable = () =>
      val ss = ServerSocket(port)
      try answers.foreach { a =>
        val c = ss.accept()
        try
          val buf = new Array[Byte](65536)
          c.getInputStream.read(buf)
          c.getOutputStream.write(a.getBytes("UTF-8"))
          c.getOutputStream.flush()
        finally c.close() }
      finally ss.close()
    val t = Thread(body)
    t.setDaemon(true)
    t.start()
    t

  private def ok(body: String) = s"HTTP/1.1 200 OK\r\nContent-Length: ${body.length}\r\nConnection: close\r\n\r\n$body"
  private def freePort: Int = { val s = ServerSocket(0); val p = s.getLocalPort; s.close(); p }

  test("a refused connection and a 503 are waited out, the answer comes when the service is back") {
    val port = freePort
    val unavailable = "HTTP/1.1 503 Service Unavailable\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
    val back: Runnable = () => { Thread.sleep(1500); serve(port, List(unavailable, ok("{\"fine\":1}"))); () }
    val late = Thread(back)
    late.setDaemon(true)
    late.start()
    assertEquals(Post.json(s"http://127.0.0.1:$port/x", "{}"), "{\"fine\":1}")
  }

  test("a request the service refuses (4xx) is not tried again") {
    val port = freePort
    serve(port, List("HTTP/1.1 400 Bad Request\r\nContent-Length: 2\r\nConnection: close\r\n\r\nno"))
    Thread.sleep(300)
    val e = intercept[RuntimeException](Post.json(s"http://127.0.0.1:$port/x", "{}"))
    assert(e.getMessage.startsWith("HTTP 400"), e.getMessage)
  }
