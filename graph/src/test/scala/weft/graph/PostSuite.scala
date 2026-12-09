package weft.graph

import java.net.ServerSocket
import java.nio.charset.StandardCharsets.UTF_8

class PostSuite extends munit.FunSuite:
  private def serve(answer: String): Int =
    val srv = ServerSocket(0)
    val t = Thread(() =>
      val c = srv.accept()
      val in = c.getInputStream
      val buf = new Array[Byte](65536)
      var got = 0
      while !String(buf, 0, got, UTF_8).endsWith("{}") do got += in.read(buf, got, buf.length - got)
      c.getOutputStream.write(answer.getBytes(UTF_8))
      c.close()
      srv.close())
    t.start()
    srv.getLocalPort

  test("a plain answer and a chunked one are read whole") {
    val p1 = serve("HTTP/1.1 200 OK\r\nContent-Length: 5\r\nConnection: close\r\n\r\nhello")
    assertEquals(Post.json(s"http://127.0.0.1:$p1/x", "{}"), "hello")
    val p2 = serve("HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n6\r\n world\r\n0\r\n\r\n")
    assertEquals(Post.json(s"http://127.0.0.1:$p2/x", "{}"), "hello world")
  }

  test("an error status is raised") {
    val p = serve("HTTP/1.1 500 Oops\r\nContent-Length: 3\r\n\r\nbad")
    intercept[RuntimeException](Post.json(s"http://127.0.0.1:$p/", "{}"))
  }
