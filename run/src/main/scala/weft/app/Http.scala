package weft.app

import java.io.{BufferedInputStream, ByteArrayOutputStream, InputStream, OutputStream}
import java.net.{InetAddress, ServerSocket, Socket}
import java.nio.charset.StandardCharsets

/** A MINIMAL HTTP/1.1 SERVER over plain sockets — the same on the JVM and on Scala Native (neither `com.sun` nor a
 * library): a request is read whole (request line, headers, a body of `Content-Length`), a handler answers it, the
 * connection closes after the answer. That is all an OpenAI-style door needs; a response of unknown length (`0`, as
 * for server-sent events) is ended by closing. One thread per connection. */
final class Http(host: String, wanted: Int):
  private val socket = ServerSocket(wanted, 64, InetAddress.getByName(host))
  private var contexts = Vector.empty[(String, Http.Exchange => Unit)]
  @volatile private var running = true

  def port: Int = socket.getLocalPort

  /** `handler` answers every path that starts with `prefix` (the longest prefix wins) */
  def context(prefix: String, handler: Http.Exchange => Unit): Unit =
    contexts = (contexts :+ (prefix -> handler)).sortBy(-_._1.length)

  def start(): Unit =
    val t = Thread(() =>
      while running do
        try
          val c = socket.accept()
          Thread(() => serve(c)).start()
        catch case _: Exception => ())
    t.setDaemon(false)
    t.start()

  def stop(): Unit =
    running = false
    try socket.close() catch case _: Exception => ()

  private def serve(c: Socket): Unit =
    val x = Http.Exchange(c)
    try
      x.read()
      contexts.find((p, _) => x.path.startsWith(p)) match
        case Some((_, h)) => h(x)
        case None => x.respond(404, 0); x.out.write("not found".getBytes(StandardCharsets.UTF_8)); x.close()
    catch case e: Exception => { System.err.println(s"[weft] ${x.path}: $e"); x.close() }

object Http:
  final class Exchange(c: Socket):
    private val in = BufferedInputStream(c.getInputStream)
    private val raw = c.getOutputStream
    private var headers = Vector.empty[(String, String)]
    private var sent = false
    private var closed = false
    var path: String = ""
    var body: Array[Byte] = Array.emptyByteArray

    private def line(): String =
      val b = ByteArrayOutputStream()
      var ch = in.read()
      while ch >= 0 && ch != '\n' do
        if ch != '\r' then b.write(ch)
        ch = in.read()
      String(b.toByteArray, StandardCharsets.ISO_8859_1)

    /** the request's method and headers (names in lower case), for a door that passes a request on */
    var method: String = "GET"
    var requestHeaders: Vector[(String, String)] = Vector.empty
    def requestHeader(name: String): Option[String] = requestHeaders.find(_._1 == name.toLowerCase).map(_._2)

    def read(): Unit =
      val first = line().split(" ")
      method = first.headOption.getOrElse("GET")
      path = first.lift(1).getOrElse("/").takeWhile(_ != '?')
      var length = 0
      var l = line()
      while l.nonEmpty do
        val i = l.indexOf(':')
        if i > 0 then
          requestHeaders = requestHeaders :+ (l.substring(0, i).trim.toLowerCase -> l.substring(i + 1).trim)
          if l.substring(0, i).trim.equalsIgnoreCase("content-length") then length = l.substring(i + 1).trim.toInt
        l = line()
      body = in.readNBytes(length)

    def header(name: String, value: String): Unit = headers = headers :+ (name -> value)

    /** the status line and headers; `length` 0 = unknown, the body runs until the connection closes */
    def respond(status: Int, length: Long): Unit =
      val head = new StringBuilder(s"HTTP/1.1 $status ${if status == 200 then "OK" else "Error"}\r\n")
      headers.foreach((k, v) => head.append(k).append(": ").append(v).append("\r\n"))
      if length > 0 then head.append("Content-Length: ").append(length).append("\r\n")
      head.append("Connection: close\r\n\r\n")
      raw.write(head.toString.getBytes(StandardCharsets.ISO_8859_1))
      sent = true

    def out: OutputStream = raw

    def close(): Unit =
      if !closed then
        closed = true
        try raw.flush() catch case _: Exception => ()
        try c.close() catch case _: Exception => ()
