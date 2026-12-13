package weft.graph

import java.io.ByteArrayOutputStream
import java.net.Socket
import java.nio.charset.StandardCharsets.UTF_8

/** A MINIMAL HTTP/1.1 POST (and GET) over a plain socket — the same on the JVM and on Scala Native (no
 * `java.net.http`). One request, `Connection: close`, the answer read to its end; a chunked body is decoded.
 * `http://` only: the models answering are local (okay-mlx, `weft serve`) */
object Post:
  /** the same, through a restart of the service: a refused or dropped connection, an empty answer or an HTTP 5xx (a model
   * service being updated) is tried again after a pause (1 s, doubling to 15 s) for `ORCH_RETRY_SECONDS` (default 3600: a big model takes minutes to load);
   * only then it fails. An answer that is an error of the request (4xx) is not tried again */
  def defaultLimit: Long = sys.env.get("ORCH_RETRY_SECONDS").flatMap(_.toIntOption).getOrElse(3600) * 1000L

  def json(url: String, body: String, limit: Long = defaultLimit): String =
    val start = System.currentTimeMillis()
    var pause = 1000L
    var result: Option[String] = None
    while result.isEmpty do
      try result = Some(once(url, body))
      catch case e: Exception if transient(e) && System.currentTimeMillis() - start + pause < limit =>
        System.err.println(s"[post] ${e.getClass.getSimpleName}: ${String.valueOf(e.getMessage).take(80)}; again in ${pause / 1000} s")
        Thread.sleep(pause); pause = math.min(pause * 2, 15000L)
    result.get

  private def transient(e: Exception): Boolean = e match
    case _: java.io.IOException => true
    case r: RuntimeException => val m = String.valueOf(r.getMessage); m.startsWith("HTTP 5") || m.startsWith("HTTP 429") || m.contains("no HTTP answer")
    case _ => false

  /** a GET, read as text (the models an endpoint lists) */
  def get(url: String): String = once(url, "", "GET")

  private def once(url: String, body: String, method: String = "POST"): String =
    require(url.startsWith("http://"), s"only http:// endpoints, not $url")
    val rest = url.drop(7)
    val (hostPort, path) = rest.indexOf('/') match
      case -1 => (rest, "/")
      case i => (rest.take(i), rest.drop(i))
    val (host, port) = hostPort.indexOf(':') match
      case -1 => (hostPort, 80)
      case i => (hostPort.take(i), hostPort.drop(i + 1).toInt)
    val payload = body.getBytes(UTF_8)
    val s = Socket(host, port)
    try
      val out = s.getOutputStream
      out.write((s"$method $path HTTP/1.1\r\nHost: $hostPort\r\n" +
        (if method == "POST" then "Content-Type: application/json\r\n" else "") +
        s"Content-Length: ${payload.length}\r\nConnection: close\r\n\r\n").getBytes(UTF_8))
      out.write(payload)
      out.flush()
      val in = s.getInputStream
      val all = ByteArrayOutputStream()
      val buf = new Array[Byte](8192)
      var n = in.read(buf)
      while n >= 0 do { all.write(buf, 0, n); n = in.read(buf) }
      val bytes = all.toByteArray
      val cut = indexOf(bytes, "\r\n\r\n".getBytes(UTF_8))
      require(cut >= 0, "no HTTP answer")
      val head = String(bytes, 0, cut, UTF_8).toLowerCase
      val status = head.takeWhile(_ != '\r').split(' ').lift(1).getOrElse("0")
      val data = bytes.drop(cut + 4)
      val text = if head.contains("transfer-encoding: chunked") then dechunk(data) else String(data, UTF_8)
      if !status.startsWith("2") then throw RuntimeException(s"HTTP $status: ${text.take(300)}")
      text
    finally s.close()

  private def indexOf(a: Array[Byte], p: Array[Byte]): Int =
    var i = 0
    while i + p.length <= a.length do
      if (0 until p.length).forall(k => a(i + k) == p(k)) then return i
      i += 1
    -1

  private def dechunk(data: Array[Byte]): String =
    val out = ByteArrayOutputStream()
    var at = 0
    var done = false
    while !done && at < data.length do
      val eol = indexOf(data.drop(at), "\r\n".getBytes(UTF_8))
      if eol < 0 then done = true
      else
        val size = Integer.parseInt(String(data, at, eol, UTF_8).trim.takeWhile(_ != ';'), 16)
        if size == 0 then done = true
        else
          out.write(data, at + eol + 2, size)
          at += eol + 2 + size + 2
    String(out.toByteArray, UTF_8)
