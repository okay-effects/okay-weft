package weft.app

import java.util.concurrent.TimeUnit

/** A SEPARATE PROCESS WITH A BUDGET (Workshop step 2): a draft runs here, never in the process that serves the live model, so
 * a draft that crashes, loops or eats memory costs its own process and nothing else. Time is enforced by killing the process
 * and everything it started; memory by the heap limit of the command (`java -Xmx..`) and the output by a cap. This is a
 * budget, not a security boundary: the child has the user's rights (a draft's source is also checked for reaching out). */
object Sandbox:
  enum Ending:
    case Exited(code: Int)
    case TimedOut
    case CouldNotStart(why: String)

  /** what came out (both streams, in order, cut at `maxOutput` characters), how it ended and how long it took */
  final case class Outcome(ending: Ending, output: String, millis: Long, cut: Boolean):
    def ok: Boolean = ending == Ending.Exited(0)

  def run(command: Seq[String], limitMs: Long, maxOutput: Int = 200000, env: Map[String, String] = Map.empty): Outcome =
    val t0 = System.nanoTime()
    def ms = (System.nanoTime() - t0) / 1000000
    val pb = new ProcessBuilder(command*).redirectErrorStream(true)
    env.foreach((k, v) => pb.environment().put(k, v))
    try
      val p = pb.start()
      val out = new StringBuilder
      var cut = false
      val reader = new Thread(() =>
        val in = new java.io.InputStreamReader(p.getInputStream, java.nio.charset.StandardCharsets.UTF_8)
        val buf = new Array[Char](4096)
        var n = in.read(buf)
        while n >= 0 do
          out.synchronized {
            if out.length < maxOutput then out.appendAll(buf, 0, math.min(n, maxOutput - out.length)) else cut = true }
          n = in.read(buf))
      reader.setDaemon(true); reader.start()
      val done = p.waitFor(limitMs, TimeUnit.MILLISECONDS)
      if !done then
        p.descendants().forEach(_.destroyForcibly())
        p.destroyForcibly(); p.waitFor(5, TimeUnit.SECONDS)
      reader.join(2000)
      val text = out.synchronized(out.toString)
      Outcome(if done then Ending.Exited(p.exitValue) else Ending.TimedOut, text, ms, cut)
    catch case e: java.io.IOException => Outcome(Ending.CouldNotStart(e.getMessage), "", ms, false)
