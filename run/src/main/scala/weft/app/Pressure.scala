package weft.app

/** HOW MUCH MEMORY THE MACHINE HAS FREE, as the system says it (macOS `kern.memorystatus_level`, a percentage that
 * counts what the kernel can give back): the held conversations are a luxury, and when other programs need the memory
 * they are the first to go — paging them out costs more than computing them again. `None` where the system does not say */
object Pressure:
  private var at = 0L
  private var level: Option[Int] = None

  /** the free percentage (read at most every 3 s: a process is started to ask) */
  def freePercent: Option[Int] = synchronized {
    val now = System.nanoTime()
    if now - at > 3_000_000_000L then
      at = now
      level =
        try
          val p = java.lang.ProcessBuilder("/usr/sbin/sysctl", "-n", "kern.memorystatus_level").redirectErrorStream(true).start()
          val out = String(p.getInputStream.readAllBytes()).trim
          p.waitFor()
          out.toIntOption
        catch case _: Exception => None
    level
  }

  /** the share of the budget the held conversations may use now: all of it with memory to spare (WEFT_FREE_OK, 40 %
   * free), none beyond the newest when little is left (WEFT_FREE_LOW, 20 %), between by a straight line */
  def share(free: Option[Int] = freePercent): Double =
    forced.getOrElse(math.min(shareOf(free), hint().fold(1.0)(h => math.max(0.0, math.min(1.0, h)))))

  /** a host's own word on how much the held states may keep (okay-mlx: its memory ceiling is near): the smaller of
   * this and what the system says wins; `None`: no word */
  @volatile var hint: () => Option[Double] = () => None

  /** a share set by hand (a test; an operator's switch): wins over what the system says */
  @volatile var forced: Option[Double] = None

  def shareOf(free: Option[Int]): Double =
    val ok = sys.env.get("WEFT_FREE_OK").flatMap(_.toIntOption).getOrElse(40)
    val low = sys.env.get("WEFT_FREE_LOW").flatMap(_.toIntOption).getOrElse(20)
    free match
      case None => 1.0
      case Some(f) if f >= ok => 1.0
      case Some(f) if f <= low => 0.0
      case Some(f) => (f - low).toDouble / (ok - low)
