package weft.graph

import java.time.LocalDateTime
import scala.scalanative.posix.time.{localtime_r, time, time_t, tm}
import scala.scalanative.posix.timeOps.tmOps
import scala.scalanative.unsafe.*

/** the date and time on this machine's clock, where it is: asked of the system, for the ported java.time knows no zones
 * and says UTC */
object Now:
  def local: LocalDateTime =
    val (at, t) = (stackalloc[time_t](), stackalloc[tm]())
    !at = time(null)
    localtime_r(at, t)
    LocalDateTime.of(t.tm_year + 1900, t.tm_mon + 1, t.tm_mday, t.tm_hour, t.tm_min, math.min(t.tm_sec, 59))
