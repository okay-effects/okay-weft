package weft.graph

import java.time.LocalDateTime

/** the date and time on this machine's clock, where it is */
object Now:
  def local: LocalDateTime = LocalDateTime.now()
