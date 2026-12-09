package weft

/** A CONSTRAINT ON WHAT A MODEL MAY SAY (SPEC §17.6): tokens are drawn only among those it allows, so a text that breaks
 * its grammar cannot be produced, not only refused afterwards. It is a state that moves: `allows` asks whether a token may
 * come next, `commit` moves it on past the token drawn. The stop token is allowed only when the text is complete. */
trait Constraint:
  def allows(token: Int): Boolean
  def commit(token: Int): Unit
