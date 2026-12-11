package weft.graph

/** A GRAMMAR AS A WALK OVER CHARACTERS (SPEC §17.6, §17.8): a mode moves by one character or says the character is
 * impossible, and says when the text may end here. The decode port in the gateway follows it token by token, and a
 * model's decoding is held to it so a text that breaks it cannot be produced. */
trait GrammarMode:
  def next(c: Char): Option[GrammarMode]
  def done: Boolean = false
