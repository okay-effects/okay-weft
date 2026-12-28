package weft.abilities

/** AN ANSWER AS A PERSON READS IT, in the language they asked in. A model is told `Reply.text`, always the same English
 * lines; a whole answer goes straight to the person, and "ANSWER: Monday" was no answer to "Какой день недели?".
 * Only the words around the values are said here, and a value that is one word of a closed list (a weekday, yes, no).
 * `because` and the understood model stay as the engine wrote them: a translation of them would need a model, and
 * nothing would check it */
enum Told(understood: String, sure: String, answer: String, read: String, checked: String, taught: String,
    words: Vector[String]):
  case English extends Told("UNDERSTOOD", "SURE", "ANSWER", Sure.Read.say, Sure.Checked.say, Sure.Provisional.say,
    Told.english)
  case Russian extends Told("ПОНЯТО ТАК", "НАДЁЖНОСТЬ", "ОТВЕТ",
    "точно для того, что понято; если спрошено другое, ответ не подходит", "точно",
    "по выученному правилу, которое человек ещё не подтвердил",
    Vector("понедельник", "вторник", "среда", "четверг", "пятница", "суббота", "воскресенье", "да", "нет"))
  case Ukrainian extends Told("ЗРОЗУМІЛО ТАК", "НАДІЙНІСТЬ", "ВІДПОВІДЬ",
    "точно для того, що зрозуміло; якщо запитано інше, відповідь не підходить", "точно",
    "за вивченим правилом, якого людина ще не підтвердила",
    Vector("понеділок", "вівторок", "середа", "четвер", "п'ятниця", "субота", "неділя", "так", "ні"))
  case Polish extends Told("ZROZUMIANO TAK", "PEWNOŚĆ", "ODPOWIEDŹ",
    "dokładne dla tego, co zrozumiano; jeśli pytanie było inne, odpowiedź nie pasuje", "dokładne",
    "według wyuczonej reguły, której człowiek jeszcze nie potwierdził",
    Vector("poniedziałek", "wtorek", "środa", "czwartek", "piątek", "sobota", "niedziela", "tak", "nie"))

  /** the lines of `Reply.text`, in their order, the answer the last. What a program printed (`Checked`) and a word the
   * message has itself are told as they are */
  def text(a: Reply.Answered, message: String): String =
    val said = a.sure match
      case Sure.Read => read
      case Sure.Checked => checked
      case Sure.Provisional => taught
    val value = Told.english.indexOf(a.answer.trim) match
      case i if i < 0 || a.sure == Sure.Checked || message.contains(a.answer.trim) => a.answer
      case i => words(i)
    (Option.when(a.understood.nonEmpty)(s"$understood: ${a.understood}") ++ a.because ++
      Vector(s"$sure: $said", s"$answer: $value")).mkString("\n")

object Told:
  // lazy: the cases above are made before this line is reached
  private lazy val english =
    Vector("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday", "yes", "no")
  private def words(text: String) = text.split("[^\\p{L}]+")
  private val polish = Set("ile", "jaki", "jaka", "jakie", "jest", "kiedy", "który", "która", "dni", "czy", "oblicz")

  // "Який день тижня буде 1 березня?" has none of the letters Russian lacks
  private val ukrainian = Set("який", "яка", "яке", "якого", "якій", "як", "що", "чи", "де", "коли", "чому",
    "буде", "тижня", "треба")

  /** the language a message is in, by its letters: of a code or a table in it, only the words beside count */
  def in(message: String): Told =
    val low = message.toLowerCase
    val cyrillic = low.count(c => c >= 'а' && c <= 'ґ')
    if cyrillic * 3 > low.count(_.isLetter) then
      if low.exists("ыэъё".contains(_)) then Russian
      else if low.exists("іїєґ".contains(_)) || words(low).exists(ukrainian) then Ukrainian
      else Russian
    else if low.exists("ąęłńśźż".contains(_)) || words(low).exists(polish) then Polish
    else English
