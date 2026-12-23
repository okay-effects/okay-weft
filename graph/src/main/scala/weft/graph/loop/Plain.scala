package weft.graph.loop

/** FIGURES AS PEOPLE WRITE THEM, written plainly: "200 000", "900 тыс.", "1,5 млн", "10k", "2 million" are the numbers
 * 200000, 900000, 1500000, 10000, 2000000. Done to a task's words before a model or a check reads them, so both read one
 * number: every task in Russian but two was refused for these. */
object Plain:
  private val spaced = weft.graph.Around("\\d{1,3}(?:[ \u00a0\u202f]\\d{3})+".r, c => !c.isLetterOrDigit && c != '.' &&
    c != ',', c => !c.isDigit)
  private val hard = weft.graph.Around("\\d{1,3}(?:[\u00a0\u202f]\\d{3})+".r, c => !c.isLetterOrDigit, c => !c.isDigit)
  private val comma = weft.graph.Around(raw"\d+,\d+".r, c => !c.isLetterOrDigit && c != ',' && c != '.' &&
    c != '(', c => !c.isDigit && c != ',' && c != ')')
  private val scale = weft.graph.Around((raw"(\d+(?:\.\d+)?)(k|\s*(?:тыс\.|тыс|тысяч[аиу]?|млн\.|млн|миллион(?:а|ов)?|" +
    raw"мільйон(?:а|ів)?|млрд\.|млрд|миллиард(?:а|ов)?|мільярд(?:а|ів)?|tys\.|tys|mln|mld|thousand|million|billion))").r,
    c => !c.isLetterOrDigit && c != '.', c => !c.isLetterOrDigit)

  def figures(text: String): String =
    // a list of numbers in English may be parted by spaces ("keys 5 120 300"); other languages write thousands so
    val foreign = text.exists(c => c.isLetter && c > 0x7f)
    def join(s: String, re: weft.graph.Around)(f: scala.util.matching.Regex.Match => String): String =
      val out = new StringBuilder; var at = 0
      re.all(s).foreach { (m, from, to) => out.append(s.substring(at, from)).append(f(m)); at = to }
      out.append(s.substring(at)).toString
    val whole = join(dates(text), if foreign then spaced else hard)(_.matched.filter(_.isDigit))
    val points = if !foreign then whole else join(whole, comma)(_.matched.replace(',', '.'))
    join(points, scale) { m =>
      val by = m.group(2).trim.toLowerCase
      val zeros = if by.startsWith("k") || by.startsWith("т") || by.startsWith("ty") || by.startsWith("th") then 3
        else if by.startsWith("млрд") || by.startsWith("милли") && by.contains("ард") || by.startsWith("мільяр") ||
          by == "mld" || by == "billion" then 9
        else 6
      (BigDecimal(m.group(1)) * BigDecimal(10).pow(zeros)).bigDecimal.stripTrailingZeros.toPlainString }

  private val months: Map[String, Int] = List("january jan января январь січня stycznia styczeń",
    "february feb февраля февраль лютого lutego luty", "march mar марта март березня marca marzec",
    "april apr апреля апрель квітня kwietnia kwiecień", "may мая май травня maja maj",
    "june jun июня июнь червня czerwca czerwiec", "july jul июля июль липня lipca lipiec",
    "august aug августа август серпня sierpnia sierpień",
    "september sep sept сентября сентябрь вересня września wrzesień",
    "october oct октября октябрь жовтня października październik",
    "november nov ноября ноябрь листопада listopada listopad",
    "december dec декабря декабрь грудня grudnia grudzień").zipWithIndex
    .flatMap((ws, i) => ws.split(' ').map(_ -> (i + 1))).toMap
  private val dayFirst = raw"(\d{1,2})(?:st|nd|rd|th|-?го)?\s+(?:of\s+)?(\p{L}{3,})\.?,?\s+(\d{4})".r
  private val monthFirst = raw"(\p{L}{3,})\.?\s+(\d{1,2})(?:st|nd|rd|th)?,?\s+(\d{4})".r
  /** "20 ноября 2026", "November 20th, 2026" as 2026-11-20 */
  def dates(text: String): String =
    def iso(y: String, m: String, d: String, all: String) =
      months.get(m.toLowerCase).filter(_ => d.toInt >= 1 && d.toInt <= 31).fold(all)(n => f"$y-$n%02d-${d.toInt}%02d")
    monthFirst.replaceAllIn(dayFirst.replaceAllIn(text, m => iso(m.group(3), m.group(2), m.group(1), m.matched)
      .replace("\\", "\\\\").replace("$", "\\$")), m => iso(m.group(3), m.group(1), m.group(2), m.matched)
      .replace("\\", "\\\\").replace("$", "\\$"))

  /** small numbers said in a word, in the languages the owner writes */
  private val words: Map[String, Int] = List(
    2 -> "два две двое двух двум оба обе дважды двоє dwa dwie dwóch dwoje",
    3 -> "три трое трёх трех трем троє трьох trzy trzech troje",
    4 -> "четыре четверо четырёх четырех чотири чотирьох cztery czterech",
    5 -> "пять пяти пятеро п'ять пʼять pięć pięciu", 6 -> "шесть шести шість sześć sześciu",
    7 -> "семь семи сім siedem siedmiu", 8 -> "восемь восьми вісім osiem ośmiu", 9 -> "девять девяти дев'ять dziewięć",
    10 -> "десять десяти dziesięć dziesięciu", 12 -> "двенадцать дванадцять dwanaście")
    .flatMap((n, ws) => ws.split(' ').map(_ -> n)).toMap
  def said(text: String): Set[BigDecimal] =
    raw"[\p{L}'ʼ]+".r.findAllIn(text.toLowerCase).flatMap(words.get).map(BigDecimal(_)).toSet

  private val latin: Map[String, String] = List("км" -> "km", "м" -> "m", "дм" -> "dm", "см" -> "cm", "мм" -> "mm",
    "ч час часа часов" -> "h", "мин минута минуты минут минуту" -> "min", "с сек секунда секунды секунд секунду" -> "s",
    "мс" -> "ms", "сут день дня дней" -> "d", "года лет" -> "yr", "кг" -> "kg", "г" -> "g", "мг" -> "mg", "т" -> "t",
    "л литр литра литров" -> "l", "мл" -> "ml", "Н" -> "N", "кН" -> "kN", "Дж" -> "J", "кДж" -> "kJ", "МДж" -> "MJ",
    "Вт" -> "W", "кВт" -> "kW", "МВт" -> "MW", "Па" -> "Pa", "кПа" -> "kPa", "МПа" -> "MPa", "В" -> "V", "кВ" -> "kV",
    "мВ" -> "mV", "А" -> "A", "мА" -> "mA", "Ом" -> "ohm", "кОм" -> "kohm", "МОм" -> "Mohm", "моль" -> "mol",
    "К" -> "K", "Гц" -> "Hz", "кГц" -> "kHz", "МГц" -> "MHz")
    .flatMap((ws, u) => ws.split(' ').map(_ -> u)).toMap
  /** a unit in Cyrillic by its symbol, "км/ч" as km/h: a model asked for Latin symbols copies them now and then. "год" is
   * a year in Russian and an hour in Ukrainian: by itself it is left, after a length it is an hour */
  def units(text: String): String =
    if !text.exists(c => c >= 'А' && c <= 'я') then text
    else raw"\p{L}+".r.replaceAllIn(raw"(км|м)\s*/\s*год".r.replaceAllIn(text, "$1/h"),
      m => latin.getOrElse(m.matched, m.matched))

  /** the words of a sum of money: it has no dimension */
  private val money = ("dollar dollars usd $ euro euros eur € pln zloty zlotys zł złoty złote złotych gbp pound pounds £ " +
    "coin coins rub ruble rubles rouble roubles ₽ руб рубль рубля рублей рублях uah hryvnia hryvnias ₴ грн гривна " +
    "гривен гривень гривны currency money units amount amounts").split(' ').toSet
  /** money said with a word before or after it is money too: "today's money", "real dollars"; thousands of it are not */
  def isMoney(unit: String): Boolean =
    raw"[\p{L}]+|[$$€£₽₴]".r.findAllIn(unit.trim.toLowerCase).exists(money)
      && !raw"(?i)thousand|million|тыс|млн|tys|mln".r.findFirstIn(unit).isDefined
