package weft.abilities

class ToldSuite extends munit.FunSuite:
  test("the language of a message, by its letters"):
    Vector("Какой день недели 1 марта 2027?" -> Told.Russian, "Сколько хостов в /28?" -> Told.Russian,
      "Який день тижня буде завтра? Скільки днів?" -> Told.Ukrainian,
      "Який день тижня буде 1 березня 2027?" -> Told.Ukrainian, "Ile dni do Nowego Roku?" -> Told.Polish,
      "Jaką ratę zapłacę?" -> Told.Polish, "How many hosts fit in a /28?" -> Told.English, "2 + 2" -> Told.English,
      "Is the café in the Львів list open?" -> Told.English, "" -> Told.English)
      .foreach((m, l) => assertEquals(Told.in(m), l, m))

  test("a person is answered in their language, the value and its reasons as they were computed"):
    val a = new Reply.Answered("dates", Vector("2027-03-01, a Monday"), "Monday", Sure.Read)
    assertEquals(Told.English.text(a, ""), a.text)
    assertEquals(Told.Russian.text(a, "Какой это день?"), "ПОНЯТО ТАК: dates\n2027-03-01, a Monday\n" +
      "НАДЁЖНОСТЬ: точно для того, что понято; если спрошено другое, ответ не подходит\nОТВЕТ: понедельник")
    // only a whole value of the closed list: a name that holds it stays
    assertEquals(Told.Polish.text(new Reply.Answered("", a.because, "Monday Ltd", Sure.Checked), ""),
      "2027-03-01, a Monday\nPEWNOŚĆ: dokładne\nODPOWIEDŹ: Monday Ltd")
    // what a program printed is its output, and a day the message's own table names is that table's
    val printed = new Reply.Answered("", Vector.empty, "no", Sure.Checked)
    assert(Told.Russian.text(printed, "Что напечатает?").endsWith(": no"))
    assert(Told.Russian.text(a, "Продажи: Monday 5, Friday 3. В какой день больше?").endsWith(": Monday"))
