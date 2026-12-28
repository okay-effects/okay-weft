package weft.graph.loop

/** THE CLASSES ADDED FROM THE BENCHMARK'S SLOW AND WRONG TASKS (okay-orchestra hybrid39, 2026-12-18): assignment
 * (assignment-L3 answered wrong by the agentic fallback), subnet (subnet-L1: 862 s, 5812 tokens), modpow — each a model as
 * a writer would write it, validated against the task's own prose, then solved exactly */
class LoopClassesSuite extends munit.FunSuite:
  private def run(prose: String, json: String): Either[String, String] =
    ModelJson.decode(json).flatMap { p =>
      // every model is a value of its type, whole (a patch to it is checked so: specs/loop.md §3.3)
      assertEquals(Typing.check(Problem.typed.ty, Problem.typed.toVal(p)), Nil, json)
      val issues = Validate.check(p, prose)
      if issues.nonEmpty then Left(issues.mkString("; ")) else Solve(p).map(_.answer.toString) }

  private val assignment3 = "6 people (Ann, Bob, Cy, Dee, Eli, Fay) have 6 different jobs (pilot, nurse, chef, judge, poet, " +
    "clerk), one each. Facts: Dee is not the nurse. Bob is not the judge. Fay is not the poet. Bob is the poet. Eli is not " +
    "the pilot. Fay is not the pilot. Fay is not the judge. Fay is the nurse. Ann is not the clerk. Ann is the judge. Dee " +
    "is not the pilot. Dee is not the chef. Which job does Eli have? Answer with one word."
  private def fact(p: String, j: String, h: Boolean) = s"""{"person":"$p","item":"$j","holds":$h}"""
  private val facts3 = List(fact("Dee", "nurse", false), fact("Bob", "judge", false), fact("Fay", "poet", false),
    fact("Bob", "poet", true), fact("Eli", "pilot", false), fact("Fay", "pilot", false), fact("Fay", "judge", false),
    fact("Fay", "nurse", true), fact("Ann", "clerk", false), fact("Ann", "judge", true), fact("Dee", "pilot", false),
    fact("Dee", "chef", false))
  private def assignmentJson(fs: List[String], what: String) =
    """{"class":"assignment","people":["Ann","Bob","Cy","Dee","Eli","Fay"],""" +
      """"items":["pilot","nurse","chef","judge","poet","clerk"],"facts":[""" + fs.mkString(",") + "]," +
      s""""ask":{"what":"$what","kind":{"t":"Choice","options":[]}},"unused":[]}"""

  test("assignment-L3: Eli is the chef (the agentic fallback said pilot, which a fact forbids)"):
    assertEquals(run(assignment3, assignmentJson(facts3, "Which job does Eli have?")), Right("chef"))
    assertEquals(run(assignment3, assignmentJson(facts3, "Who is the clerk?")), Right("Dee"))

  test("assignment: facts that do not decide the asked one are refused, not guessed"):
    assert(run(assignment3, assignmentJson(facts3.take(4), "Which job does Eli have?")).left.exists(_.contains("does not decide")))

  test("subnet: the broadcast address of the three benchmark hosts"):
    def subnet(host: String, prefix: Int) =
      run(s"Host $host/$prefix: what is the BROADCAST address of its subnet? Answer as a dotted address only.",
        s"""{"class":"subnet","address":"$host","prefix":$prefix,"ask":{"what":"the broadcast address",""" +
          """"kind":{"t":"Choice","options":[]}},"unused":[]}""")
    assertEquals(subnet("10.253.49.106", 23), Right("10.253.49.255"))
    assertEquals(subnet("10.254.210.216", 26), Right("10.254.210.255"))
    assertEquals(subnet("10.86.77.234", 22), Right("10.86.79.255"))

  test("subnet: how many hosts a prefix has needs no address, and none is told"):
    def hosts(prose: String, address: String, what: String = "How many hosts fit in a /28", kind: String = "Count") =
      val json = s"""{"class":"subnet","address":"$address","prefix":28,"ask":{"what":"$what",""" +
        s""""kind":{"t":"$kind"}},"unused":[]}"""
      val p = ModelJson.decode(json).fold(e => fail(e), identity)
      Validate.check(p, prose) match
        case Nil => Solve(p).map(s => s.answer.toString -> s.facts.mkString)
        case is => Left(is.mkString("; "))
    val free = hosts("How many hosts fit in a /28?", "0.0.0.0")
    assertEquals(free, Right("14" -> "mask 255.255.255.240, 14 usable host(s)"))
    // an address the task does state is still held as stated
    assert(hosts("How many hosts fit in 10.1.2.0/28?", "10.1.3.0").isLeft)
    assertEquals(hosts("How many hosts fit in 10.1.2.0/28?", "10.1.2.0").map(_._1), Right("14"))
    assert(run("What is the broadcast address of a /28?", """{"class":"subnet","address":"10.0.0.0","prefix":28,""" +
      """"ask":{"what":"the broadcast address","kind":{"t":"Choice","options":[]}},"unused":[]}""").isLeft)

  test("loan: the equal monthly payment, when it is what is asked"):
    def loan(rate: String, pay: String, what: String, oneOffs: String = "") =
      run(s"A loan of 12000 at ${(BigDecimal(rate) * 100).bigDecimal.stripTrailingZeros.toPlainString}% a year for " +
        "24 months, 100 extra after month 3. " + (if pay == "0" then "" else s"I pay $pay a month. ") + "What is it?",
        s"""{"class":"loan","principal":"12000","rates":[{"fromMonth":1,"annualRate":$rate}],""" +
          s""""monthlyPayment":"$pay","oneOffs":[$oneOffs],"months":24,"ask":{"what":"$what",""" +
          """"kind":{"t":"Quantity","unit":"money","relTolerance":0}},"unused":[{"text":"100 extra after month 3","why":"asked about apart from it"}]}""")
    assertEquals(loan("0.06", "0", "monthly payment"), Right("531.85"))
    assertEquals(loan("0", "0", "What do I pay a month?"), Right("500"))
    // the payment found leaves nothing owed but the cents it was rounded by
    val Right(left) = loan("0.06", "531.85", "the balance left at the end"): @unchecked
    assert(BigDecimal(left).abs < 1, left)
    assert(loan("0.06", "531.85", "monthly payment").isLeft)
    assert(loan("0.06", "0", "monthly payment", """{"month":3,"amount":"100","afterRegular":true}""").isLeft)
    assert(loan("0.06", "0", "net present value").isLeft)

  test("modpow: the three benchmark powers"):
    def mod(b: Int, e: Int, m: Int) = run(s"What is $b^$e mod $m ? Answer with the number only.",
      s"""{"class":"mod-pow","base":$b,"exponent":$e,"modulus":$m,"ask":{"what":"the remainder",""" +
        """"kind":{"t":"Count"}},"unused":[]}""")
    assertEquals(mod(28, 36, 13), Right("1"))
    assertEquals(mod(23, 360, 7), Right("1"))
    assertEquals(mod(16, 2000, 11), Right("1"))
    assertEquals(mod(3, 5, 7), Right("5"))

  // ---- beam, projectile, memory hierarchy, genetics, and the circuit's labels (tasks1: the agentic path's slowest) --

  private def close(got: Either[String, String], want: Double, tol: Double = 0.005): Unit =
    got match
      case Right(v) => assert(Math.abs(v.toDouble - want) <= tol * Math.abs(want), s"$v, wanted $want")
      case Left(why) => fail(why)

  private def askQ(what: String, unit: String) =
    s""""ask":{"what":"$what","kind":{"t":"Quantity","unit":"$unit","relTolerance":0.02}},""" +
      """"unused":[{"text":"2%","why":"the tolerance of the answer"}]"""

  test("circuit: the writer's own labels (V1, top, mid) are not refused; the current is given in mA"):
    val prose = "A 5 V source drives resistor R1 = 100 ohm in series with a parallel group of 470, 680, 470 ohm. " +
      "What " +
      "current flows from the source, in mA? Answer with the number, 2 significant digits are enough."
    val json = """{"class":"circuit","parts":[{"name":"V1","kind":"Source","value":"5 V","between":{"a":"top","b":"ground"}},""" +
      """{"name":"R1","kind":"Resistor","value":"100 ohm","between":{"a":"top","b":"mid"}},""" +
      """{"name":"R2","kind":"Resistor","value":"470 ohm","between":{"a":"mid","b":"ground"}},""" +
      """{"name":"R3","kind":"Resistor","value":"680 ohm","between":{"a":"mid","b":"ground"}},""" +
      """{"name":"R4","kind":"Resistor","value":"470 ohm","between":{"a":"mid","b":"ground"}}],"ground":"ground",""" +
      askQ("What current flows from the source, in mA?", "mA").replace("2%", "2") + "}"
    close(run(prose, json), 18.20533227218464)

  test("beam: the mid-span deflection of the three benchmark beams, in mm"):
    def beam(l: String, p: String, w: String, h: String, e: String) =
      val prose = s"A simply supported beam of length $l m carries a point load of $p N at mid-span. Rectangular " +
        s"section " +
        s"$w mm wide, $h mm high (bending about the horizontal axis), E = $e GPa. Maximum deflection in mm? Answer " +
          s"with the " +
        "number (2% tolerance)."
      run(prose, s"""{"class":"beam","length":"$l m","load":"$p N","width":"$w mm",""" +
        s""""height":"$h mm","modulus":"$e GPa",""" +
        askQ("maximum deflection", "mm") + "}")
    close(beam("3", "1000", "20", "40", "70"), 75.33482142857143)
    close(beam("1", "2000", "20", "60", "200"), 0.5787037037037037)
    close(beam("1.5000", "1000", "30", "120", "70"), 0.23251488095238093)

  test("projectile: the highest point and the range of the three benchmark throws"):
    def throwIt(v: Int, deg: Int, h: Int, asks: String, what: String) =
      val prose = s"A ball is thrown at $v m/s at $deg degrees above the horizontal from a height of $h m. Ignore " +
        s"air " +
        s"resistance, g = 9.81 m/s^2. What is the $asks, in m? Answer with the number (2% tolerance)."
      run(prose, s"""{"class":"projectile","speed":"$v m/s","angleDegrees":$deg,"height":"$h m",""" +
        """"gravity":"9.81 m/s^2",""" +
        askQ(what, "m") + "}")
    close(throwIt(25, 30, 0, "maximum height above the ground", "maximum height above the ground"), 7.963812436289497)
    close(throwIt(20, 60, 10, "maximum height above the ground", "maximum height above the ground"), 25.290519877675838)
    close(throwIt(30, 60, 20, "horizontal distance travelled until it hits the ground", "horizontal distance"),
      89.68172821052282)

  test("projectile: the Earth's gravity need not be stated; another place's, or any other value, must be"):
    def throwIt(prose: String, g: String) = run(prose, """{"class":"projectile","speed":"20 m/s","angleDegrees":60,""" +
      s""""height":"10 m","gravity":"$g",""" + askQ("maximum height above the ground", "m") + "}")
    val thrown = "A ball is thrown at 20 m/s at 60 degrees from a height of 10 m. How high does it get?"
    close(throwIt(thrown, "9.81 m/s^2"), 25.290519877675838)
    close(throwIt(thrown, "9.8 m/s^2"), 25.306122448979593)
    assert(throwIt(thrown, "1.62 m/s^2").isLeft)
    assert(throwIt(thrown + " It is on the Moon.", "9.81 m/s^2").isLeft)
    assert(throwIt("На Луне: " + thrown, "9.81 m/s^2").isLeft)
    assert(throwIt(thrown + " Gravity there is weaker.", "9.81 m/s^2").isLeft)

  test("projectile: the gravity of the one place named need not be stated; of two places, or another's, it must be"):
    def throwIt(prose: String, g: String) = run(prose, """{"class":"projectile","speed":"20 m/s","angleDegrees":60,""" +
      s""""height":"10 m","gravity":"$g",""" + askQ("maximum height above the ground", "m") + "}")
    val thrown = "A ball is thrown at 20 m/s at 60 degrees from a height of 10 m. How high does it get?"
    val moon = 10 + 300 / (2 * 1.62)
    for where <- List("On the Moon: ", "На Луне: ", "На Місяці: ", "Na Księżycu: ") do
      close(throwIt(where + thrown, "1.62 m/s^2"), moon)
    close(throwIt("На Марсе: " + thrown, "3.71 m/s^2"), 10 + 300 / (2 * 3.71))
    assert(throwIt("С валуна: " + thrown, "1.62 m/s^2").isLeft)   // a boulder is not the Moon
    assert(throwIt("On Mars: " + thrown, "1.62 m/s^2").isLeft)
    assert(throwIt("On Jupiter: " + thrown, "24.79 m/s^2").isLeft)
    assert(throwIt("On the Moon: " + thrown + " And on Mars?", "1.62 m/s^2").isLeft)
    assert(throwIt("On the Moon: " + thrown + " How much more than on Earth?", "1.62 m/s^2").isLeft)
    assert(throwIt("On the Moon, gravity weaker still: " + thrown, "1.62 m/s^2").isLeft)

  test("memory hierarchy: the average access time of the three benchmark hierarchies, in ns"):
    val prose3 = "A memory hierarchy: L1 (hit 0.9500, 1 ns), L2 (hit 0.6000, 12 ns), L3 (hit 0.9000, 30 ns), memory " +
      "(80 " +
      "ns). A miss goes on to the next level; each level's time is paid whenever it is accessed. Average memory " +
        "access time " +
      "in ns? Answer with the number (1% tolerance)."
    val json3 = """{"class":"memory-hierarchy","levels":[{"name":"L1","hitRate":0.95,"time":"1 ns"},""" +
      """{"name":"L2","hitRate":0.6,"time":"12 ns"},{"name":"L3","hitRate":0.9,"time":"30 ns"}],"memoryTime":"80 ns",""" +
      askQ("average memory access time", "ns").replace("2%", "1%") + "}"
    close(run(prose3, json3), 2.36)
    val prose1 = "A memory hierarchy: an L1 cache (hit rate 0.9000, 2 ns) then main memory (80 ns). A miss goes on " +
      "to the " +
      "next level; each level's time is paid whenever it is accessed. Average memory access time in ns? Answer with " +
        "the " +
      "number (1% tolerance)."
    close(run(prose1, """{"class":"memory-hierarchy","levels":[{"name":"L1","hitRate":0.9,"time":"2 ns"}],""" +
      """"memoryTime":"80 ns",""" + askQ("average memory access time", "ns").replace("2%", "1%") + "}"), 10.0)

  test("genetics: exactly k of n AaBb x AaBb offspring dominant for both traits"):
    def cross(n: Int, k: Int) =
      val prose = s"Two AaBb parents (independent genes, A and B each completely dominant) have $n offspring. What " +
        s"is the " +
        s"probability that EXACTLY $k of them show the dominant phenotype for BOTH traits? Answer as a decimal (1% " +
          s"tolerance)."
      run(prose, s"""{"class":"genetics","parent1":"AaBb","parent2":"AaBb",""" +
        """"phenotype":[{"gene":"A","dominant":true},""" +
        s"""{"gene":"B","dominant":true}],"offspring":$n,"count":$k,"atLeast":false,""" +
        """"ask":{"what":"probability","kind":{"t":"Count"}},""" +
        """"unused":[{"text":"1%","why":"the tolerance of the answer"}]}""")
    close(cross(3, 1), 0.322998046875)
    close(cross(4, 2), 0.363372802734375)
    close(cross(5, 5), 0.056313514709472656)
