package weft.graph.loop

/** THE CLASSES ADDED FROM THE BENCHMARK'S SLOW AND WRONG TASKS (okay-orchestra hybrid39, 2026-12-18): assignment
 * (assignment-L3 answered wrong by the agentic fallback), subnet (subnet-L1: 862 s, 5812 tokens), modpow — each a model as
 * a writer would write it, validated against the task's own prose, then solved exactly */
class LoopClassesSuite extends munit.FunSuite:
  private def run(prose: String, json: String): Either[String, String] =
    ModelJson.decode(json).flatMap { p =>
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

  test("modpow: the three benchmark powers"):
    def mod(b: Int, e: Int, m: Int) = run(s"What is $b^$e mod $m ? Answer with the number only.",
      s"""{"class":"modpow","base":$b,"exponent":$e,"modulus":$m,"ask":{"what":"the remainder",""" +
        """"kind":{"t":"Count"}},"unused":[]}""")
    assertEquals(mod(28, 36, 13), Right("1"))
    assertEquals(mod(23, 360, 7), Right("1"))
    assertEquals(mod(16, 2000, 11), Right("1"))
    assertEquals(mod(3, 5, 7), Right("5"))
