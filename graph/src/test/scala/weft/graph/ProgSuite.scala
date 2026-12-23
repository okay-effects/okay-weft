package weft.graph

class ProgSuite extends munit.FunSuite:
  private def val_(src: String): String = Prog.run(src).fold(e => s"ERROR: $e", d => Prog.show(d.value))

  test("arithmetic is exact: big integers, floor division, modulo of negatives, powers") {
    assertEquals(val_("2**100"), "1267650600228229401496703205376")
    assertEquals(val_("(-7) // 2"), "-4")
    assertEquals(val_("(-7) % 3"), "2")
    assertEquals(val_("pow(23, 360, 7)"), "1")
    assertEquals(val_("7 / 2"), "3.5")
  }

  test("loops, conditionals, functions, answer and the last expression") {
    assertEquals(val_("x = 0\nfor i in range(10):\n    if i % 2 == 0:\n        x += i\nanswer = x"), "20")
    assertEquals(val_("def f(n):\n    return 1 if n < 2 else n * f(n - 1)\nf(20)"), "2432902008176640000")
    assertEquals(val_("x = 64\nfor _ in range(22):\n    if x % 2 == 0:\n        x = x // 2\n    else:\n        x = x * 5 + 1\nprint(x)"), "3")
    assertEquals(val_("i = 0\nwhile True:\n    i += 3\n    if i > 10: break\ni"), "12")
  }

  test("the loop-count and counting tasks") {
    val expected = (for i <- 0 until 16; j <- i until 16 if (i + j) % 4 == 2 yield 1).sum
    assertEquals(val_("count = 0\nfor i in range(0, 16):\n    for j in range(i, 16):\n        if (i + j) % 4 == 2:\n            count += 1\ncount"), expected.toString)
  }

  test("comprehensions, sorting, dictionaries, sets, slicing, strings") {
    assertEquals(val_("sum([x * x for x in range(1, 11) if x % 2])"), "165")
    assertEquals(val_("sorted([3, 1, 2], reverse=True)"), "[3, 2, 1]")
    assertEquals(val_("d = {}\nfor w in 'a b a c a b'.split():\n    d[w] = d.get(w, 0) + 1\nd"), "{'a': 3, 'b': 2, 'c': 1}")
    assertEquals(val_("len({x % 5 for x in range(100)})"), "5")
    assertEquals(val_("[1, 2, 3, 4, 5][1:4]"), "[2, 3, 4]")
    assertEquals(val_("'-'.join(['a', 'b'])"), "a-b")
    assertEquals(val_("xs = []\nxs.append(3)\nxs.append(4)\nxs"), "[3, 4]")
  }

  test("itertools, math, fractions") {
    assertEquals(val_("len(list(permutations(range(5))))"), "120")
    assertEquals(val_("len(list(combinations(range(6), 3)))"), "20")
    assertEquals(val_("from math import comb\ncomb(10, 3)"), "120")
    assertEquals(val_("math.sqrt(16)"), "4.0")
    assertEquals(val_("Fraction(1, 3) + Fraction(1, 6)"), "1/2")
    assertEquals(val_("from fractions import Fraction\nFraction(3, 4) * 2"), "3/2")
  }

  test("a hash table with linear probing, written as a program") {
    val src =
      """size = 19
        |table = [None] * size
        |last = None
        |for k in [886, 321, 133, 883, 89, 901, 145, 102, 728, 616, 556]:
        |    i = k % size
        |    while table[i] is not None:
        |        i = (i + 1) % size
        |    table[i] = k
        |    last = i
        |answer = last""".stripMargin
    assert(Prog.run(src).isRight, Prog.run(src).toString)
  }

  test("errors are said, and a program that runs too long is stopped") {
    assert(val_("1 / 0").startsWith("ERROR"))
    assert(val_("x = ").startsWith("ERROR"))
    assert(val_("while True:\n    pass").contains("out of steps"))
    assert(val_("y").contains("not defined"))
  }

  test("the values the programs are given") {
    assertEquals(Prog.run("a * b", Map("a" -> Prog.I(6), "b" -> Prog.I(7))).map(d => Prog.show(d.value)), Right("42"))
  }

  test("a physics program ending in significant-digit rounding") {
    val head = "R2 = 470.0\nR3 = 680.0\nR4 = 470.0\nR1 = 100.0\nRp = 1.0 / (1.0/R2 + 1.0/R3 + 1.0/R4)\nI = 5.0 / (R1 + Rp) * 1000\n"
    assertEquals(val_(head + "answer = round(I, 2 - int(math.floor(math.log10(abs(I)))) - 1)"), "18.0")
    assertEquals(val_(head + "answer = float(f'{I:.2g}')"), "18.0")
    assertEquals(val_(head + "answer = float('%.2g' % I)"), "18.0")
    assertEquals(val_(head + "print(f'{I:.2f}')"), "18.21")
    assertEquals(val_(head + "answer = I"), "18.20533227218464")
  }

  test("f-strings, format specs and printf") {
    assertEquals(val_("x = 1234.5678\nf'{x:.2f}|{x:,.1f}|{x:.3g}|{x:e}|{3:03d}'"), "1234.57|1,234.6|1.23e+03|1.234568e+03|003")
    assertEquals(val_("'%d items at %.2f' % (3, 2.5)"), "3 items at 2.50")
    assertEquals(val_("f'{1 + 2} and {{x}}'"), "3 and {x}")
  }

  test("the usual ways a small model rounds to significant digits") {
    val head = "import math\nI = 18.20533227218464\n"
    val idioms = List(
      "answer = round(I, -int(math.floor(math.log10(abs(I)))) + 1)",
      "answer = float(f'{I:.2g}')",
      "answer = float('%.2g' % I)",
      "from math import floor, log10\nanswer = round(I, 1 - int(floor(log10(abs(I)))))",
      "answer = round(I, 2)",
      "answer = float(format(I, '.2g'))",
      "answer = math.floor(I * 10 + 0.5) / 10",
      "answer = round(I)")
    idioms.foreach { i =>
      val r = val_(head + i)
      assert(!r.startsWith("ERROR") && r.toDouble > 17.9 && r.toDouble < 18.3, s"$i -> $r")
    }
  }

  test("a brute-force count over itertools.product runs within the fuel") {
    val src = "import itertools\ncount = 0\nfor seq in itertools.product(range(1, 6), repeat=6):\n    if sum(seq) == 14:\n        valid = True\n        for i in range(5):\n            if seq[i] == seq[i+1]:\n                valid = False\n                break\n        if valid:\n            count += 1\nanswer = count\n"

    assertEquals(Prog.run(src).map(d => Prog.show(d.value)), Right("276"))
  }

  test("assert: silent when true, a runtime error with its message when false") {
    assertEquals(Prog.run("x = 3\nassert x == 3, f\"bad {x}\"\nanswer = x\n").map(d => Prog.show(d.value)), Right("3"))
    val r = Prog.run("x = 4\nassert x == 3, f\"bad {x}\"\nanswer = x\n")
    assert(r.isLeft && r.left.exists(_.contains("assertion failed: bad 4")), r.toString)
  }

  test("the counting-L2 brute force (6^8 sequences) finishes, and how long it takes") {
    val src = "import itertools\ncount = 0\nfor seq in itertools.product(range(1, 7), repeat=8):\n    if sum(seq) == 20:\n        valid = True\n        for i in range(7):\n            if seq[i] == seq[i+1]:\n                valid = False\n                break\n        if valid:\n            count += 1\nanswer = count\n"
    val t0 = System.nanoTime()
    val r = Prog.execute(src, Map.empty, 200_000_000L, 120_000L)
    println(f"[brute 6^8] ${(System.nanoTime() - t0) / 1e9}%.1f s: ${r.map(d => Prog.show(d._1) + " steps " + d._3)}")
    assertEquals(r.map(d => Prog.show(d._1)), Right("6806"))
  }

  test("grouping as a model writes it: a method as a key, defaultdict, Counter (tq1 groupby: every query failed)") {
    val rows = "rows = [('S', 3), ('N', 5), ('S', 4), ('E', 1)]\n"
    assertEquals(val_(rows + "t = {}\nfor g, a in rows:\n    t[g] = t.get(g, 0) + a\nanswer = max(t, key=t.get)"), "S")
    assertEquals(val_(rows + "from collections import defaultdict\nt = defaultdict(int)\nfor g, a in rows:\n    t[g] += a\nanswer = t['S']"), "7")
    assertEquals(val_(rows + "import collections\nt = collections.defaultdict(list)\nfor g, a in rows:\n    t[g].append(a)\nanswer = len(t)"), "3")
    assertEquals(val_(rows + "from collections import Counter\nc = Counter(g for g, _ in rows)\nanswer = c.most_common(1)[0][0]"), "S")
    assertEquals(val_("from collections import Counter\nc = Counter()\nc['x'] += 2\nanswer = c['x'] + c['y']"), "2")
  }

  test("an object changed in an inner scope is changed where it lives (a comprehension, a function)") {
    assertEquals(val_("t = {}\n[t.update({k: k * k}) for k in range(3)]\nanswer = len(t)"), "3")
    assertEquals(val_("xs = []\ndef add(v):\n    xs.append(v)\nadd(1)\nadd(2)\nanswer = sum(xs)"), "3")
    assertEquals(val_("t = {}\ndef put(k):\n    t[k] = 1\nput('a')\nanswer = len(t)"), "1")
    assertEquals(val_("x = 1\ndef f():\n    x = 5\n    return x\nf()\nanswer = x"), "1")
  }

  test("a source that ends inside a bracket is a parse error, not a crash") {
    for src <- List("answer = sum(", "answer = [1, 2", "answer = max(set(r for r in rows), key=lambda g: sum(g)")
    do assert(val_(src).startsWith("ERROR"), src)
    assert(Prog.parse("answer = sum(").isLeft)
  }

  // expected: CPython 3's own output
  test("printed as Python prints: a dict in its own order, floats, `end`, a line begun and ended by two prints") {
    def out(src: String) = Prog.run(src).map(_.printed)
    assertEquals(out("d = {}\nfor k in 'fedcba': d[k] = 1\nprint(d)"),
      Right("{'f': 1, 'e': 1, 'd': 1, 'c': 1, 'b': 1, 'a': 1}"))
    assertEquals(out("print(1/3, 1e-7, 2e16, 0.1+0.2, 5/2, 1e22, 0.0001, 1.5e-5, 123456789.0, 1e15, -0.0)"),
      Right("0.3333333333333333 1e-07 2e+16 0.30000000000000004 2.5 1e+22 0.0001 1.5e-05 123456789.0 1000000000000000.0 -0.0"))
    assertEquals(out("for i in range(3): print(i, end=' ')\nprint('x', 2, sep='-')\nprint(5, end='')"), Right("0 1 2 x-2\n5"))
    assertEquals(out("from collections import Counter\nprint(dict(Counter('mississippi')))"),
      Right("{'m': 1, 'i': 4, 's': 4, 'p': 2}"))
  }

  test("trace: the names at the end in the source's order, and how often each loop went round") {
    val t = Prog.trace("i = 1\nn = 0\nwhile i < 1000:\n    i = i + i // 7 + 1\n    n = n + 1\nprint(n)\n").toOption.get
    assertEquals(t.names.map((n, v) => n -> Prog.show(v)), Vector("i" -> "1051", "n" -> "40"))
    assertEquals((t.printed, t.passes), ("40", Vector("while" -> 40L)))
    assertEquals(Prog.trace("t = 0\nfor a in range(3):\n  for b in range(a):\n    t += b\nfor a in range(2): t += 1").map(_.passes),
      Right(Vector("for a (loop 1)" -> 3L, "for b" -> 3L, "for a (loop 3)" -> 2L)))
  }

  test("trace refuses where a change through one name would be seen through another, or a set's order is") {
    Vector("a=[1]\nb=a\nb.append(3)\nprint(a)", "g=[[0]*2]*2\ng[0][0]=1\nprint(g)", "def f(xs): xs.append(1)\nq=[]\nf(q)\nprint(q)",
      "rows=[]\nr=[]\nrows.append(r)\nr.append(5)\nprint(rows)", "def f(x, acc=[]):\n  acc.append(x)\n  return acc\nf(1)\nprint(f(2))",
      "a=[1]\nb=a\nb+=[2]\nprint(a)", "a={'k':[1]}\nx=a['k']\nx.append(2)\nprint(a)", "print({'b','a','c'})",
      "for x in {'b','a'}: print(x)", "print(list({3,1,2}))", "a=[[1]]\nb=list(a)\nb[0].append(2)\nprint(a)",
      "a=[[1],[2]]\nfor r in a: r.append(0)\nprint(a)")
      .foreach(p => assert(Prog.trace(p).isLeft, p))
  }

  test("trace takes what is only like that") {
    Vector("a=[1,2]\nb=a[:]\nb.append(3)\nprint(a,b)" -> "[1, 2] [1, 2, 3]",
      "rows=[]\nfor i in range(2):\n  row=[]\n  row.append(i)\n  rows.append(row)\nprint(rows)" -> "[[0], [1]]",
      "g=[[0]*2 for _ in range(2)]\ng[0][1]=5\nprint(g)" -> "[[0, 5], [0, 0]]",
      "a=[1]\nb=a\nb=[2]\nb.append(3)\nprint(a,b)" -> "[1] [2, 3]",
      "print(sorted({3,1,2}), len({1,2}))" -> "[1, 2, 3] 2",
      "def total(xs): return sum(xs)\nxs=[1,2]\nprint(total(xs))\nys=[5]\nys.append(1)\nprint(ys)" -> "3\n[5, 1]",
      "a=[1]\na+=[2]\nprint(a)" -> "[1, 2]").foreach((p, o) => assertEquals(Prog.trace(p).map(_.printed), Right(o), p))
  }

  // expected: CPython 3's own output
  test("dates: Python's `datetime` and `calendar`") {
    Vector(
      "from datetime import date, timedelta\nd = date(2026, 11, 20) + timedelta(days=45)\nprint(d, " +
        "d.strftime('%A, %d %B %Y'), d.weekday())" ->
        "2027-01-04 Monday, 04 January 2027 0",
      "import datetime\na = datetime.date(2026, 3, 3)\nb = datetime.date(2026, 10, 17)\n" +
        "print((b - a).days, b - a, a < b, a == b)" ->
        "228 228 days, 0:00:00 True False",
      "from datetime import datetime, timedelta\nt = datetime(2026, 12, 23, 22, 30) + timedelta(hours=3, " +
        "minutes=45)\nprint(t, f'{t:%H:%M}', t.isoformat(), t.date(), [t, t.date()])" ->
        ("2026-12-24 02:15:00 02:15 2026-12-24T02:15:00 2026-12-24 [datetime.datetime(2026, 12, 24, 2, 15), " +
        "datetime.date(2026, 12, 24)]"),
      "from datetime import datetime\na = datetime.strptime('09:15', '%H:%M')\n" +
        "b = datetime.strptime('17:40', '%H:%M')\nprint(b - a, (b - a).total_seconds() / 3600, " +
        "(a - b).days, a - b)" ->
        "8:25:00 8.416666666666666 -1 -1 day, 15:35:00",
      "import datetime as dt\nd = dt.datetime.strptime('March 5, 2027', '%B %d, %Y').date()\nprint(d, " +
        "d.replace(day=1), d.isoweekday(), d.toordinal())" ->
        "2027-03-05 2027-03-01 5 740045",
      "from datetime import timedelta\nt = sum([timedelta(minutes=50), timedelta(hours=1.5)], " +
        "timedelta())\nprint(t, t * 3, t / 2, t // timedelta(minutes=7), t / timedelta(hours=1), -t, [t, " +
        "timedelta(0)], abs(-t))" ->
        ("2:20:00 7:00:00 1:10:00 20 2.3333333333333335 -1 day, 21:40:00 [datetime.timedelta(seconds=8400), " +
        "datetime.timedelta(0)] 2:20:00"),
      "import calendar\nprint(calendar.isleap(2028), calendar.monthrange(2027, 2)[1], " +
        "calendar.day_name[0], calendar.month_name[12])" ->
        "True 28 Monday December",
      "from datetime import date, timedelta\nd = date(2026, 12, 23)\nn = 5\nwhile n > 0:\n" +
        "    d += timedelta(days=1)\n    if d.weekday() < 5: n -= 1\nprint(d)" ->
        "2026-12-30",
      "from datetime import date\nprint(max(date(2026, 1, 2), date(2025, 12, 31)), sorted([date(2026, 2, " +
        "1), date(2026, 1, 1)]), date.fromisoformat('2026-02-03'))" ->
        "2026-01-02 [datetime.date(2026, 1, 1), datetime.date(2026, 2, 1)] 2026-02-03",
      "import math as m, calendar as c\nprint(m.floor(2.5), c.isleap(1900))" ->
        "2 False",
      "from datetime import datetime\nprint(datetime(2026, 1, 2, 3, 4, 5, " +
        "60).strftime('%-d/%-m/%y %I:%M %p %j %a %b'), 'on %s' % datetime(2026, 1, 2))" ->
        "2/1/26 03:04 AM 002 Fri Jan on 2026-01-02 00:00:00")
      .foreach((p, o) => assertEquals(Prog.trace(p).map(_.printed), Right(o), p))
  }

  test("dates: today is this machine's; what is no date is refused; another language is not Python") {
    val today = java.time.LocalDate.now()
    val said = Prog.trace("from datetime import date, datetime\nprint(date.today())\nprint(datetime.now().date())")
      .map(_.printed)
    assert(Set(today, today.plusDays(-1)).exists(d => said == Right(s"$d\n$d")), said.toString)
    Vector("from datetime import date\nprint(date(2026, 2, 30))",
      "from datetime import date\nprint(date(2026, 1, 1) + 5)",
      "from datetime import date, datetime\nprint(date(2026, 1, 1) < datetime(2026, 1, 1))",
      "import java.time.LocalDate\nval d = LocalDate.of(2024, 1, 1)\nprintln(d.plusDays(45))", "print(1) print(2)")
      .foreach(p => assert(Prog.trace(p).isLeft, p))
    assertEquals(Prog.trace("val d = 1"), Left("invalid syntax at `d`"))
  }
