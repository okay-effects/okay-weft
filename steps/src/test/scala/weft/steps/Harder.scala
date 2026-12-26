package weft.steps

import Bench.Case
import scala.util.Random

/** CANDIDATES FOR TASKS THE MODEL ALONE GETS WRONG: more conditions that hang together, more to go through than one
 * writes down. Random numbers by seed; the answers by going through all of it here. Yes is 1, no is 0 */
object Harder:
  private def r(a: Int, b: Int) = (a to b).toList
  private def pick(rnd: Random, a: Int, b: Int) = a + rnd.nextInt(b - a + 1)
  private def draw[A](make: => A)(ok: A => Boolean): A = Iterator.continually(make).find(ok).get

  private type Family = (String, Random => (String, List[List[Int]]))
  private val families: List[Family] = List(
    // who tells the truth: what is said is true exactly when the one who says it is truthful
    "liars" -> (rnd =>
      val names = List("Ann", "Ben", "Cleo", "Dan", "Eve")
      def said(i: Int): (String, List[Int] => Boolean) =
        val List(x, y) = rnd.shuffle(r(0, 4).filter(_ != i)).take(2)
        val k = pick(rnd, 1, 4)
        rnd.nextInt(5) match
          case 0 => s"exactly $k of the five of us are liars" -> (v => v.count(_ == 0) == k)
          case 1 => s"at least $k of the five of us are truthful" -> (v => v.sum >= k)
          case 2 => s"${names(x)} and ${names(y)} are of the same kind" -> (v => v(x) == v(y))
          case 3 => s"${names(x)} is a liar or ${names(y)} is a liar, or both" -> (v => v(x) == 0 || v(y) == 0)
          case _ => s"if ${names(x)} is truthful, then ${names(y)} is a liar" -> (v => v(x) == 0 || v(y) == 0)
      val all = r(0, 31).map(n => r(0, 4).map(i => n >> (4 - i) & 1))
      val (words, answers) = draw {
        val s = r(0, 4).map(said)
        (s.map(_._1), all.filter(v => r(0, 4).forall(i => s(i)._2(v) == (v(i) == 1))))
      }((w, a) => w.distinct.length == 5 && a.nonEmpty && a.length <= 3)
      s"Each of five islanders is either truthful (everything they say is true) or a liar (everything they say is " +
        s"false). ${names.zip(words).map((n, w) => s"$n says: \"$w\".").mkString(" ")} Who is truthful and who is a " +
        "liar? Write 1 for truthful and 0 for a liar, in the order Ann, Ben, Cleo, Dan, Eve. Give every possibility." ->
        answers
    ),
    // one thing divisible, is the other: by residues
    "implies" -> (rnd =>
      val yes = rnd.nextBoolean()
      val (m, k, a, b, c, d) = draw((pick(rnd, 6, 24), pick(rnd, 6, 24), pick(rnd, 2, 19), pick(rnd, 2, 19),
        pick(rnd, 2, 19), pick(rnd, 2, 19))) { (m, k, a, b, c, d) =>
        val n = m * k
        (a, b) != (c, d) && !(c % k == 0 && d % k == 0) &&
        r(0, n - 1).forall(x => r(0, n - 1).forall(y => (a * x + b * y) % m != 0 || (c * x + d * y) % k == 0)) == yes
      }
      s"For two integers, $a times the first plus $b times the second is divisible by $m. Must $c times the first " +
        s"plus $d times the second then be divisible by $k?" -> List(List(if yes then 1 else 0))
    ),
    // any real amounts, three limits: the best is a corner
    "mix" -> (rnd =>
      val (use, have, gain, best) = draw {
        val use = List.fill(3)(List.fill(3)(pick(rnd, 1, 9)))
        val have = List.fill(3)(pick(rnd, 30, 120)); val gain = List.fill(3)(pick(rnd, 5, 30))
        (use, have, gain, corner(use, have, gain))
      }((_, _, _, best) => best.isDefined)
      def of(i: Int) = s"${use(0)(i)} kg of oil, ${use(1)(i)} kg of wax and ${use(2)(i)} kg of dye"
      s"A factory makes red, green and blue paste, any amounts of each, not only whole ones. A litre of red takes " +
        s"${of(0)}; a litre of green ${of(1)}; a litre of blue ${of(2)}. There are ${have(0)} kg of oil, ${have(1)} " +
        s"kg of wax and ${have(2)} kg of dye. A litre of red brings ${gain(0)} euro, of green ${gain(1)} euro, of " +
        s"blue ${gain(2)} euro. What is the largest number of euro the factory can earn?" -> List(List(best.get))
    ),
    // whole chests of four kinds, a rule between two of them
    "cargo" -> (rnd =>
      val w = List.fill(4)(pick(rnd, 4, 14)); val v = List.fill(4)(pick(rnd, 3, 12))
      val p = w.map(_ * 2 + pick(rnd, 0, 9))
      val (cw, cv, n) = (pick(rnd, 60, 95), pick(rnd, 55, 90), pick(rnd, 7, 10))
      val best = (for
        a <- r(0, n); b <- r(0, n - a); c <- r(0, n - a - b); d <- r(0, n - a - b - c)
        if w(0) * a + w(1) * b + w(2) * c + w(3) * d <= cw && v(0) * a + v(1) * b + v(2) * c + v(3) * d <= cv
        if a == 0 || d >= 2
      yield p(0) * a + p(1) * b + p(2) * c + p(3) * d).max
      def of(i: Int) = s"weighs ${w(i)} kg, fills ${v(i)} litres and brings ${p(i)} euro"
      s"A boat takes at most $cw kg, at most $cv litres and at most $n chests. A chest of tea ${of(0)}; a chest of " +
        s"silk ${of(1)}; a chest of jade ${of(2)}; a chest of salt ${of(3)}. If there is any tea on board, there " +
        "must be at least 2 chests of salt. What is the largest number of euro one trip can bring, with whole " +
        "chests?" ->
        List(List(best))
    ),
    // places in a race
    "places" -> (rnd =>
      val names = List("Ann", "Ben", "Cleo", "Dan", "Eve", "Finn")
      def told(s: List[Int]): (String, List[Int] => Boolean) =
        val List(x, y, z) = rnd.shuffle(r(0, 5)).take(3)
        val d = math.abs(s(x) - s(y))
        rnd.nextInt(4) match
          case 0 => s"there are exactly ${d - 1} runners between ${names(x)} and ${names(y)}" ->
              (v => math.abs(v(x) - v(y)) == d)
          case 1 =>
            val (f, l) = if s(x) < s(y) then (x, y) else (y, x)
            s"${names(f)} finished before ${names(l)}" -> (v => v(f) < v(l))
          case 2 => s"the places of ${names(x)} and ${names(y)} add up to ${s(x) + s(y)}" ->
              (v => v(x) + v(y) == s(x) + s(y))
          case _ =>
            val between = (s(x) < s(z)) == (s(z) < s(y))
            s"${names(z)} finished ${if between then "" else "not "}between ${names(x)} and ${names(y)}" ->
              (v => ((v(x) < v(z)) == (v(z) < v(y))) == between)
      val (words, answers) = draw {
        val s = rnd.shuffle(r(1, 6)); val t = List.fill(4)(told(s))
        (t.map(_._1), r(1, 6).permutations.filter(v => t.forall(_._2(v))).toList)
      }((w, a) => w.distinct.length == 4 && a.length >= 2 && a.length <= 5)
      s"Six runners, Ann, Ben, Cleo, Dan, Eve and Finn, finished a race in places 1 to 6, no two together. It is " +
        s"known that ${words.mkString("; ")}. Which place did each take, in the order Ann, Ben, Cleo, Dan, Eve, " +
        "Finn? Give every possibility." -> answers.sortBy(_.mkString)
    ),
    // remainders of two numbers, of different divisors, joined in a product
    "residues" -> (rnd =>
      val (m, a, n, b, k, q, all) = draw {
        val (m, n, q, k) = (pick(rnd, 4, 12), pick(rnd, 4, 12), pick(rnd, 6, 15), pick(rnd, 1, 5))
        val (a, b) = (pick(rnd, 1, m - 1), pick(rnd, 1, n - 1))
        val of =
          for x <- r(0, m * q - 1) if x % m == a; y <- r(0, n * q - 1) if y % n == b yield (x * y + k * x * x) % q
        (m, a, n, b, k, q, of.distinct.sorted)
      }(t => t._7.length >= 2 && t._7.length <= 5)
      s"One integer leaves the remainder $a when divided by $m, another leaves the remainder $b when divided by $n. " +
        s"The product of the two plus $k times the square of the first is divided by $q. What remainder can be left? " +
        "Give every possibility." -> all.map(List(_))
    ),
    // what goes from hand to hand, told forwards, asked backwards
    "hands" -> (rnd =>
      val names = List("Ann", "Ben", "Cleo")
      val (from, words, end) = draw {
        val start = List.fill(3)(pick(rnd, 20, 150))
        val part = Map(2 -> "half", 3 -> "a third", 4 -> "a quarter", 5 -> "a fifth")
        val first = (start, List.empty[String], true)
        val (last, said, ok) = r(1, 5).foldLeft(first) { case ((h, said, ok), _) =>
          val List(x, y, _) = rnd.shuffle(r(0, 2)); val k = pick(rnd, 2, 5); val more = pick(rnd, 1, 6)
          val gives = h(x) / k + more
          (h.updated(x, h(x) - gives).updated(y, h(y) + gives),
            said :+ s"${names(x)} gives ${names(y)} ${part(k)} of what ${names(x)} has at that moment, and $more more",
            ok && h(x) % k == 0 && gives < h(x))
        }
        (if ok then start else Nil, said, last)
      }((s, _, _) => s.nonEmpty)
      s"Ann, Ben and Cleo have some marbles each. ${words.head}. Then ${words.tail.mkString(". Then ")}. Now Ann has " +
        s"${end(0)} marbles, Ben ${end(1)} and Cleo ${end(2)}. How many had each at the start: Ann, Ben, Cleo?" ->
        List(from)
    ),
    // three groups in one: how many can be in exactly two
    "overlap" -> (rnd =>
      val (n, a, b, c, d) = draw((pick(rnd, 24, 45), pick(rnd, 9, 34), pick(rnd, 9, 34), pick(rnd, 9, 34),
        pick(rnd, 2, 6)))((n, a, b, c, d) => a < n && b < n && c < n && a + b + c >= n && twos(n, a, b, c, d).nonEmpty)
      s"Of $n guests, $a speak Polish, $b speak Czech and $c speak Greek. Everyone speaks at least one of the three, " +
        s"and at least $d speak all three. What is the largest number of guests who can speak exactly two of them?" ->
        List(List(twos(n, a, b, c, d).max))
    )
  )

  private[steps] def twos(n: Int, a: Int, b: Int, c: Int, d: Int): List[Int] =
    for
      t <- r(d, a.min(b).min(c)); ab <- r(0, a.min(b) - t); ac <- r(0, (a - t - ab).min(c - t)); bc <- r(0, b.min(c) - t)
      if ab + bc + t <= b && ac + bc + t <= c && a + b + c - ab - ac - bc - 2 * t == n
    yield ab + ac + bc

  /** the largest gain, if it is whole and no gain of a corner with one paste alone: corners by Cramer's rule */
  private def corner(use: List[List[Int]], have: List[Int], gain: List[Int]): Option[Int] =
    val planes = use.zip(have) ++ r(0, 2).map(i => (r(0, 2).map(j => if i == j then -1 else 0), 0))
    def det(m: List[List[Int]]): Long =
      val List(x, y, z) = m.map(_.map(_.toLong))
      x(0) * (y(1) * z(2) - y(2) * z(1)) - x(1) * (y(0) * z(2) - y(2) * z(0)) + x(2) * (y(0) * z(1) - y(1) * z(0))
    val corners = planes.combinations(3).toList.flatMap { ps =>
      val d = det(ps.map(_._1))
      Option.when(d != 0) {
        val s = if d < 0 then -1 else 1
        (r(0, 2).map(j => s * det(ps.map((row, h) => row.updated(j, h)))), s * d)
      }
    }.filter((x, d) => planes.forall((row, h) => row.zip(x).map(_ * _).sum <= h * d))
    val worth = corners.map((x, d) => (x.zip(gain).map(_ * _).sum, d, x.count(_ != 0)))
    val top = worth.reduce((p, q) => if p._1 * q._2 >= q._1 * p._2 then p else q)
    Option.when(top._1 % top._2 == 0 && top._3 >= 2)((top._1 / top._2).toInt)

  def cases(seed: Int, each: Int): List[Case] =
    val rnd = Random(seed)
    for i <- r(1, each); (name, make) <- families yield
      val (text, answers) = make(rnd)
      Case(s"$name-$i", text, () => answers)
