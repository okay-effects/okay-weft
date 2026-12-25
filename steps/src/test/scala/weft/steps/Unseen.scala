package weft.steps

import Bench.Case
import scala.util.Random

/** TASKS NOBODY HAS SEEN: families with random numbers, the answers by brute force; a seed is a set. The solver is not
 * to be mended on a set it is measured on: another seed is another set */
object Unseen:
  private def r(a: Int, b: Int) = (a to b).toList

  /** drawn until the number of answers is one a person would ask for */
  private def draw(rnd: Random, answers: Range)(make: Random => (String, List[List[Int]])): (String, List[List[Int]]) =
    Iterator.continually(make(rnd)).find((_, a) => answers.contains(a.length)).get

  private type Family = (String, Random => (String, List[List[Int]]))
  private def pick(rnd: Random, a: Int, b: Int) = a + rnd.nextInt(b - a + 1)

  private val families: List[Family] = List(
    "load" -> (rnd =>
      draw(rnd, 1 to 1) { rnd =>
        val w = List.fill(3)(pick(rnd, 4, 13)); val v = List.fill(3)(pick(rnd, 3, 12));
        val p = List.fill(3)(pick(rnd, 9, 29))
        val (cw, cv) = (pick(rnd, 45, 80), pick(rnd, 40, 75))
        val best = (for
          a <- r(0, 20); b <- r(0, 20); c <- r(0, 20)
          if w(0) * a + w(1) * b + w(2) * c <= cw && v(0) * a + v(1) * b + v(2) * c <= cv
        yield p(0) * a + p(1) * b + p(2) * c).max
        s"A boat takes at most $cw kg and $cv litres. A chest of tea weighs ${w(0)} kg, fills ${v(0)} litres and " +
          s"brings ${p(0)} euro; a chest of silk weighs ${w(1)} kg, fills ${v(1)} litres and brings ${p(1)} euro; a " +
          s"chest of salt weighs ${w(2)} kg, fills ${v(2)} litres and brings ${p(2)} euro. What is the largest " +
          "number of euro one trip can bring, with whole chests?" -> List(List(best))
      }
    ),
    "rows" -> (rnd =>
      draw(rnd, 0 to 4) { rnd =>
        val ms = Random(rnd.nextInt()).shuffle(List(6, 8, 9, 10, 12, 14, 15)).take(3)
        val secret = pick(rnd, 100, 2000)
        // one time in four a remainder is moved: such tasks may have no answer
        val rs =
          ms.map(secret % _).zipWithIndex.map((x, i) => if i == 0 && rnd.nextInt(4) == 0 then (x + 1) % ms(0) else x)
        val (lo, hi) = (100 * pick(rnd, 1, 8), 100 * pick(rnd, 10, 20))
        s"A parade has between $lo and $hi people. In rows of ${ms(0)}, ${rs(0)} are left over; in rows of ${ms(1)}, " +
          s"${rs(1)} are left over; in rows of ${ms(2)}, ${rs(2)} are left over. How many people are there? Give " +
          "every possibility; if there is none, say so." ->
            r(lo, hi).filter(n => ms.zip(rs).forall(n % _ == _)).map(List(_))
      }
    ),
    "coins" -> (rnd =>
      draw(rnd, 1 to 5) { rnd =>
        val k = Random(rnd.nextInt()).shuffle(List(2, 3, 5, 7, 8, 11, 13, 20)).take(4).sorted
        val (n, total) = (pick(rnd, 12, 22), pick(rnd, 70, 160))
        s"A box holds $n tokens worth $total points together. Each is worth ${k(0)}, ${k(1)}, ${k(2)} or ${k(3)} " +
          s"points, and there is at least one of each kind. How many are there of ${k(0)}, of ${k(1)}, of ${k(2)} " +
          s"and of ${k(3)} points? Give every possibility." ->
          (for
            a <- r(1, n); b <- r(1, n - a); c <- r(1, n - a - b); d = n - a - b - c
            if d >= 1 && k(0) * a + k(1) * b + k(2) * c + k(3) * d == total
          yield List(a, b, c, d))
      }
    ),
    "squares" -> (rnd =>
      draw(rnd, 2 to 5) { rnd =>
        val n = pick(rnd, 300, 3000)
        s"The squares of two positive integers add up to $n, and the first is not larger than the second. What are " +
          "the two numbers? Give every possibility." ->
          (for a <- r(1, 60); b <- r(a, 60) if a * a + b * b == n yield List(a, b))
      }
    ),
    "digits" -> (rnd =>
      draw(rnd, 1 to 6) { rnd =>
        val (m, d) = (pick(rnd, 11, 40), pick(rnd, 1, 5))
        s"A three-digit number is $m times the sum of its digits, and its largest digit is at least $d more than its " +
          "smallest digit, the units digit being the largest or equal to it. What are its hundreds, tens and units " +
          "digits? Give every possibility." ->
          (for
            h <- r(1, 9); t <- r(0, 9); u <- r(0, 9)
            if 100 * h + 10 * t + u == m * (h + t + u) && u >= h && u >= t && u - h.min(t) >= d
          yield List(h, t, u))
      }
    ),
    "stamps" -> (rnd =>
      draw(rnd, 1 to 1) { rnd =>
        val k = Random(rnd.nextInt()).shuffle(r(5, 19)).take(3).sorted
        val total = pick(rnd, 120, 260)
        val ns =
          for
            a <- r(0, 60); b <- r(0, 60); c <- r(0, 60) if k(0) * a + k(1) * b + k(2) * c == total
          yield a + b + c
        s"Stamps are sold at ${k(0)}, ${k(1)} and ${k(2)} cents. A letter needs exactly $total cents of stamps. What " +
          "is the smallest number of stamps that can be put on it?" -> (if ns.isEmpty then Nil else List(List(ns.min)))
      }
    ),
    "ages" -> (rnd =>
      draw(rnd, 2 to 4) { rnd =>
        val (a, b, c) = (pick(rnd, 1, 12), pick(rnd, 2, 15), pick(rnd, 2, 20))
        val (p, s) = (a * b * c, a + b + c)
        val more = pick(rnd, 0, 6)
        s"The ages of three cousins, in years, are positive integers. Multiplied they give $p, and added they are at " +
          s"least ${s - more} and at most $s. How old are they, from the youngest to the oldest (two or three may be " +
          "of one age)? Give every possibility." ->
          (for x <- r(1, s); y <- r(x, s); z <- r(y, s) if x * y * z == p && x + y + z <= s && x + y + z >= s - more
          yield List(x, y, z))
      }
    ),
    "tickets" -> (rnd =>
      draw(rnd, 0 to 5) { rnd =>
        val (p, q) = (pick(rnd, 6, 19), pick(rnd, 6, 19))
        val total = pick(rnd, 200, 500)
        val k = pick(rnd, 2, 3)
        s"Tickets cost $p euro for an adult and $q euro for a child. A group paid $total euro in all; there were " +
          s"more adults than children, but fewer than $k times as many. How many adults and how many children were " +
          "there? Give every possibility; if there is none, say so." ->
          (for a <- r(0, 90); c <- r(0, 90) if p * a + q * c == total && a > c && a < k * c yield List(a, c))
      }
    )
  )

  /** `each` tasks of every family, the families in turn */
  def cases(seed: Int, each: Int): List[Case] =
    val rnd = Random(seed)
    for i <- r(1, each); (name, make) <- families yield
      val (text, answers) = make(rnd)
      Case(s"$name-$i", text, () => answers)
