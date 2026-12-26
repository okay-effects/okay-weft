package weft.steps

import Bench.Case
import scala.util.Random

/** TASKS TO REASON ABOUT: their unknowns have no bounds, or are not whole, so going through the values proves nothing.
 * Random numbers by seed, as in `Unseen`; each answer worked out here another way than the solver could take: by
 * residues, by a discriminant, by divisors. Yes is 1, no is 0 */
object Reasoned:
  private def r(a: Int, b: Int) = (a to b).toList
  private def pick(rnd: Random, a: Int, b: Int) = a + rnd.nextInt(b - a + 1)
  private def one(b: Boolean) = List(List(if b then 1 else 0))

  /** drawn until it is so: yes and no equally often, whatever the numbers favour */
  private def draw[A](make: => A)(ok: A => Boolean): A = Iterator.continually(make).find(ok).get

  private type Family = (String, Random => (String, List[List[Int]]))
  private val families: List[Family] = List(
    // a statement about every integer: by residues
    "always" -> (rnd =>
      val yes = rnd.nextBoolean()
      def holds(m: Int, a: Int, b: Int, c: Int) = r(0, m - 1).forall(n => (a * n * n * n + b * n * n + c * n) % m == 0)
      val (m, a, b, c) =
        draw((pick(rnd, 3, 8), pick(rnd, 1, 5), pick(rnd, 0, 9), pick(rnd, 1, 11)))((m, a, b, c) =>
          holds(m, a, b, c) == yes && !(a % m == 0 && b % m == 0 && c % m == 0))
      val square = if b == 0 then "" else s"$b times its square, plus "
      s"Take any integer. $a times its cube, plus $square$c times the integer itself, are added up. Is the sum " +
        s"always divisible by $m, whichever integer was taken?" -> one(yes)
    ),
    "never" -> (rnd =>
      val yes = rnd.nextBoolean()
      val (m, k, rest) = draw((pick(rnd, 3, 9), pick(rnd, 1, 5), pick(rnd, 1, 8)))((m, k, rest) =>
        rest < m && k % m != 0 &&
          (for x <- r(0, m - 1); y <- r(0, m - 1) yield (x * x + k * y * y) % m).contains(rest) != yes)
      val second = if k == 1 then "the square of another integer" else s"$k times the square of another integer"
      s"The square of an integer and $second are added. Is it true that the sum never leaves the remainder $rest " +
        s"when it is divided by $m, whatever the two integers are?" -> one(yes)
    ),
    // a form of two real numbers that is never negative: its discriminant
    "form" -> (rnd =>
      val yes = rnd.nextBoolean()
      val (a, b, c) = draw((pick(rnd, 1, 9), pick(rnd, 2, 17), pick(rnd, 1, 9)))((a, b, c) =>
        (b * b <= 4 * a * c) == yes && math.abs(b * b - 4 * a * c) <= 60)
      s"Let x and y be any real numbers. Is $a times the square of x plus $c times the square of y always at least " +
        s"$b times the product of x and y?" -> one(yes)
    ),
    "remainder" -> (rnd =>
      val (m, q, k) = (pick(rnd, 6, 15), pick(rnd, 3, 8), pick(rnd, 1, 6))
      val rest = pick(rnd, 1, m - 1)
      s"An integer leaves the remainder $rest when it is divided by $m. What remainder can its square plus $k times " +
        s"the integer leave when divided by $q? Give every possibility." ->
        r(0, m * q - 1).filter(_ % m == rest).map(n => (n * n + k * n) % q).distinct.sorted.map(List(_))
    ),
    // x*y = k*(x + y): (x - k)*(y - k) = k*k, so by the divisors of k*k
    "pairs" -> (rnd =>
      val k = pick(rnd, 2, 15)
      s"The product of two positive integers is $k times their sum, and the first is not larger than the second. " +
        "What are the two integers? Give every possibility." ->
        r(1, k).filter(k * k % _ == 0).map(d => List(k + d, k + k * k / d))
    ),
    // p*x + q*y = 2*p*q*n: the largest product p*q*n*n
    "fence" -> (rnd =>
      val (p, q, n) = (pick(rnd, 2, 9), pick(rnd, 2, 9), pick(rnd, 2, 9))
      s"The price of a rectangular plot is $p euro for each metre of its length plus $q euro for each metre of its " +
        s"width, and nothing else. A plot is bought for exactly ${2 * p * q * n} euro. Length and width may be any " +
        "positive real numbers of metres. What is the largest area, in square metres, it can have?" ->
        List(List(p * q * n * n))
    ),
    // steps that hang on one another
    "chain" -> (rnd =>
      val (a, k, m, d, e) = (pick(rnd, 11, 60), pick(rnd, 2, 5), pick(rnd, 3, 25), pick(rnd, 2, 6), pick(rnd, 2, 9))
      val b = k * a - m
      val c = d * (a + b)
      val f = c - b + e
      s"Four villages keep bees. Birch has $m hives fewer than $k times as many as Alder. Cedar has $d times as many " +
        s"as Alder and Birch together. Dogwood has $e hives more than Cedar would have if it gave away as many as " +
        s"Birch has. All four together have ${a + b + c + f} hives. " +
        "How many hives has each: Alder, Birch, Cedar, Dogwood?" ->
        List(List(a, b, c, f))
    ),
    // x + y = s, x*y = p, x and y not whole: what is asked is, x and y cannot be found by trying
    "powers" -> (rnd =>
      val (s, p) = draw((pick(rnd, 5, 19), pick(rnd, 2, 40)))((s, p) =>
        val d = s * s - 4 * p
        d > 0 && math.sqrt(d).round * math.sqrt(d).round != d)
      val cubes = rnd.nextBoolean()
      s"Two real numbers add up to $s and their product is $p. What is the sum of their ${
          if cubes then "cubes" else "squares"
        }?" -> List(List(if cubes then s * s * s - 3 * p * s else s * s - 2 * p))
    )
  )

  def cases(seed: Int, each: Int): List[Case] =
    val rnd = Random(seed)
    for i <- r(1, each); (name, make) <- families yield
      val (text, answers) = make(rnd)
      Case(s"$name-$i", text, () => answers)

  /** asked for yes or no */
  val yesNo: Set[String] = Set("always", "never", "form", "implies")
