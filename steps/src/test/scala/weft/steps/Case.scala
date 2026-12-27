package weft.steps

/** a task and every answer it has, by brute force, each its numbers in the order asked */
final case class Case(name: String, text: String, answers: () => List[List[Int]])
