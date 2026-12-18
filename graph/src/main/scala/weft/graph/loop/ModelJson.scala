package weft.graph.loop

import okay.effects.json.Json

/** THE MODEL AS JSON (specs/loop.md §3.2): the type of a model is `Typed[Problem]`, derived from the problem classes; its
 * wire form, grammar and template are folds over that type tree. Nothing here is written per class: a new class is a case
 * class in `Model.scala` (and a solver). */
object ModelJson:
  private val typed = Problem.typed

  /** the type tree of a model: the sum of the problem classes */
  val schema: Ty = typed.ty

  /** the grammar of a model's writer */
  def start: SchemaMode = SchemaMode.start(schema)

  /** the template a writer follows when no grammar enforces the type */
  def template: String = Doc.describe(schema)

  def encode(p: Problem): Json = Wire.toJson(schema, typed.toVal(p))

  /** a model's JSON text to a `Problem`; an error says where */
  def decode(text: String): Either[String, Problem] =
    try
      val from = text.indexOf('{'); val to = text.lastIndexOf('}')
      if from < 0 || to < from then Left("no JSON object")
      else Right(decodeJson(Json.fromText(text.substring(from, to + 1))))
    catch
      case b: Bad => Left(b.getMessage)
      case e: Exception => Left(s"not a model: ${e.getMessage}")

  def decodeJson(j: Json): Problem = typed.fromVal(Wire.fromJson(schema, j, ""), "")
