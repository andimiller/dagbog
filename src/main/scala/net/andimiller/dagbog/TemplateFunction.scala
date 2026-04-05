package net.andimiller.dagbog

import cats.effect.IO
import io.circe.Json

trait TemplateFunction:
  def apply(args: Json): IO[Json]

object TemplateFunction:
  def pure(f: Json => Json): TemplateFunction =
    new TemplateFunction:
      def apply(args: Json): IO[Json] = IO.pure(f(args))

  def stringFn(f: String => String): TemplateFunction =
    new TemplateFunction:
      def apply(args: Json): IO[Json] =
        val input = args.asArray.flatMap(_.headOption).flatMap(_.asString).getOrElse("")
        IO.pure(Json.fromString(f(input)))

  def stringFnIO(f: String => IO[String]): TemplateFunction =
    new TemplateFunction:
      def apply(args: Json): IO[Json] =
        val input = args.asArray.flatMap(_.headOption).flatMap(_.asString).getOrElse("")
        f(input).map(Json.fromString)

  def renderResult(json: Json): String =
    json.fold(
      jsonNull = "",
      jsonBoolean = _.toString,
      jsonNumber = _.toString,
      jsonString = identity,
      jsonArray = a => Json.fromValues(a).noSpaces,
      jsonObject = j => Json.fromJsonObject(j).noSpaces
    )

type TemplateFunctions = Map[String, TemplateFunction]
