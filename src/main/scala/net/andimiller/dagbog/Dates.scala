package net.andimiller.dagbog

import cats.effect.IO
import io.circe.*
import io.circe.parser.*
import io.circe.syntax.*
import java.time.{LocalDate, YearMonth}
import java.time.format.DateTimeFormatter
import java.time.temporal.ChronoUnit
import java.nio.charset.StandardCharsets

/** Pandoc JSON filter that replaces {yearsSince(date)} and {today()} in Str elements.
  *
  * This is the Scala replacement for dates.py. It can be used as a standalone pandoc filter (reading JSON from stdin, writing to stdout) or
  * invoked programmatically.
  */
object Dates:
  private val pattern = """\{(.*)\}""".r

  /** Registered functions */
  private val functions: Map[String, Option[String] => String] = Map(
    "yearsSince" -> { arg =>
      val dateStr = arg.getOrElse(throw new RuntimeException("yearsSince requires an argument"))
      val then_   = parseFlexibleDate(dateStr)
      val now     = LocalDate.now()
      val years   = ChronoUnit.YEARS.between(then_, now)
      years.toString
    },
    "today"      -> { _ =>
      LocalDate.now().toString
    }
  )

  private def parseFlexibleDate(s: String): LocalDate =
    val parts = s.split("-")
    if parts.length == 2 then YearMonth.parse(s, DateTimeFormatter.ofPattern("yyyy-MM")).atDay(1)
    else LocalDate.parse(s)

  /** Process a single string, returning the replacement if it matches a function call */
  def processString(text: String): Option[String] =
    pattern.findFirstMatchIn(text).flatMap { m =>
      val expr = m.group(1)
      if expr.endsWith("()") then
        val name = expr.stripSuffix("()")
        functions.get(name).map(_.apply(None))
      else if expr.contains("(") && expr.endsWith(")") then
        val idx  = expr.indexOf('(')
        val name = expr.substring(0, idx)
        val arg  = expr.substring(idx + 1, expr.length - 1)
        functions.get(name).map(_.apply(Some(arg)))
      else None
    }

  /** Process pandoc JSON AST, replacing Str elements that match function calls */
  def processPandocJson(json: Json): Json =
    json.arrayOrObject(
      json,
      arr => Json.fromValues(arr.map(processPandocJson)),
      obj =>
        if obj.contains("t") && obj("t").flatMap(_.asString).contains("Str") then
          obj("c").flatMap(_.asString) match
            case Some(text) =>
              processString(text) match
                case Some(replacement) =>
                  Json.obj("t" -> Json.fromString("Str"), "c" -> Json.fromString(replacement))
                case None              => Json.fromJsonObject(obj.mapValues(processPandocJson))
            case None       => Json.fromJsonObject(obj.mapValues(processPandocJson))
        else Json.fromJsonObject(obj.mapValues(processPandocJson)),
    )

  /** Run as a pandoc JSON filter: read JSON from stdin, process, write to stdout */
  def main(args: Array[String]): Unit =
    val input = new String(System.in.readAllBytes(), StandardCharsets.UTF_8)
    parse(input) match
      case Right(json) =>
        val processed = processPandocJson(json)
        System.out.write(processed.noSpaces.getBytes(StandardCharsets.UTF_8))
      case Left(err)   =>
        System.err.println(s"Failed to parse pandoc JSON: $err")
        System.exit(1)
