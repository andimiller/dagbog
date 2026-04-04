package net.andimiller.dagbog

import cats.effect.IO
import io.circe.yaml.parser as yamlParser
import io.circe.Json

enum MetaValue:
  case Str(value: String)
  case Lst(values: List[String])
  case Bool(value: Boolean)

case class Metadata(fields: Map[String, MetaValue]):
  def get(key: String): Option[MetaValue] = fields.get(key)

  def getString(key: String): Option[String] = fields
    .get(key)
    .collect:
      case MetaValue.Str(v) => v

  def getList(key: String): Option[List[String]] = fields
    .get(key)
    .collect:
      case MetaValue.Lst(v) => v

  def getBool(key: String): Option[Boolean] = fields
    .get(key)
    .collect:
      case MetaValue.Bool(v) => v

object Metadata:
  val empty: Metadata = Metadata(Map.empty)

  /** Parse YAML frontmatter from content, returning (metadata, body without frontmatter) */
  def parse(content: String): IO[(Metadata, String)] =
    val lines = content.linesIterator.toList
    lines match
      case "---" :: rest =>
        rest.indexOf("---") match
          case -1     => IO.pure((empty, content))
          case endIdx =>
            val yamlBlock = rest.take(endIdx).mkString("\n")
            val body      = rest.drop(endIdx + 1).mkString("\n")
            parseYaml(yamlBlock).map(m => (m, body))
      case _             => IO.pure((empty, content))

  private def parseYaml(yaml: String): IO[Metadata] =
    IO.fromEither(yamlParser.parse(yaml)).map { json =>
      val fields = json.asObject match
        case Some(obj) =>
          obj.toMap.flatMap { (key, value) =>
            jsonToMetaValue(value).map(key -> _)
          }
        case None      => Map.empty[String, MetaValue]
      Metadata(fields)
    }

  private def jsonToMetaValue(json: Json): Option[MetaValue] =
    if json.isString then json.asString.map(MetaValue.Str(_))
    else if json.isBoolean then json.asBoolean.map(MetaValue.Bool(_))
    else if json.isArray then
      json.asArray.map { arr =>
        MetaValue.Lst(arr.flatMap(_.asString).toList)
      }
    else if json.isNumber then json.asNumber.map(n => MetaValue.Str(n.toString))
    else None
