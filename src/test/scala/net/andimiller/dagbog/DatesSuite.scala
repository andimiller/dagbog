package net.andimiller.dagbog

import munit.FunSuite
import java.time.LocalDate

class DatesSuite extends FunSuite:

  test("today() returns current date") {
    val result = Dates.processString("{today()}")
    assertEquals(result, Some(LocalDate.now().toString))
  }

  test("yearsSince with year-month format") {
    val result = Dates.processString("{yearsSince(2013-06)}")
    assert(result.isDefined)
    val years  = result.get.toInt
    assert(years >= 10, s"Expected at least 10 years, got $years")
  }

  test("yearsSince with full date") {
    val result = Dates.processString("{yearsSince(2000-01-01)}")
    assert(result.isDefined)
    val years  = result.get.toInt
    assert(years >= 24, s"Expected at least 24 years, got $years")
  }

  test("non-matching string returns None") {
    val result = Dates.processString("plain text")
    assertEquals(result, None)
  }

  test("unknown function returns None") {
    val result = Dates.processString("{unknownFunc()}")
    assertEquals(result, None)
  }

  test("processPandocJson replaces Str nodes") {
    import io.circe.syntax.*
    import io.circe.Json

    val input    = Json.obj(
      "t" -> Json.fromString("Str"),
      "c" -> Json.fromString("{today()}")
    )
    val result   = Dates.processPandocJson(input)
    val expected = Json.obj(
      "t" -> Json.fromString("Str"),
      "c" -> Json.fromString(LocalDate.now().toString)
    )
    assertEquals(result, expected)
  }

  test("processPandocJson preserves non-matching Str nodes") {
    import io.circe.Json

    val input  = Json.obj(
      "t" -> Json.fromString("Str"),
      "c" -> Json.fromString("hello world")
    )
    val result = Dates.processPandocJson(input)
    assertEquals(result, input)
  }

  test("processPandocJson recurses into arrays") {
    import io.circe.Json

    val strNode  = Json.obj(
      "t" -> Json.fromString("Str"),
      "c" -> Json.fromString("{today()}")
    )
    val input    = Json.arr(strNode)
    val result   = Dates.processPandocJson(input)
    val expected = Json.arr(
      Json.obj(
        "t" -> Json.fromString("Str"),
        "c" -> Json.fromString(LocalDate.now().toString)
      )
    )
    assertEquals(result, expected)
  }
