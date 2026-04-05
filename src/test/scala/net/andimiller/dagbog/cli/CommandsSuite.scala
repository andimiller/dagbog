package net.andimiller.dagbog.cli

import com.comcast.ip4s.{Host, Port}
import com.monovore.decline.Command as DeclineCommand

class CommandsSuite extends munit.FunSuite:
  private val cmd = DeclineCommand("test", "test")(Commands.all)

  test("parse build with defaults") {
    val result = cmd.parse(List("build"))
    assertEquals(
      result,
      Right(Command.Build(CommonOpts(".", "_site")))
    )
  }

  test("parse build with custom source and output") {
    val result = cmd.parse(List("build", "-s", "/src", "-o", "/out"))
    assertEquals(
      result,
      Right(Command.Build(CommonOpts("/src", "/out")))
    )
  }

  test("parse serve with defaults") {
    val result = cmd.parse(List("serve"))
    assertEquals(
      result,
      Right(
        Command.Serve(
          CommonOpts(".", "_site"),
          ServerOpts(Host.fromString("127.0.0.1").get, Port.fromInt(8080).get)
        )
      )
    )
  }

  test("parse serve with custom port and host") {
    val result = cmd.parse(List("serve", "--port", "3000", "--host", "0.0.0.0"))
    assertEquals(
      result,
      Right(
        Command.Serve(
          CommonOpts(".", "_site"),
          ServerOpts(Host.fromString("0.0.0.0").get, Port.fromInt(3000).get)
        )
      )
    )
  }

  test("parse watch with all options") {
    val result = cmd.parse(List("watch", "-s", "/path", "-o", "/out", "-p", "9090"))
    assertEquals(
      result,
      Right(
        Command.Watch(
          CommonOpts("/path", "/out"),
          ServerOpts(Host.fromString("127.0.0.1").get, Port.fromInt(9090).get)
        )
      )
    )
  }

  test("parse clean") {
    val result = cmd.parse(List("clean"))
    assertEquals(
      result,
      Right(Command.Clean(CommonOpts(".", "_site")))
    )
  }

  test("reject invalid port") {
    val result = cmd.parse(List("serve", "--port", "99999"))
    assert(result.isLeft)
  }

  test("parse graph") {
    val result = cmd.parse(List("graph"))
    assertEquals(result, Right(Command.Graph()))
  }

  test("parse update-shebang") {
    val result = cmd.parse(List("update-shebang"))
    assertEquals(result, Right(Command.UpdateShebang()))
  }
