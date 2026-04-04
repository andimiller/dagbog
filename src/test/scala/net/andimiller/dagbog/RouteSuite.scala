package net.andimiller.dagbog

import munit.FunSuite

class RouteSuite extends FunSuite:

  test("Identity route preserves path") {
    assertEquals(Route.Identity("posts/hello.md"), "posts/hello.md")
  }

  test("SetExtension changes extension") {
    assertEquals(Route.SetExtension("html")("posts/hello.md"), "posts/hello.html")
  }

  test("SetExtension adds extension when none exists") {
    assertEquals(Route.SetExtension("html")("README"), "README.html")
  }

  test("SetExtension changes scss to css") {
    assertEquals(Route.SetExtension("css")("css/dark.scss"), "css/dark.css")
  }

  test("Custom route applies function") {
    val route = Route.Custom(p => s"output/$p")
    assertEquals(route("index.html"), "output/index.html")
  }
