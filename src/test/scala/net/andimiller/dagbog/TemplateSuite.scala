package net.andimiller.dagbog

import cats.effect.IO
import munit.CatsEffectSuite

class TemplateSuite extends CatsEffectSuite:

  val emptyItem: Item[String] = Item("test.html", "", Metadata.empty)

  val noPartials: String => IO[List[TemplateExpr]] = _ => IO.raiseError(new RuntimeException("no partials"))

  test("parse literal text") {
    val result = Template.parse("hello world")
    assert(result.isRight)
    assertEquals(result, Right(List(TemplateExpr.Literal("hello world"))))
  }

  test("parse empty string") {
    val result = Template.parse("")
    assert(result.isRight)
    assertEquals(result, Right(Nil))
  }

  test("parse variable") {
    val result = Template.parse("$title$")
    assert(result.isRight)
    assertEquals(result, Right(List(TemplateExpr.Variable("title"))))
  }

  test("parse mixed literal and variable") {
    val result = Template.parse("Hello $name$!")
    assert(result.isRight)
    result match
      case Right(List(TemplateExpr.Literal("Hello "), TemplateExpr.Variable("name"), TemplateExpr.Literal("!"))) => ()
      case other                                                                                                 => fail(s"Unexpected: $other")
  }

  test("parse if-endif") {
    val result = Template.parse("$if(draft)$DRAFT$endif$")
    assert(result.isRight)
    result match
      case Right(List(TemplateExpr.If("draft", List(TemplateExpr.Literal("DRAFT")), Nil))) => ()
      case other                                                                           => fail(s"Unexpected: $other")
  }

  test("parse if-else-endif") {
    val result = Template.parse("$if(draft)$DRAFT$else$PUBLISHED$endif$")
    assert(result.isRight)
    result match
      case Right(List(TemplateExpr.If("draft", List(TemplateExpr.Literal("DRAFT")), List(TemplateExpr.Literal("PUBLISHED"))))) => ()
      case other                                                                                                               => fail(s"Unexpected: $other")
  }

  test("parse for-endfor") {
    val result = Template.parse("$for(posts)$<li>$title$</li>$endfor$")
    assert(result.isRight)
    result match
      case Right(List(TemplateExpr.For("posts", body, None))) =>
        assert(body.nonEmpty)
      case other                                              => fail(s"Unexpected: $other")
  }

  test("parse for with separator") {
    val result = Template.parse("$for(tags)$$title$$sep$, $endfor$")
    assert(result.isRight)
    result match
      case Right(List(TemplateExpr.For("tags", _, Some(_)))) => ()
      case other                                             => fail(s"Unexpected: $other")
  }

  test("parse body") {
    val result = Template.parse("$body$")
    assert(result.isRight)
    assertEquals(result, Right(List(TemplateExpr.Body)))
  }

  test("parse partial") {
    val result = Template.parse("""$partial("templates/post-list.html")$""")
    assert(result.isRight)
    result match
      case Right(List(TemplateExpr.Partial("templates/post-list.html"))) => ()
      case other                                                         => fail(s"Unexpected: $other")
  }

  test("parse escaped dollar") {
    val result = Template.parse("cost is $$5")
    assert(result.isRight)
    result match
      case Right(List(TemplateExpr.Literal("cost is "), TemplateExpr.Literal("$"), TemplateExpr.Literal("5"))) => ()
      case other                                                                                               => fail(s"Unexpected: $other")
  }

  test("parse hyphenated variable") {
    val result = Template.parse("$og-description$")
    assert(result.isRight)
    assertEquals(result, Right(List(TemplateExpr.Variable("og-description"))))
  }

  test("parse nested if in for") {
    val result = Template.parse("$for(posts)$$if(draft)$$else$$title$$endif$$endfor$")
    assert(result.isRight)
  }

  test("render variable from context") {
    val ctx   = Context.const("title", "Hello World")
    val exprs = Template.parse("Title: $title$").toOption.get
    Template.render(exprs, ctx, emptyItem, noPartials).map { result =>
      assertEquals(result, "Title: Hello World")
    }
  }

  test("render body") {
    val item  = Item("test.html", "<p>Hello</p>", Metadata.empty)
    val exprs = Template.parse("Content: $body$").toOption.get
    Template.render(exprs, Context.default, item, noPartials).map { result =>
      assertEquals(result, "Content: <p>Hello</p>")
    }
  }

  test("render if true branch") {
    val ctx   = Context.const("title", "Hello")
    val exprs = Template.parse("$if(title)$YES$else$NO$endif$").toOption.get
    Template.render(exprs, ctx, emptyItem, noPartials).map { result =>
      assertEquals(result, "YES")
    }
  }

  test("render if false branch") {
    val ctx   = cats.Monoid[Context].empty
    val exprs = Template.parse("$if(title)$YES$else$NO$endif$").toOption.get
    Template.render(exprs, ctx, emptyItem, noPartials).map { result =>
      assertEquals(result, "NO")
    }
  }

  test("render if with bool false") {
    val ctx   = Context.constBool("draft", false)
    val exprs = Template.parse("$if(draft)$DRAFT$else$PUBLISHED$endif$").toOption.get
    Template.render(exprs, ctx, emptyItem, noPartials).map { result =>
      assertEquals(result, "PUBLISHED")
    }
  }

  test("render for loop") {
    val posts = List(
      Item("a.html", "", Metadata(Map("title" -> MetaValue.Str("Post A")))),
      Item("b.html", "", Metadata(Map("title" -> MetaValue.Str("Post B"))))
    )
    val ctx   = Context.list("posts", Context.default, posts)
    val exprs = Template.parse("$for(posts)$[$title$]$endfor$").toOption.get
    Template.render(exprs, ctx, emptyItem, noPartials).map { result =>
      assertEquals(result, "[Post A][Post B]")
    }
  }

  test("render for loop with separator") {
    val posts = List(
      Item("a.html", "", Metadata(Map("title" -> MetaValue.Str("A")))),
      Item("b.html", "", Metadata(Map("title" -> MetaValue.Str("B")))),
      Item("c.html", "", Metadata(Map("title" -> MetaValue.Str("C"))))
    )
    val ctx   = Context.list("items", Context.default, posts)
    val exprs = Template.parse("$for(items)$$title$$sep$, $endfor$").toOption.get
    Template.render(exprs, ctx, emptyItem, noPartials).map { result =>
      assertEquals(result, "A, B, C")
    }
  }

  test("render missing variable as empty string") {
    val ctx   = cats.Monoid[Context].empty
    val exprs = Template.parse("Hello $name$!").toOption.get
    Template.render(exprs, ctx, emptyItem, noPartials).map { result =>
      assertEquals(result, "Hello !")
    }
  }

  test("render partial") {
    val loadPartial: String => IO[List[TemplateExpr]] = {
      case "templates/footer.html" =>
        IO.pure(Template.parse("<footer>$title$</footer>").toOption.get)
      case other                   => IO.raiseError(new RuntimeException(s"Unknown partial: $other"))
    }
    val ctx                                           = Context.const("title", "My Site")
    val exprs                                         = Template.parse("""Main $partial("templates/footer.html")$""").toOption.get
    Template.render(exprs, ctx, emptyItem, loadPartial).map { result =>
      assertEquals(result, "Main <footer>My Site</footer>")
    }
  }

  test("parse the actual default.html template structure") {
    val template = """<title>$if(hide-title)$Andi Miller$else$$title$ - Andi Miller$endif$</title>"""
    val result   = Template.parse(template)
    assert(result.isRight, s"Parse failed: $result")
  }

  test("parse the actual post-list.html template") {
    val template =
      """$for(posts)$
        |$if(draft)$
        |$else$
        |<li>$date$ - <a href="$url$">$title$</a></li>
        |$endif$
        |$endfor$""".stripMargin
    val result   = Template.parse(template)
    assert(result.isRight, s"Parse failed: $result")
  }

  test("parse sitemap.xml nested if-else-endif") {
    val template = "$if(updated)$$updated$$else$$if(date)$$date$$else$$if(today)$$today$$endif$$endif$$endif$"
    val result   = Template.parse(template)
    assert(result.isRight, s"Parse failed: $result")
  }

  // --- Function call tests ---

  test("parse function call with string literal arg") {
    val result = Template.parse("""$fn("hello")$""")
    assert(result.isRight, s"Parse failed: $result")
    assertEquals(result, Right(List(TemplateExpr.FunctionCall("fn", List(FunctionArg.Literal("hello"))))))
  }

  test("parse function call with var ref arg") {
    val result = Template.parse("$fn(title)$")
    assert(result.isRight, s"Parse failed: $result")
    assertEquals(result, Right(List(TemplateExpr.FunctionCall("fn", List(FunctionArg.VarRef("title"))))))
  }

  test("parse function call with no args") {
    val result = Template.parse("$fn()$")
    assert(result.isRight, s"Parse failed: $result")
    assertEquals(result, Right(List(TemplateExpr.FunctionCall("fn", Nil))))
  }

  test("parse function call with multiple args") {
    val result = Template.parse("""$fn("a", b)$""")
    assert(result.isRight, s"Parse failed: $result")
    assertEquals(
      result,
      Right(List(TemplateExpr.FunctionCall("fn", List(FunctionArg.Literal("a"), FunctionArg.VarRef("b")))))
    )
  }

  test("render function call with registered function") {
    val fns: TemplateFunctions = Map("reverse" -> TemplateFunction.stringFn(_.reverse))
    val exprs                  = Template.parse("""$reverse("hello")$""").toOption.get
    Template.render(exprs, Context.default, emptyItem, noPartials, fns).map { result =>
      assertEquals(result, "olleh")
    }
  }

  test("render function call with var ref arg") {
    val fns: TemplateFunctions = Map("reverse" -> TemplateFunction.stringFn(_.reverse))
    val ctx                    = Context.const("title", "world")
    val exprs                  = Template.parse("$reverse(title)$").toOption.get
    Template.render(exprs, ctx, emptyItem, noPartials, fns).map { result =>
      assertEquals(result, "dlrow")
    }
  }

  test("render unknown function returns empty string") {
    val exprs = Template.parse("""$unknown("test")$""").toOption.get
    Template.render(exprs, Context.default, emptyItem, noPartials, Map.empty).map { result =>
      assertEquals(result, "")
    }
  }

  test("render daysSince function with ISO date") {
    val fns: TemplateFunctions = Map(
      "daysSince" -> TemplateFunction.stringFn { dateStr =>
        val date = java.time.LocalDate.parse(dateStr)
        val days = java.time.temporal.ChronoUnit.DAYS.between(date, java.time.LocalDate.now())
        days.toString
      }
    )
    val today                  = java.time.LocalDate.now()
    val tenDaysAgo             = today.minusDays(10).toString
    val exprs                  = Template.parse(s"""This post was written $$daysSince("$tenDaysAgo")$$ days ago.""").toOption.get
    Template.render(exprs, Context.default, emptyItem, noPartials, fns).map { result =>
      assertEquals(result, "This post was written 10 days ago.")
    }
  }
