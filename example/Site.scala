#!/usr/bin/env nix-shell
#!nix-shell -i "scala-cli shebang" -p scala-cli coursier pandoc sass texliveSmall

//> using scala 3.3.4
//> using dep net.andimiller::dagbog:0.1.0-SNAPSHOT
//> using dep ch.qos.logback:logback-classic:1.5.6

import cats.effect.IO
import cats.syntax.all.*
import scodec.bits.ByteVector
import net.andimiller.dagbog.*
import net.andimiller.dagbog.cli.DagbogApp

object Site extends DagbogApp("blog", "Example Blog"):

  override def functions: TemplateFunctions = Map(
    "daysSince" -> TemplateFunction.stringFn { dateStr =>
      val date = java.time.LocalDate.parse(dateStr)
      val days = java.time.temporal.ChronoUnit.DAYS.between(date, java.time.LocalDate.now())
      days.toString
    }
  )

  val feedConfig = FeedConfiguration(
    title = "Example Blog",
    description = "A blog built with dagbog",
    authorName = "Example Author",
    authorEmail = "author@example.com",
    root = "https://example.com"
  )

  def rules: SiteEnv ?=> SiteRules.Builder[Unit] = for
    // Build tag index from posts
    tags <- SiteRules.buildTags("posts/*.md", "tags/*.html")

    // Posts: extract teaser + pandoc + templates (depends on tags for tagsField context)
    posts <- SiteRules.match_("posts/*.md")(tags)(
      Route.SetExtension("html"),
      Compiler.pandoc(),
      List("templates/post.html", "templates/default.html"),
      (t: Tags) => Context.dateField("date", "yyyy-MM-dd")
        |+| Context.tagsField("tags", t)
        |+| Context.default
    )

    // Mdoc posts: mdoc -> extract teaser + pandoc + templates (depends on tags)
    mdocPosts <- SiteRules.match_("mdoc-posts/*.md")(tags)(
      Route.Custom(path =>
        Route.SetExtension("html")(path.replace("mdoc-posts/", "posts/"))
      ),
      Compiler.mdoc() |+| Compiler.pandoc(),
      List("templates/post.html", "templates/default.html"),
      (t: Tags) => Context.dateField("date", "yyyy-MM-dd")
        |+| Context.tagsField("tags", t)
        |+| Context.default
    )

    // Tag pages (depends on posts and mdocPosts for routed identifiers)
    _ <- SiteRules.createTagPages(tags)(posts, mdocPosts) { (tagsVal, tag, posts) =>
      val ctx = Context.const("title", tag)
        |+| Context.list("posts", Context.teaserField("teaser") |+| Context.default, posts)
        |+| Context.default
      val compiler =
        Compiler.makeItem("")
          .applyTemplate("templates/tag.html", ctx)
          .applyTemplate("templates/default.html", ctx)
      compiler.run(Item(s"tags/${tagsVal.tagUrl(tag).stripPrefix("/tags/")}", "", Metadata.empty))
    }

    // SCSS -> CSS (no deps, runs in parallel)
    _ <- SiteRules.match_("css/*.scss")(Route.SetExtension("css"), Compiler.sass)

    // Archive page listing all posts
    _ <- SiteRules.create("posts.html")(posts, mdocPosts) { allPosts =>
      val sortedPosts = ItemSort.recentFirst(allPosts)
      val archiveCtx = Context.const("title", "Archive")
        |+| Context.list("posts", Context.teaserField("teaser") |+| Context.default, sortedPosts)
        |+| Context.default
      Compiler.makeItem("")
        .applyTemplate("templates/archive.html", archiveCtx)
        .applyTemplate("templates/default.html", archiveCtx)
        .run(Item("posts.html", "", Metadata.empty))
    }

    // Homepage with recent posts
    _ <- SiteRules.create("index.html")(posts, mdocPosts) { allPosts =>
      val recentPosts = ItemSort.recentFirst(allPosts).take(5)
      val homeCtx = Context.list("posts", Context.teaserField("teaser") |+| Context.default, recentPosts)
        |+| Context.default
      Compiler.makeItem("")
        .applyTemplate("templates/index.html", homeCtx)
        .applyTemplate("templates/default.html", homeCtx)
        .run(Item("index.html", "", Metadata.empty))
    }

    // Atom feed
    _ <- SiteRules.create("atom.xml")(posts, mdocPosts) { allPosts =>
      val sorted = ItemSort.recentFirst(allPosts).take(20)
      val xml = Feed.renderAtom(feedConfig, sorted, "atom.xml")
      IO.pure(Item("atom.xml", """<?xml version="1.0" encoding="UTF-8"?>""" + "\n" + xml.toString, Metadata.empty))
    }

    // Copy images as binary (no deps, runs in parallel)
    _ <- SiteRules.matchWith("images/*")(Route.Identity, Compiler.copy[ByteVector])

    // CV: markdown with frontmatter -> PDF via pandoc
    _ <- SiteRules.matchWith[FrontmatterString, ByteVector]("cv.md")(
      Route.SetExtension("pdf"),
      Compiler.pandoc(Pandoc.Options(to = "pdf"))
    )
  yield ()
