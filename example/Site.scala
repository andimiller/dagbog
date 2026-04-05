#!/usr/bin/env nix-shell
#!nix-shell -i "scala-cli shebang" -p scala-cli pandoc sass coursier

//> using scala 3.3.4
//> using dep net.andimiller::dagbog:0.1.0-SNAPSHOT
//> using dep ch.qos.logback:logback-classic:1.5.6

import cats.effect.IO
import cats.syntax.all.*
import net.andimiller.dagbog.*
import net.andimiller.dagbog.cli.DagbogApp

object Site extends DagbogApp("blog", "Example Blog"):

  def rules: SiteEnv ?=> SiteRules.Builder[Unit] = for
    // Build tag index from posts
    tags <- SiteRules.buildTags("posts/*.md", "tags/*.html")

    // Posts: pandoc + post.html + default.html (depends on tags for tagsField context)
    posts <- SiteRules.match_("posts/*.md")(tags)(
      Route.SetExtension("html"),
      Compiler.pandoc(),
      List("templates/post.html", "templates/default.html"),
      (t: Tags) => Context.dateFromFilename("date", "yyyy-MM-dd")
        |+| Context.tagsField("tags", t)
        |+| Context.default
    )

    // Mdoc posts: mdoc -> pandoc + templates (depends on tags)
    mdocPosts <- SiteRules.match_("mdoc-posts/*.md")(tags)(
      Route.Custom(path =>
        Route.SetExtension("html")(path.replace("mdoc-posts/", "posts/"))
      ),
      Compiler.mdoc() |+| Compiler.pandoc(),
      List("templates/post.html", "templates/default.html"),
      (t: Tags) => Context.dateFromFilename("date", "yyyy-MM-dd")
        |+| Context.tagsField("tags", t)
        |+| Context.default
    )

    // Tag pages (depends on posts and mdocPosts for routed identifiers)
    _ <- SiteRules.createTagPages(tags)(posts, mdocPosts) { (tagsVal, tag, posts) =>
      val ctx = Context.const("title", tag)
        |+| Context.list("posts", Context.default, posts)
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
      val sortedPosts = allPosts.sortBy(_.identifier).reverse
      val archiveCtx = Context.const("title", "Archive")
        |+| Context.list("posts", Context.default, sortedPosts)
        |+| Context.default
      Compiler.makeItem("")
        .applyTemplate("templates/archive.html", archiveCtx)
        .applyTemplate("templates/default.html", archiveCtx)
        .run(Item("posts.html", "", Metadata.empty))
    }

    // Homepage with recent posts
    _ <- SiteRules.create("index.html")(posts, mdocPosts) { allPosts =>
      val sortedPosts = allPosts.sortBy(_.identifier).reverse
      val recentPosts = sortedPosts.take(5)
      val homeCtx = Context.list("posts", Context.default, recentPosts)
        |+| Context.default
      Compiler.makeItem("")
        .applyTemplate("templates/index.html", homeCtx)
        .applyTemplate("templates/default.html", homeCtx)
        .run(Item("index.html", "", Metadata.empty))
    }

    // Copy images (no deps, runs in parallel)
    _ <- SiteRules.match_("images/*")(Route.Identity, Compiler.copy)
  yield ()
