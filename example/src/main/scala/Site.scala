import cats.effect.IO
import cats.syntax.all.*
import genblog.*
import genblog.cli.GenBlogApp

object Site extends GenBlogApp("blog", "Example Blog"):

  def rules(site: SiteBuilder): IO[Unit] =
    import site.given

    for
      // Build tag index from posts
      tags <- site.buildTags("posts/*", "tags/*.html")

      // Tag pages
      _ <- site.tagsRules(tags) { (tag, posts) =>
        val ctx = Context.const("title", tag)
          |+| Context.list("posts", Context.default, posts)
          |+| Context.default
        val compiler =
          Compiler.makeItem("")
            .applyTemplate("templates/tag.html", ctx)
            .applyTemplate("templates/default.html", ctx)
        compiler.run(Item(s"tags/${tags.tagUrl(tag).stripPrefix("/tags/")}", "", Metadata.empty))
      }

      // Posts: pandoc + post.html + default.html
      postCtx = Context.dateFromFilename("date", "yyyy-MM-dd")
        |+| Context.tagsField("tags", tags)
        |+| Context.default
      _ <- site.match_("posts/*")(
        Route.SetExtension("html"),
        Compiler.pandoc()
          .applyTemplate("templates/post.html", postCtx)
          .applyTemplate("templates/default.html", postCtx)
      )

      // SCSS -> CSS
      _ <- site.match_("css/*.scss")(
        Route.SetExtension("css"),
        Compiler.sass
      )

      // Archive page listing all posts
      allPosts <- site.loadAll("posts/*")
      sortedPosts = allPosts.sortBy(_.identifier).reverse
      archiveCtx = Context.const("title", "Archive")
        |+| Context.list("posts", Context.default, sortedPosts)
        |+| Context.default
      _ <- site.create("posts.html")(
        Compiler.makeItem("")
          .applyTemplate("templates/archive.html", archiveCtx)
          .applyTemplate("templates/default.html", archiveCtx)
          .run(Item("posts.html", "", Metadata.empty))
      )

      // Homepage with recent posts
      recentPosts = sortedPosts.take(5)
      homeCtx = Context.list("posts", Context.default, recentPosts)
        |+| Context.default
      _ <- site.match_("index.html")(
        Route.Identity,
        Compiler.getResourceBody
          .applyAsTemplate(homeCtx)
          .applyTemplate("templates/default.html", homeCtx)
      )

      // Copy images
      _ <- site.match_("images/*")(Route.Identity, Compiler.copy)
    yield ()
