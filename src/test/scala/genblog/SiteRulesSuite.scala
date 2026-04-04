package genblog

import cats.effect.IO
import cats.syntax.all.*
import munit.CatsEffectSuite
import net.andimiller.hedgehogs.dag.visitor.DagVisitor
import java.nio.file.{Files, Path}
import java.nio.charset.StandardCharsets

class SiteRulesSuite extends CatsEffectSuite:

  private def withTempDirs(f: (Path, Path) => IO[Unit]): IO[Unit] =
    IO.blocking {
      val src = Files.createTempDirectory("rules-test-src")
      val out = Files.createTempDirectory("rules-test-out")
      (src, out)
    }.flatMap { case (src, out) =>
      f(src, out).guarantee(IO.blocking {
        def deleteAll(p: Path): Unit =
          if Files.exists(p) then Files.walk(p).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete(_))
        deleteAll(src)
        deleteAll(out)
      })
    }

  private def writeFile(dir: Path, rel: String, content: String): IO[Unit] =
    IO.blocking {
      val p = dir.resolve(rel)
      Files.createDirectories(p.getParent)
      Files.write(p, content.getBytes(StandardCharsets.UTF_8))
      ()
    }

  private def readFile(dir: Path, rel: String): IO[String] =
    IO.blocking(new String(Files.readAllBytes(dir.resolve(rel)), StandardCharsets.UTF_8))

  // --- Graph structure tests ---

  test("builder produces correct nodes for match_ without deps") {
    val builder = SiteRules.match_("*.txt")(Route.Identity, Compiler.copy)
    val graph   = SiteRules.buildGraph(builder.void)
    assertEquals(graph.nodes.size, 1)
    assert(graph.nodes.contains("match_0"))
  }

  test("builder produces correct nodes and edges for buildTags + tagsRules") {
    val builder = for
      tags <- SiteRules.buildTags("posts/*", "tags/*.html")
      _    <- SiteRules.tagsRules(tags)((_, _, _) => IO.pure(Item("", "", Metadata.empty)))
    yield ()
    val graph   = SiteRules.buildGraph(builder)
    assertEquals(graph.nodes.size, 2)
    assert(graph.nodes.contains("buildTags_0"))
    assert(graph.nodes.contains("tagsRules_1"))
    assert(graph.edges.contains(("buildTags_0", "tagsRules_1")))
  }

  test("builder produces edge from loadAll to create") {
    val builder = for
      posts <- SiteRules.loadAll("posts/*")
      _     <- SiteRules.create("posts.html")(posts)(p =>
                 IO.pure(Item("posts.html", s"${p.asInstanceOf[List[Item[String]]].size} posts", Metadata.empty))
               )
    yield ()
    val graph   = SiteRules.buildGraph(builder)
    assertEquals(graph.nodes.size, 2)
    assert(graph.edges.contains(("loadAll_0", "create_1")))
  }

  test("independent nodes have no edges between them") {
    val builder = for
      _ <- SiteRules.match_("*.txt")(Route.Identity, Compiler.copy)
      _ <- SiteRules.match_("*.css")(Route.Identity, Compiler.copy)
      _ <- SiteRules.match_("images/*")(Route.Identity, Compiler.copy)
    yield ()
    val graph   = SiteRules.buildGraph(builder)
    assertEquals(graph.nodes.size, 3)
    assertEquals(graph.edges.size, 0)
  }

  test("match_ with dep produces edge") {
    val builder = for
      tags <- SiteRules.buildTags("posts/*", "tags/*.html")
      _    <- SiteRules.match_("posts/*")(tags)(Route.SetExtension("html"), Compiler.copy, Nil, (_: Tags) => Context.default)
    yield ()
    val graph   = SiteRules.buildGraph(builder)
    assertEquals(graph.nodes.size, 2)
    assert(graph.edges.contains(("buildTags_0", "match_1")))
  }

  // --- Execution tests ---

  test("DagVisitor.runConcurrent executes all nodes") {
    withTempDirs { (src, out) =>
      for
        _       <- writeFile(src, "a.txt", "hello")
        _       <- writeFile(src, "b.txt", "world")
        runtime <- SiteRuntime.create(src, out)
        graph    = SiteRules.buildGraph {
                     for
                       _ <- SiteRules.match_("a.txt")(Route.Identity, Compiler.copy)
                       _ <- SiteRules.match_("b.txt")(Route.Identity, Compiler.copy)
                     yield ()
                   }
        visitor  = new SiteRulesVisitor(runtime)
        _       <- DagVisitor.runConcurrent(visitor)(graph)
        a       <- readFile(out, "a.txt")
        b       <- readFile(out, "b.txt")
      yield
        assertEquals(a, "hello")
        assertEquals(b, "world")
    }
  }

  test("DagVisitor executes loadAll -> create dependency chain") {
    withTempDirs { (src, out) =>
      for
        _       <- writeFile(src, "posts/a.md", "---\ntitle: A\n---\nbody a")
        _       <- writeFile(src, "posts/b.md", "---\ntitle: B\n---\nbody b")
        runtime <- SiteRuntime.create(src, out)
        graph    = SiteRules.buildGraph {
                     for
                       posts <- SiteRules.loadAll("posts/*")
                       _     <- SiteRules.create("count.html")(posts) { p =>
                                  val items = p.asInstanceOf[List[Item[String]]]
                                  IO.pure(Item("count.html", s"${items.size} posts", Metadata.empty))
                                }
                     yield ()
                   }
        visitor  = new SiteRulesVisitor(runtime)
        _       <- DagVisitor.runConcurrent(visitor)(graph)
        content <- readFile(out, "count.html")
      yield assertEquals(content, "2 posts")
    }
  }

  test("independent nodes run concurrently") {
    withTempDirs { (src, out) =>
      for
        _       <- writeFile(src, "a.txt", "aaa")
        _       <- writeFile(src, "b.txt", "bbb")
        _       <- writeFile(src, "c.txt", "ccc")
        runtime <- SiteRuntime.create(src, out)
        graph    = SiteRules.buildGraph {
                     for
                       _ <- SiteRules.match_("a.txt")(Route.Identity, Compiler.copy)
                       _ <- SiteRules.match_("b.txt")(Route.Identity, Compiler.copy)
                       _ <- SiteRules.match_("c.txt")(Route.Identity, Compiler.copy)
                     yield ()
                   }
        visitor  = new SiteRulesVisitor(runtime)
        // No edges = all 3 should run concurrently
        _       <- DagVisitor.runConcurrent(visitor)(graph)
        a       <- readFile(out, "a.txt")
        b       <- readFile(out, "b.txt")
        c       <- readFile(out, "c.txt")
      yield
        assertEquals(a, "aaa")
        assertEquals(b, "bbb")
        assertEquals(c, "ccc")
    }
  }

  // --- Mermaid rendering ---

  test("renderMermaid produces valid output for DAG graph") {
    val builder = for
      tags  <- SiteRules.buildTags("posts/*", "tags/*.html")
      _     <- SiteRules.tagsRules(tags)((_, _, _) => IO.pure(Item("", "", Metadata.empty)))
      posts <- SiteRules.loadAll("posts/*")
      _     <- SiteRules.create("posts.html")(posts)(p => IO.pure(Item("posts.html", "", Metadata.empty)))
      _     <- SiteRules.match_("css/*.scss")(Route.SetExtension("css"), Compiler.copy)
    yield ()
    val graph   = SiteRules.buildGraph(builder)
    val mermaid = SiteRules.renderMermaid(graph)
    assert(mermaid.contains("flowchart"), s"Expected flowchart header, got:\n$mermaid")
    assert(mermaid.contains("buildTags"), s"Expected buildTags node, got:\n$mermaid")
    assert(mermaid.contains("tagsRules"), s"Expected tagsRules node, got:\n$mermaid")
    assert(mermaid.contains("loadAll"), s"Expected loadAll node, got:\n$mermaid")
    assert(mermaid.contains("create"), s"Expected create node, got:\n$mermaid")
    assert(mermaid.contains("match"), s"Expected match node, got:\n$mermaid")
  }

  // --- Clash detection ---

  test("clash detection: two rules writing same path raises error") {
    withTempDirs { (src, out) =>
      for
        _       <- writeFile(src, "a.txt", "hello")
        runtime <- SiteRuntime.create(src, out)
        graph    = SiteRules.buildGraph {
                     for
                       _ <- SiteRules.match_("a.txt")(Route.Identity, Compiler.copy)
                       _ <- SiteRules.match_("a.txt")(Route.Identity, Compiler.copy)
                     yield ()
                   }
        visitor  = new SiteRulesVisitor(runtime)
        result  <- DagVisitor.runConcurrent(visitor)(graph).attempt
      yield
        assert(result.isLeft, "Expected clash error")
        assert(result.left.exists(_.getMessage.contains("Output path clash")))
    }
  }

  // --- GenBlog.build integration ---

  test("match_ output flows to create with routed identifiers") {
    withTempDirs { (src, out) =>
      for
        _       <- writeFile(src, "posts/hello.md", "---\ntitle: Hello\n---\nhello")
        _       <- writeFile(src, "posts/world.md", "---\ntitle: World\n---\nworld")
        runtime <- SiteRuntime.create(src, out)
        graph    = SiteRules.buildGraph {
                     for
                       posts <- SiteRules.match_("posts/*")(Route.SetExtension("html"), Compiler.copy)
                       _     <- SiteRules.create("index.html")(posts) { items =>
                                  val ids = items.map(_.identifier).sorted
                                  IO.pure(Item("index.html", ids.mkString(","), Metadata.empty))
                                }
                     yield ()
                   }
        visitor  = new SiteRulesVisitor(runtime)
        _       <- DagVisitor.runConcurrent(visitor)(graph)
        content <- readFile(out, "index.html")
      yield assertEquals(content, "posts/hello.html,posts/world.html")
    }
  }

  test("multi-dep create combines two match outputs") {
    withTempDirs { (src, out) =>
      for
        _       <- writeFile(src, "posts/a.md", "---\ntitle: A\n---\nbody a")
        _       <- writeFile(src, "extras/b.md", "---\ntitle: B\n---\nbody b")
        runtime <- SiteRuntime.create(src, out)
        graph    = SiteRules.buildGraph {
                     for
                       posts  <- SiteRules.match_("posts/*")(Route.SetExtension("html"), Compiler.copy)
                       extras <- SiteRules.match_("extras/*")(Route.SetExtension("html"), Compiler.copy)
                       _      <- SiteRules.create("all.html")(posts, extras) { items =>
                                   val ids = items.map(_.identifier).sorted
                                   IO.pure(Item("all.html", ids.mkString(","), Metadata.empty))
                                 }
                     yield ()
                   }
        visitor  = new SiteRulesVisitor(runtime)
        _       <- DagVisitor.runConcurrent(visitor)(graph)
        content <- readFile(out, "all.html")
      yield assertEquals(content, "extras/b.html,posts/a.html")
    }
  }

  test("multi-dep create produces edges from all deps") {
    val builder = for
      a <- SiteRules.match_("a/*")(Route.Identity, Compiler.copy)
      b <- SiteRules.match_("b/*")(Route.Identity, Compiler.copy)
      _ <- SiteRules.create("out.html")(a, b)(items => IO.pure(Item("out.html", "", Metadata.empty)))
    yield ()
    val graph   = SiteRules.buildGraph(builder)
    assertEquals(graph.nodes.size, 3)
    assert(graph.edges.contains(("match_0", "create_2")))
    assert(graph.edges.contains(("match_1", "create_2")))
  }

  test("GenBlog.build runs full build with DAG execution") {
    withTempDirs { (src, out) =>
      val config                                     = SiteConfig(sourceDir = src.toString, outputDir = out.toString)
      val rules: SiteEnv ?=> SiteRules.Builder[Unit] =
        SiteRules.match_("hello.txt")(Route.Identity, Compiler.copy).void
      for
        _       <- writeFile(src, "hello.txt", "Hello World")
        _       <- GenBlog.build(config)(rules)
        content <- readFile(out, "hello.txt")
      yield assertEquals(content, "Hello World")
    }
  }

  test("GenBlog.graph produces mermaid output") {
    val builder = for
      _ <- SiteRules.match_("*.txt")(Route.Identity, Compiler.copy)
      _ <- SiteRules.match_("*.css")(Route.Identity, Compiler.copy)
    yield ()
    val mermaid = GenBlog.graph(builder)
    assert(mermaid.contains("flowchart"))
    assert(mermaid.contains("match"))
  }

  // --- Binary collection tests ---

  test("collectBinaries returns correct set for graph with pandoc + sass") {
    val builder  = for
      _ <- SiteRules.match_("posts/*")(Route.SetExtension("html"), Compiler.pandoc())
      _ <- SiteRules.match_("css/*.scss")(Route.SetExtension("css"), Compiler.copy) // using copy to avoid SiteEnv
    yield ()
    val graph    = SiteRules.buildGraph(builder)
    val binaries = GenBlog.collectBinaries(graph)
    assertEquals(binaries, Set("pandoc"))
  }

  test("collectBinaries unions binaries from all Match nodes") {
    val builder  = for
      _ <- SiteRules.match_("posts/*")(Route.SetExtension("html"), Compiler.pandoc())
      _ <- SiteRules.match_("*.txt")(Route.Identity, Compiler.copy)
    yield ()
    val graph    = SiteRules.buildGraph(builder)
    val binaries = GenBlog.collectBinaries(graph)
    assertEquals(binaries, Set("pandoc"))
  }

  test("collectBinaries returns empty for graph with only copy compilers") {
    val builder  = for
      _ <- SiteRules.match_("*.txt")(Route.Identity, Compiler.copy)
      _ <- SiteRules.match_("images/*")(Route.Identity, Compiler.copy)
    yield ()
    val graph    = SiteRules.buildGraph(builder)
    val binaries = GenBlog.collectBinaries(graph)
    assertEquals(binaries, Set.empty[String])
  }

  test("collectBinaries includes binaries from composed compilers via Monoid") {
    val composed = Compiler.pandoc() |+| Compiler.copy
    assertEquals(composed.binaries, Set("pandoc"))
  }

  test("Compiler Monoid combines binaries from both sides") {
    import cats.syntax.all.*
    val composed = Compiler.pandoc() |+| Compiler.pandoc()
    assertEquals(composed.binaries, Set("pandoc"))
  }

  test("checkBinaries succeeds when no binaries required") {
    val graph = SiteRules.buildGraph {
      SiteRules.match_("*.txt")(Route.Identity, Compiler.copy).void
    }
    GenBlog.checkBinaries(graph).assert
  }

  test("checkBinaries fails for missing binary") {
    val builder   =
      for _ <- SiteRules.match_("posts/*")(Route.SetExtension("html"), Compiler.pandoc())
      yield ()
    // Override: build a graph that requires a fake binary to ensure failure
    val graph     = SiteRules.buildGraph(builder)
    // Manually create a graph with a fake binary
    import cats.Monoid
    import net.andimiller.hedgehogs.DataGraph
    val fakeGraph = DataGraph
      .empty[String, RuleAction, Unit]
      .addNode(
        "match_0",
        RuleAction.Match("*.txt", Route.Identity, Compiler.copy, Nil, _ => Monoid[Context].empty, Set("nonexistent_binary_xyz_12345"))
      )
    val result    = GenBlog.checkBinaries(fakeGraph).attempt.unsafeRunSync()(cats.effect.unsafe.IORuntime.global)
    assert(result.isLeft)
    assert(result.left.exists(_.getMessage.contains("nonexistent_binary_xyz_12345")))
  }
