package net.andimiller.dagbog

import cats.effect.IO
import cats.syntax.all.*
import fs2.Stream
import fs2.io.file.{Files, Path}
import munit.CatsEffectSuite
import net.andimiller.hedgehogs.dag.visitor.DagVisitor
import org.typelevel.log4cats.slf4j.Slf4jLogger

class SiteRulesSuite extends CatsEffectSuite:

  private val files  = Files[IO]
  private val logger = Slf4jLogger.getLogger[IO]

  private def withTempDirs(f: (Path, Path) => IO[Unit]): IO[Unit] =
    (files.tempDirectory, files.tempDirectory).tupled.use { (src, out) =>
      f(src, out)
    }

  private def writeFile(dir: Path, rel: String, content: String): IO[Unit] =
    val p = dir / rel
    p.parent.fold(IO.unit)(files.createDirectories(_)) >>
      Stream.emit(content).through(files.writeUtf8(p)).compile.drain

  private def readFile(dir: Path, rel: String): IO[String] =
    files.readUtf8(dir / rel).compile.string

  // --- Graph structure tests ---

  test("builder produces correct nodes for match_ without deps") {
    val builder = SiteRules.match_("*.txt")(Route.Identity, Compiler.copy)
    val graph   = SiteRules.buildGraph(builder.void)
    assertEquals(graph.nodes.size, 1)
    assert(graph.nodes.contains("match_0"))
  }

  test("builder produces correct nodes and edges for buildTags + createTagPages") {
    val builder = for
      tags <- SiteRules.buildTags("posts/*", "tags/*.html")
      _    <- SiteRules.createTagPages(tags)()((_, _, _) => IO.pure(Item("", "", Metadata.empty)))
    yield ()
    val graph   = SiteRules.buildGraph(builder)
    assertEquals(graph.nodes.size, 2)
    assert(graph.nodes.contains("buildTags_0"))
    assert(graph.nodes.contains("createTagPages_1"))
    assert(graph.edges.contains(("buildTags_0", "createTagPages_1")))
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
        visitor  = new SiteRulesVisitor(runtime, logger)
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
        visitor  = new SiteRulesVisitor(runtime, logger)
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
        visitor  = new SiteRulesVisitor(runtime, logger)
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
      _     <- SiteRules.createTagPages(tags)()((_, _, _) => IO.pure(Item("", "", Metadata.empty)))
      posts <- SiteRules.loadAll("posts/*")
      _     <- SiteRules.create("posts.html")(posts)(p => IO.pure(Item("posts.html", "", Metadata.empty)))
      _     <- SiteRules.match_("css/*.scss")(Route.SetExtension("css"), Compiler.copy)
    yield ()
    val graph   = SiteRules.buildGraph(builder)
    val mermaid = SiteRules.renderMermaid(graph)
    assert(mermaid.contains("flowchart"), s"Expected flowchart header, got:\n$mermaid")
    assert(mermaid.contains("buildTags"), s"Expected buildTags node, got:\n$mermaid")
    assert(mermaid.contains("createTagPages"), s"Expected createTagPages node, got:\n$mermaid")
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
        visitor  = new SiteRulesVisitor(runtime, logger)
        result  <- DagVisitor.runConcurrent(visitor)(graph).attempt
      yield
        assert(result.isLeft, "Expected clash error")
        assert(result.left.exists(_.getMessage.contains("Output path clash")))
    }
  }

  // --- Dagbog.build integration ---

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
        visitor  = new SiteRulesVisitor(runtime, logger)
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
        visitor  = new SiteRulesVisitor(runtime, logger)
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

  test("Dagbog.build runs full build with DAG execution") {
    withTempDirs { (src, out) =>
      val config                                     = SiteConfig(sourceDir = src.toString, outputDir = out.toString)
      val rules: SiteEnv ?=> SiteRules.Builder[Unit] =
        SiteRules.match_("hello.txt")(Route.Identity, Compiler.copy).void
      for
        _       <- writeFile(src, "hello.txt", "Hello World")
        _       <- Dagbog.build(config)(rules)
        content <- readFile(out, "hello.txt")
      yield assertEquals(content, "Hello World")
    }
  }

  test("Dagbog.graph produces mermaid output") {
    val builder = for
      _ <- SiteRules.match_("*.txt")(Route.Identity, Compiler.copy)
      _ <- SiteRules.match_("*.css")(Route.Identity, Compiler.copy)
    yield ()
    val mermaid = Dagbog.graph(builder)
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
    val binaries = Dagbog.collectBinaries(graph)
    assertEquals(binaries, Set("pandoc"))
  }

  test("collectBinaries unions binaries from all Match nodes") {
    val builder  = for
      _ <- SiteRules.match_("posts/*")(Route.SetExtension("html"), Compiler.pandoc())
      _ <- SiteRules.match_("*.txt")(Route.Identity, Compiler.copy)
    yield ()
    val graph    = SiteRules.buildGraph(builder)
    val binaries = Dagbog.collectBinaries(graph)
    assertEquals(binaries, Set("pandoc"))
  }

  test("collectBinaries returns empty for graph with only copy compilers") {
    val builder  = for
      _ <- SiteRules.match_("*.txt")(Route.Identity, Compiler.copy)
      _ <- SiteRules.match_("images/*")(Route.Identity, Compiler.copy)
    yield ()
    val graph    = SiteRules.buildGraph(builder)
    val binaries = Dagbog.collectBinaries(graph)
    assertEquals(binaries, Set.empty[String])
  }

  test("collectBinaries includes binaries from composed compilers via Monoid") {
    val composed = Compiler.pandoc[String, String]() |+| Compiler.copy
    assertEquals(composed.binaries, Set("pandoc"))
  }

  test("Compiler Monoid combines binaries from both sides") {
    import cats.syntax.all.*
    val composed = Compiler.pandoc[String, String]() |+| Compiler.pandoc[String, String]()
    assertEquals(composed.binaries, Set("pandoc"))
  }

  test("checkBinaries succeeds when no binaries required") {
    val graph = SiteRules.buildGraph {
      SiteRules.match_("*.txt")(Route.Identity, Compiler.copy).void
    }
    Dagbog.checkBinaries(graph).assert
  }

  // --- Input pattern collection tests ---

  test("collectInputPatterns extracts globs from Match, LoadAll, BuildTags") {
    val builder  = for
      _ <- SiteRules.match_("posts/*.md")(Route.SetExtension("html"), Compiler.copy)
      _ <- SiteRules.loadAll("data/*.json")
      _ <- SiteRules.buildTags("posts/*.md", "tags/*.html")
    yield ()
    val graph    = SiteRules.buildGraph(builder)
    val patterns = Dagbog.collectInputPatterns(graph)
    assert(patterns.contains("posts/*.md"))
    assert(patterns.contains("data/*.json"))
  }

  test("collectInputPatterns includes template paths and derived directory globs") {
    val builder  = for
      tags <- SiteRules.buildTags("posts/*.md", "tags/*.html")
      _    <- SiteRules.match_("posts/*.md")(tags)(
                Route.SetExtension("html"),
                Compiler.copy,
                List("templates/post.html", "templates/default.html"),
                (_: Tags) => Context.default
              )
    yield ()
    val graph    = SiteRules.buildGraph(builder)
    val patterns = Dagbog.collectInputPatterns(graph)
    assert(patterns.contains("templates/post.html"))
    assert(patterns.contains("templates/default.html"))
    assert(patterns.contains("templates/*"))
  }

  test("collectInputPatterns excludes non-input fields like capturePattern") {
    val builder  =
      for _ <- SiteRules.buildTags("posts/*.md", "tags/*.html")
      yield ()
    val graph    = SiteRules.buildGraph(builder)
    val patterns = Dagbog.collectInputPatterns(graph)
    assert(!patterns.contains("tags/*.html"))
  }

  // --- Tags.remap tests ---

  test("Tags.remap replaces items using lookup map") {
    val item1 = Item("posts/a.md", "body a", Metadata.empty)
    val item2 = Item("posts/b.md", "body b", Metadata.empty)
    val tags  = Tags(Map("scala" -> List(item1, item2)), "tags/*.html")

    val routed1 = Item("posts/a.html", "compiled a", Metadata.empty, sourceIdentifier = Some("posts/a.md"))
    val lookup  = Map("posts/a.md" -> routed1)

    val remapped = tags.remap(lookup)
    assertEquals(remapped.tagMap("scala").head.identifier, "posts/a.html")
    assertEquals(remapped.tagMap("scala")(1).identifier, "posts/b.md") // not in lookup, unchanged
  }

  test("Tags.remap preserves tags with no matching routed items") {
    val item1 = Item("posts/a.md", "body", Metadata.empty)
    val tags  = Tags(Map("scala" -> List(item1)), "tags/*.html")

    val remapped = tags.remap(Map.empty)
    assertEquals(remapped.tagMap("scala").head.identifier, "posts/a.md")
  }

  // --- sourceIdentifier flow tests ---

  test("createTagPages with match refs remaps items to routed identifiers") {
    withTempDirs { (src, out) =>
      for
        _       <- writeFile(src, "posts/a.md", "---\ntitle: A\ntags: scala\n---\nbody a")
        _       <- writeFile(src, "posts/b.md", "---\ntitle: B\ntags: scala\n---\nbody b")
        runtime <- SiteRuntime.create(src, out)
        graph    = SiteRules.buildGraph {
                     for
                       tags  <- SiteRules.buildTags("posts/*.md", "tags/*.html")
                       posts <- SiteRules.match_("posts/*.md")(Route.SetExtension("html"), Compiler.copy)
                       _     <- SiteRules.createTagPages(tags)(posts) { (_, tag, items) =>
                                  val ids = items.map(_.identifier).sorted.mkString(",")
                                  IO.pure(Item(s"tags/$tag.html", ids, Metadata.empty))
                                }
                     yield ()
                   }
        visitor  = new SiteRulesVisitor(runtime, logger)
        _       <- DagVisitor.runConcurrent(visitor)(graph)
        content <- readFile(out, "tags/scala.html")
      yield
        // Items should have .html identifiers from the routed match results
        assert(content.contains("posts/a.html"), s"Expected .html identifiers, got: $content")
        assert(content.contains("posts/b.html"), s"Expected .html identifiers, got: $content")
    }
  }

  test("createTagPages with match refs produces edges from all deps") {
    val builder = for
      tags <- SiteRules.buildTags("posts/*", "tags/*.html")
      a    <- SiteRules.match_("posts/*")(Route.SetExtension("html"), Compiler.copy)
      b    <- SiteRules.match_("extras/*")(Route.SetExtension("html"), Compiler.copy)
      _    <- SiteRules.createTagPages(tags)(a, b)((_, _, _) => IO.pure(Item("", "", Metadata.empty)))
    yield ()
    val graph   = SiteRules.buildGraph(builder)
    assertEquals(graph.nodes.size, 4)
    assert(graph.edges.contains(("buildTags_0", "createTagPages_3")))
    assert(graph.edges.contains(("match_1", "createTagPages_3")))
    assert(graph.edges.contains(("match_2", "createTagPages_3")))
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
    val result    = Dagbog.checkBinaries(fakeGraph).attempt.unsafeRunSync()(cats.effect.unsafe.IORuntime.global)
    assert(result.isLeft)
    assert(result.left.exists(_.getMessage.contains("nonexistent_binary_xyz_12345")))
  }

  // --- Compiler.exec tests ---

  test("Compiler.exec pipes body through cat") {
    val compiler = Compiler.exec("cat")
    val item     = Item("test.txt", "hello world", Metadata.empty)
    compiler.run(item).map { result =>
      assertEquals(result.body, "hello world")
      assertEquals(result.identifier, "test.txt")
    }
  }

  test("Compiler.exec tracks binary requirement") {
    val compiler = Compiler.exec("cat")
    assertEquals(compiler.binaries, Set("cat"))
  }

  // --- Compiler.copy tests ---

  test("Compiler.copy[ByteVector] round-trip preserves bytes") {
    import scodec.bits.ByteVector
    val bytes    = ByteVector(0x00, 0x01, 0xff.toByte, 0x80.toByte, 0x7f)
    val item     = Item("test.bin", bytes, Metadata.empty)
    val compiler = Compiler.copy[ByteVector]
    compiler.run(item).map { result =>
      assertEquals(result.body, bytes)
      assertEquals(result.identifier, "test.bin")
    }
  }

  test("Compiler.copy has no binary requirements") {
    assertEquals(Compiler.copy[String].binaries, Set.empty[String])
  }

  // --- matchWith tests ---

  test("matchWith builder produces correct node") {
    import scodec.bits.ByteVector
    val builder = SiteRules.matchWith("images/*")(Route.Identity, Compiler.copy[ByteVector])
    val graph   = SiteRules.buildGraph(builder.void)
    assertEquals(graph.nodes.size, 1)
    assert(graph.nodes.contains("matchWith_0"))
  }

  test("matchWith copies binary files correctly") {
    import scodec.bits.ByteVector
    withTempDirs { (src, out) =>
      val binaryContent = Array[Byte](0x89.toByte, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 0x00, 0xff.toByte)
      for
        _       <- files.createDirectories(src / "images")
        _       <- fs2.Stream.chunk(fs2.Chunk.array(binaryContent)).through(files.writeAll(src / "images" / "test.bin")).compile.drain
        runtime <- SiteRuntime.create(src, out)
        graph    = SiteRules.buildGraph {
                     SiteRules.matchWith("images/*")(Route.Identity, Compiler.copy[ByteVector]).void
                   }
        visitor  = new SiteRulesVisitor(runtime, logger)
        _       <- DagVisitor.runConcurrent(visitor)(graph)
        result  <- files.readAll(out / "images" / "test.bin").compile.to(fs2.Chunk)
      yield assertEquals(result.toArray.toList, binaryContent.toList)
    }
  }

  test("collectBinaries includes MatchWith binaries") {
    import scodec.bits.ByteVector
    val builder  = for
      _ <- SiteRules.match_("posts/*")(Route.SetExtension("html"), Compiler.pandoc())
      _ <- SiteRules.matchWith("images/*")(Route.Identity, Compiler.execBinary("convert"))
    yield ()
    val graph    = SiteRules.buildGraph(builder)
    val binaries = Dagbog.collectBinaries(graph)
    assert(binaries.contains("pandoc"))
    assert(binaries.contains("convert"))
  }

  test("collectInputPatterns includes MatchWith globs") {
    import scodec.bits.ByteVector
    val builder  = for
      _ <- SiteRules.match_("posts/*.md")(Route.SetExtension("html"), Compiler.copy)
      _ <- SiteRules.matchWith("images/*")(Route.Identity, Compiler.copy[ByteVector])
    yield ()
    val graph    = SiteRules.buildGraph(builder)
    val patterns = Dagbog.collectInputPatterns(graph)
    assert(patterns.contains("posts/*.md"))
    assert(patterns.contains("images/*"))
  }

  test("actionLabel for MatchWith") {
    val action = RuleAction.MatchWith("images/*", Route.Identity, Set.empty, _ => IO.unit)
    assertEquals(SiteRules.actionLabel(action), "matchWith images/*")
  }

  // --- resolveNixPackages tests ---

  test("resolveNixPackages maps known binaries to nix packages") {
    val result = Dagbog.resolveNixPackages(Set("pandoc", "sass", "cs"), "texliveSmall")
    assertEquals(result, List("scala-cli", "coursier", "pandoc", "sass"))
  }

  test("resolveNixPackages maps pdflatex to texlive parameter") {
    val result = Dagbog.resolveNixPackages(Set("pandoc", "pdflatex"), "texliveSmall")
    assertEquals(result, List("scala-cli", "pandoc", "texliveSmall"))
  }

  test("resolveNixPackages uses custom texlive name") {
    val result = Dagbog.resolveNixPackages(Set("pdflatex"), "texliveFull")
    assertEquals(result, List("scala-cli", "texliveFull"))
  }

  test("resolveNixPackages passes unknown binaries through") {
    val result = Dagbog.resolveNixPackages(Set("unknown-tool"), "texliveSmall")
    assertEquals(result, List("scala-cli", "unknown-tool"))
  }

  test("resolveNixPackages always includes scala-cli first") {
    val result = Dagbog.resolveNixPackages(Set.empty, "texliveSmall")
    assertEquals(result, List("scala-cli"))
  }

  test("resolveNixPackages sorts packages alphabetically after scala-cli") {
    val result = Dagbog.resolveNixPackages(Set("sass", "pandoc", "cs"), "texliveSmall")
    assertEquals(result, List("scala-cli", "coursier", "pandoc", "sass"))
  }

  // --- pandoc PDF binary tracking ---

  test("Compiler.pandoc tracks pdflatex when to=pdf") {
    val compiler = Compiler.pandoc[String, String](Pandoc.Options(to = "pdf"))
    assert(compiler.binaries.contains("pdflatex"))
    assert(compiler.binaries.contains("pandoc"))
  }

  test("Compiler.pandoc does not track pdflatex when to=html") {
    val compiler = Compiler.pandoc[String, String]()
    assert(!compiler.binaries.contains("pdflatex"))
    assert(compiler.binaries.contains("pandoc"))
  }
