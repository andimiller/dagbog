# dagbog

**dagbog** — Danish for "diary", literally *dag* (day) + *bog* (book). Also a nod to how it builds your site as a **DAG** (directed acyclic graph).

A [Hakyll](https://jaspervdj.be/hakyll/)-inspired static site generator for Scala 3.

## What is dagbog?

dagbog brings Hakyll's declarative approach to Scala 3: you define site rules as composable compilers, route mappings, and templates — and dagbog figures out the rest.

The core idea is that your site build is a **directed acyclic graph**. Each rule is a node, dependencies are edges, and independent rules run in parallel automatically. You declare *what* your site looks like, not *how* to build it.

Built with cats-effect and fs2, dagbog is purely functional from top to bottom.

## Quick start

The easiest way to use dagbog is as a scala-cli script:

```scala
#!/usr/bin/env nix-shell
#!nix-shell -i "scala-cli shebang" -p scala-cli pandoc sass coursier

//> using scala 3.3.4
//> using dep net.andimiller::dagbog:0.1.0-SNAPSHOT

import cats.effect.IO
import cats.syntax.all.*
import net.andimiller.dagbog.*
import net.andimiller.dagbog.cli.DagbogApp
import scodec.bits.ByteVector

object Site extends DagbogApp("blog", "My Blog"):

  def rules: SiteEnv ?=> SiteRules.Builder[Unit] = for
    posts <- SiteRules.match_("posts/*")(
      Route.SetExtension("html"),
      Compiler.pandoc()
    )
    _ <- SiteRules.match_("css/*.scss")(Route.SetExtension("css"), Compiler.sass)
    _ <- SiteRules.matchWith("images/*")(Route.Identity, Compiler.copy[ByteVector])
  yield ()
```

Then run it:

```
./Site.scala build          # build the site into _site/
./Site.scala serve          # build and serve on localhost:8080
./Site.scala watch          # rebuild on changes + live serve
./Site.scala clean          # delete _site/
./Site.scala graph          # print a Mermaid flowchart of the build DAG
```

Common options: `--source DIR` (default `.`), `--output DIR` (default `_site`), `--host HOST`, `--port PORT`.

## Core concepts

### Rules & the DAG

You define your site as a for-comprehension over `SiteRules.Builder`. Each rule returns a `Ref[A]` — a handle to its output that other rules can depend on:

```scala
def rules: SiteEnv ?=> SiteRules.Builder[Unit] = for
  tags  <- SiteRules.buildTags("posts/*", "tags/*.html")
  posts <- SiteRules.match_("posts/*")(tags)(
             Route.SetExtension("html"),
             Compiler.pandoc(),
             List("templates/post.html", "templates/default.html"),
             (t: Tags) => Context.tagsField("tags", t) |+| Context.default
           )
  _     <- SiteRules.create("index.html")(posts) { allPosts =>
             // ...
           }
yield ()
```

Rules with no dependency between them run concurrently. The `graph` command visualises the DAG as a Mermaid diagram so you can inspect parallelism.

Available rule constructors:

| Constructor | Purpose |
|---|---|
| `match_(glob)(route, compiler)` | Match text files, transform and write them |
| `match_(glob)(dep)(route, compiler, templates, ctxFactory)` | Same, with a dependency and template pipeline |
| `matchWith[I, O](glob)(route, compiler)` | Match files with custom reader/writer types (e.g. binary, cross-type) |
| `create(path)(deps) { ... }` | Generate a file from dependency outputs |
| `buildTags(glob, pattern)` | Build a tag index from post metadata |
| `createTagPages(tags)(matchRefs...) { ... }` | Generate one page per tag |
| `createPages(deps) { ... }` | Generate multiple pages from dependency outputs (e.g. pagination) |
| `loadAll(glob)` | Load items without writing (producer only) |

### Items, Readers & Writers

An `Item[A]` is a file in transit — it carries an identifier (path), a body of type `A`, and YAML frontmatter metadata.

`ItemReader[T]` and `ItemWriter[T]` are type classes that handle loading and writing items. Built-in instances are provided for `String` (UTF-8 text with YAML frontmatter parsing) and `ByteVector` (raw bytes). You can provide your own instances for custom types.

The `matchWith` rule connects these together — it reads files with an `ItemReader[I]`, transforms them through a `Compiler[I, O]`, and writes the result with an `ItemWriter[O]`. Input and output types can differ, enabling cross-type pipelines (e.g. read SVG as `String`, compile to `ByteVector` PNG):

```mermaid
flowchart LR
    Source["Source file\n(on disk)"]
    Reader["ItemReader[I]"]
    ItemI["Item[I]"]
    Compiler["Compiler[I, O]"]
    ItemO["Item[O]"]
    Writer["ItemWriter[O]"]
    Output["Output file\n(on disk)"]

    Source --> Reader --> ItemI --> Compiler --> ItemO --> Writer --> Output
```

### Compilers

A `Compiler[I, O]` transforms an `Item[I]` into an `Item[O]`. Compilers compose via `|+|` (monoid) and extend with `.applyTemplate()` and `.relativizeUrls`:

```scala
// markdown -> html via pandoc
Compiler.pandoc()

// mdoc (executable Scala snippets) then pandoc
Compiler.mdoc() |+| Compiler.pandoc()

// apply templates in sequence
Compiler.pandoc()
  .applyTemplate("templates/post.html", ctx)
  .applyTemplate("templates/default.html", ctx)
  .relativizeUrls
```

Built-in compilers:

| Compiler | Description |
|---|---|
| `copy[T]` | Pass-through — works for any type (`String`, `ByteVector`, etc.) |
| `pandoc(options)` | Markdown to HTML via pandoc |
| `sass` | SCSS to CSS via sass |
| `mdoc(version, scalaVersion)` | Scala mdoc (reads `mdoc-deps` from frontmatter) |
| `exec(cmd, args)` | Pipe text body through an external command's stdin/stdout |
| `execBinary(cmd, args)` | Pipe binary body through an external command's stdin/stdout |
| `execBinaryFile(cmd)(args)` | Run a command that operates on file paths (e.g. ImageMagick) |
| `makeItem(body)` | Create an item from a string |
| `getResourceBody` | Read the source file body |

### Context

Context provides template variables. Combine contexts with `|+|` — the left side takes precedence:

```scala
val ctx = Context.const("title", "Archive")
  |+| Context.list("posts", Context.default, posts)
  |+| Context.dateFromFilename("date", "yyyy-MM-dd")
  |+| Context.tagsField("tags", tags)
  |+| Context.default
```

| Constructor | Provides |
|---|---|
| `default` | `body`, `url`, plus all frontmatter fields |
| `const(key, value)` | A single string variable |
| `constBool(key, value)` | A single boolean variable |
| `list(key, itemCtx, items)` | A list for `$for(key)$` loops |
| `dateFromFilename(field, format)` | Date extracted from `YYYY-MM-DD-slug` filenames |
| `dateField(field, format)` | Date from filename first, then `date`/`published` metadata fallback |
| `dateFromMetadata(field, format)` | Date from metadata fields only |
| `tagsField(field, tags)` | Rendered tag links from `tags` metadata |
| `teaserField(field)` | Teaser HTML extracted from body via comment markers (see [Teasers](#teasers)) |

### Routes

Routes map input paths to output paths:

```scala
Route.Identity                    // keep path unchanged
Route.SetExtension("html")       // posts/hello.md -> posts/hello.html
Route.Custom(p => p.replace("mdoc-posts/", "posts/"))
```

### Templates

dagbog uses Hakyll-style templates:

```html
<h1>$title$</h1>
$if(date)$<p class="date">$date$</p>$endif$
$body$

$for(posts)$
  <li><a href="$url$">$title$</a></li>
$sep$
$endfor$

$partial("templates/header.html")$
```

| Syntax | Description |
|---|---|
| `$var$` | Variable substitution |
| `$body$` | Insert the item's body content |
| `$if(x)$...$endif$` | Conditional |
| `$if(x)$...$else$...$endif$` | Conditional with else |
| `$for(xs)$...$endfor$` | Loop over a list |
| `$for(xs)$...$sep$...$endfor$` | Loop with separator |
| `$partial("path")$` | Include another template |
| `$$` | Escaped dollar sign |

### Teasers

Teasers let you show a short excerpt on index/archive pages while keeping the full content on the post page. Wrap the teaser portion of your markdown with `<!--start-teaser-->` / `<!--end-teaser-->` HTML comments:

```markdown
---
title: My Post
---
<!--start-teaser-->
This paragraph appears on both the index page and the full post.
<!--end-teaser-->

## The rest of the post

This only appears on the full post page.
```

Since pandoc passes HTML comments through unchanged and browsers don't render them, no special compiler step is needed — just use `Compiler.pandoc()` as normal. The teaser is extracted directly from the compiled HTML body by `Context.teaserField`:

```scala
posts <- SiteRules.match_("posts/*.md")(
  Route.SetExtension("html"),
  Compiler.pandoc()
)

_ <- SiteRules.create("index.html")(posts) { allPosts =>
  val ctx = Context.list("posts", Context.teaserField("teaser") |+| Context.default, allPosts)
    |+| Context.default
  // ...
}
```

```html
$for(posts)$
  <li>
    <a href="$url$">$title$</a>
    $if(teaser)$<div class="teaser">$teaser$</div>$endif$
  </li>
$endfor$
```

Posts without teaser markers simply won't have a `$teaser$` variable — the `$if(teaser)$` guard handles this gracefully.

### Atom / RSS feeds

Generate feeds using `Feed.renderAtom` or `Feed.renderRss` inside a `create` rule:

```scala
val feedConfig = FeedConfiguration(
  title = "My Blog",
  description = "A blog about Scala",
  authorName = "Author Name",
  authorEmail = "author@example.com",
  root = "https://example.com"
)

_ <- SiteRules.create("atom.xml")(posts) { allPosts =>
  val sorted = ItemSort.recentFirst(allPosts).take(20)
  val xml = Feed.renderAtom(feedConfig, sorted, "atom.xml")
  IO.pure(Item("atom.xml",
    """<?xml version="1.0" encoding="UTF-8"?>""" + "\n" + xml.toString,
    Metadata.empty))
}
```

Both `renderAtom` and `renderRss` read `title` from post metadata and dates via `ItemDate.extract` (filename first, then `date`/`published` metadata). Add an autodiscovery link in your default template:

```html
<link rel="alternate" type="application/atom+xml" title="My Blog" href="/atom.xml">
```

### Sorting

`ItemSort` provides semantic sorting helpers that use `ItemDate` to extract dates from filenames and metadata:

```scala
val recent = ItemSort.recentFirst(allPosts)    // newest first
val oldest = ItemSort.chronological(allPosts)  // oldest first
```

Items without a parseable date sort to the end.

### Pagination

Split a list of items across multiple pages:

```scala
_ <- SiteRules.createPages(posts) { allPosts =>
  val sorted = ItemSort.recentFirst(allPosts)
  val pages = Paginate.paginate(sorted, perPage = 10, n => s"posts/page/$n/index.html")
  pages.traverse { page =>
    val ctx = Paginate.pageContext(page, Context.default)
      |+| Context.const("title", s"Page ${page.pageNumber}")
      |+| Context.default
    Compiler.makeItem("")
      .applyTemplate("templates/archive.html", ctx)
      .applyTemplate("templates/default.html", ctx)
      .run(Item(page.pageUrl, "", Metadata.empty))
      .map(item => (page.pageUrl, item))
  }
}
```

`Paginate.pageContext` provides these template variables:

| Variable | Description |
|---|---|
| `$items$` | List of items on this page (for `$for(items)$`) |
| `$pageNumber$` | Current page number |
| `$totalPages$` | Total number of pages |
| `$hasPreviousPage$` | Boolean for conditional links |
| `$hasNextPage$` | Boolean for conditional links |
| `$previousPageUrl$` | URL of the previous page |
| `$nextPageUrl$` | URL of the next page |
| `$firstPageUrl$` | URL of the first page |
| `$lastPageUrl$` | URL of the last page |

## Project structure

A typical dagbog site looks like this:

```
my-site/
  Site.scala            # site definition (extends DagbogApp)
  posts/
    2025-03-10-my-post.md
  mdoc-posts/           # posts with executable Scala snippets
    2025-04-01-cats-intro.md
  templates/
    default.html
    post.html
    index.html
    archive.html
    tag.html
  css/
    style.scss
  images/
    photo.jpg
  _site/                # build output (generated)
```

Posts use YAML frontmatter. Teaser markers are optional:

```markdown
---
title: My Post
tags: scala, fp
---
<!--start-teaser-->
A short intro shown on index pages.
<!--end-teaser-->

Post content here...
```

## Prerequisites

dagbog shells out to external tools for certain compilers. These are checked at build time — you'll get a clear error if one is missing.

| Tool | Used by | Install |
|---|---|---|
| [pandoc](https://pandoc.org/) | `Compiler.pandoc()` | Package manager or pandoc.org |
| [sass](https://sass-lang.com/) | `Compiler.sass` | `npm install -g sass` or package manager |
| [coursier](https://get-coursier.io/) | `Compiler.mdoc()` | `cs` CLI from get-coursier.io |

## Building dagbog from source

```
git clone https://github.com/andimiller/dagbog.git
cd dagbog
sbt compile
```

Requires sbt and Scala 3.3.4.
