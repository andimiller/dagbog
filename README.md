# dagbog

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

object Site extends DagbogApp("blog", "My Blog"):

  def rules: SiteEnv ?=> SiteRules.Builder[Unit] = for
    posts <- SiteRules.match_("posts/*")(
      Route.SetExtension("html"),
      Compiler.pandoc()
    )
    _ <- SiteRules.match_("css/*.scss")(Route.SetExtension("css"), Compiler.sass)
    _ <- SiteRules.match_("images/*")(Route.Identity, Compiler.copy)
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
| `match_(glob)(route, compiler)` | Match files, transform and write them |
| `match_(glob)(dep)(route, compiler, templates, ctxFactory)` | Same, with a dependency and template pipeline |
| `create(path)(deps) { ... }` | Generate a file from dependency outputs |
| `buildTags(glob, pattern)` | Build a tag index from post metadata |
| `tagsRules(tags) { ... }` | Generate one page per tag |
| `loadAll(glob)` | Load items without writing (producer only) |

### Compilers

Compilers are composable content pipelines. Chain them with `|+|` (monoid) and extend them with `.applyTemplate()` and `.relativizeUrls`:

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
| `pandoc(options)` | Markdown to HTML via pandoc |
| `sass` | SCSS to CSS via sass |
| `mdoc(version, scalaVersion)` | Scala mdoc (reads `mdoc-deps` from frontmatter) |
| `copy` | Binary file copy |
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
| `tagsField(field, tags)` | Rendered tag links from `tags` metadata |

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

Posts use YAML frontmatter:

```markdown
---
title: My Post
tags: scala, fp
---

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
