package net.andimiller.dagbog

import munit.CatsEffectSuite

class MetadataSuite extends CatsEffectSuite:

  test("parse basic frontmatter") {
    val content = """---
title: Hello World
---
Body content here"""
    Metadata.parse(content).map { case (meta, body) =>
      assertEquals(meta.getString("title"), Some("Hello World"))
      assertEquals(body.trim, "Body content here")
    }
  }

  test("parse frontmatter with tags") {
    val content = """---
title: "Test Post"
tags: scala, functional programming
---
Body"""
    Metadata.parse(content).map { case (meta, _) =>
      assertEquals(meta.getString("title"), Some("Test Post"))
      assertEquals(meta.getString("tags"), Some("scala, functional programming"))
    }
  }

  test("parse frontmatter with boolean") {
    val content = """---
title: Draft Post
draft: true
---
Body"""
    Metadata.parse(content).map { case (meta, _) =>
      assertEquals(meta.getBool("draft"), Some(true))
    }
  }

  test("parse frontmatter with og-description") {
    val content = """---
title: "Hedgehogs: They Have a Lot of Edges"
og-description: Hedgehogs is an open source Scala library
tags: scala, open source
---
Body"""
    Metadata.parse(content).map { case (meta, _) =>
      assertEquals(meta.getString("title"), Some("Hedgehogs: They Have a Lot of Edges"))
      assertEquals(meta.getString("og-description"), Some("Hedgehogs is an open source Scala library"))
    }
  }

  test("no frontmatter returns empty metadata") {
    val content = "Just some content"
    Metadata.parse(content).map { case (meta, body) =>
      assertEquals(meta.fields, Map.empty[String, MetaValue])
      assertEquals(body, "Just some content")
    }
  }

  test("frontmatter preserves body after separator") {
    val content = """---
title: Test
---

# Heading

Paragraph text"""
    Metadata.parse(content).map { case (_, body) =>
      assert(body.contains("# Heading"))
      assert(body.contains("Paragraph text"))
    }
  }

  test("parse multiple fields") {
    val content = """---
title: "Andi Miller - CV"
author-meta: "Andi Miller"
date: "27th July 2024"
papersize: "a4"
---
Body"""
    Metadata.parse(content).map { case (meta, _) =>
      assertEquals(meta.getString("title"), Some("Andi Miller - CV"))
      assertEquals(meta.getString("author-meta"), Some("Andi Miller"))
      assertEquals(meta.getString("date"), Some("27th July 2024"))
      assertEquals(meta.getString("papersize"), Some("a4"))
    }
  }
