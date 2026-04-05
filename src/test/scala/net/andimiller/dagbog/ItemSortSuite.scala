package net.andimiller.dagbog

import munit.FunSuite

class ItemSortSuite extends FunSuite:

  val post1  = Item("posts/2023-01-15-first.html", "", Metadata.empty)
  val post2  = Item("posts/2023-06-20-second.html", "", Metadata.empty)
  val post3  = Item("posts/2024-03-10-third.html", "", Metadata.empty)
  val noDate = Item("posts/about.html", "", Metadata.empty)

  test("recentFirst sorts newest first") {
    val sorted = ItemSort.recentFirst(List(post1, post3, post2))
    assertEquals(sorted.map(_.identifier), List(post3.identifier, post2.identifier, post1.identifier))
  }

  test("chronological sorts oldest first") {
    val sorted = ItemSort.chronological(List(post3, post1, post2))
    assertEquals(sorted.map(_.identifier), List(post1.identifier, post2.identifier, post3.identifier))
  }

  test("recentFirst puts dateless items at end") {
    val sorted = ItemSort.recentFirst(List(noDate, post1, post2))
    assertEquals(sorted.map(_.identifier), List(post2.identifier, post1.identifier, noDate.identifier))
  }

  test("chronological puts dateless items at end") {
    val sorted = ItemSort.chronological(List(noDate, post2, post1))
    assertEquals(sorted.map(_.identifier), List(post1.identifier, post2.identifier, noDate.identifier))
  }

  test("recentFirst handles empty list") {
    assertEquals(ItemSort.recentFirst(Nil), Nil)
  }

  test("chronological handles empty list") {
    assertEquals(ItemSort.chronological(Nil), Nil)
  }

  test("recentFirst with metadata dates") {
    val metaPost = Item("posts/meta.html", "", Metadata(Map("date" -> MetaValue.Str("2025-01-01"))))
    val sorted   = ItemSort.recentFirst(List(post1, metaPost))
    assertEquals(sorted.map(_.identifier), List(metaPost.identifier, post1.identifier))
  }
