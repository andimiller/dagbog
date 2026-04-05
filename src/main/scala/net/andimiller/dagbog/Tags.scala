package net.andimiller.dagbog

import cats.effect.IO

/** Tag index: maps tag names to the posts that have that tag */
case class Tags(
    tagMap: Map[String, List[Item[String]]],
    capturePattern: String
):
  /** Get the output URL for a tag page */
  def tagUrl(tag: String): String =
    val slug = tag.trim.toLowerCase.replaceAll("""\s+""", "-")
    "/" + capturePattern.replace("*", slug)

  /** All tag names */
  def allTags: List[String] = tagMap.keys.toList.sorted

  /** Replace items in tagMap with routed versions, keyed by sourceIdentifier */
  def remap(routedItems: Map[String, Item[String]]): Tags =
    copy(tagMap = tagMap.map { case (tag, items) =>
      tag -> items.map(item => routedItems.getOrElse(item.identifier, item))
    })

object Tags:
  /** Build a tag index from items matching a glob pattern */
  def build(items: List[Item[String]], capturePattern: String): Tags =
    val tagMap = items.foldLeft(Map.empty[String, List[Item[String]]]) { (acc, item) =>
      item.metadata.getString("tags") match
        case Some(tagsStr) =>
          val tags = tagsStr.split(",").map(_.trim).filter(_.nonEmpty).toList
          tags.foldLeft(acc) { (a, tag) =>
            a.updated(tag, a.getOrElse(tag, Nil) :+ item)
          }
        case None          => acc
    }
    Tags(tagMap, capturePattern)
