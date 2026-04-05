package net.andimiller.dagbog

import java.time.LocalDate
import java.time.format.DateTimeFormatter

/** Configuration for RSS/Atom feed generation */
case class FeedConfiguration(
    title: String,
    description: String,
    authorName: String,
    authorEmail: String,
    root: String
)

/** RSS and Atom feed generation using scala-xml */
object Feed:

  private val atomDateFormat = DateTimeFormatter.ofPattern("yyyy-MM-dd'T'00:00:00'Z'")

  private val rfc822Format = DateTimeFormatter.ofPattern("EEE, dd MMM yyyy 00:00:00 '+0000'", java.util.Locale.ENGLISH)

  private def itemUrl(config: FeedConfiguration, item: Item[String]): String =
    val root = config.root.stripSuffix("/")
    val path = item.identifier.stripPrefix("/")
    s"$root/$path"

  private def itemDate(item: Item[String]): Option[LocalDate] =
    ItemDate.extract(item)

  private def itemTitle(item: Item[String]): String =
    item.metadata.getString("title").getOrElse(item.identifier)

  /** Render an Atom feed (RFC 4287) */
  def renderAtom(config: FeedConfiguration, items: List[Item[String]], feedPath: String): scala.xml.Elem =
    val root    = config.root.stripSuffix("/")
    val feedUrl = s"$root/$feedPath"
    val updated = items.flatMap(itemDate).sorted.lastOption.map(_.format(atomDateFormat)).getOrElse("1970-01-01T00:00:00Z")
    <feed xmlns="http://www.w3.org/2005/Atom">
      <title>{config.title}</title>
      <link href={feedUrl} rel="self"/>
      <link href={root + "/"}/>
      <id>{feedUrl}</id>
      <updated>{updated}</updated>
      <author>
        <name>{config.authorName}</name>
        <email>{config.authorEmail}</email>
      </author>
      {
      items.map { item =>
        val url       = itemUrl(config, item)
        val published = itemDate(item).map(_.format(atomDateFormat)).getOrElse("")
        <entry>
          <title>{itemTitle(item)}</title>
          <link href={url}/>
          <id>{url}</id>
          <published>{published}</published>
          <updated>{published}</updated>
          <content type="html">{item.body}</content>
        </entry>
      }
    }
    </feed>

  /** Render an RSS 2.0 feed */
  def renderRss(config: FeedConfiguration, items: List[Item[String]], feedPath: String): scala.xml.Elem =
    val root    = config.root.stripSuffix("/")
    val feedUrl = s"$root/$feedPath"
    <rss version="2.0" xmlns:atom="http://www.w3.org/2005/Atom">
      <channel>
        <title>{config.title}</title>
        <link>{root + "/"}</link>
        <description>{config.description}</description>
        <atom:link href={feedUrl} rel="self" type="application/rss+xml"/>
        {
      items.map { item =>
        val url     = itemUrl(config, item)
        val pubDate = itemDate(item).map(_.format(rfc822Format)).getOrElse("")
        <item>
            <title>{itemTitle(item)}</title>
            <link>{url}</link>
            <guid>{url}</guid>
            <pubDate>{pubDate}</pubDate>
            <description>{item.body}</description>
          </item>
      }
    }
      </channel>
    </rss>
