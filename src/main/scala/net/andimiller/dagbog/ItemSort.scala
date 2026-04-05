package net.andimiller.dagbog

import java.time.LocalDate

/** Sorting helpers for lists of items. Items without a parseable date sort to the end. */
object ItemSort:

  /** Most recent items first. Items without dates sort to the end. */
  def recentFirst(items: List[Item[String]]): List[Item[String]] =
    val (dated, undated) = items.partition(i => ItemDate.extract(i).isDefined)
    dated.sortBy(i => ItemDate.extract(i).get)(Ordering[LocalDate].reverse) ++ undated

  /** Oldest items first. Items without dates sort to the end. */
  def chronological(items: List[Item[String]]): List[Item[String]] =
    val (dated, undated) = items.partition(i => ItemDate.extract(i).isDefined)
    dated.sortBy(i => ItemDate.extract(i).get) ++ undated
