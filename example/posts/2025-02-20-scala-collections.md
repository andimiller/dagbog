---
title: Scala Collections Tips
tags: scala, programming
og-description: Useful patterns for working with Scala collections
---

<!--start-teaser-->
Scala's collections library is one of its strongest features. Here are a few
patterns I find useful.
<!--end-teaser-->

## Grouping and Folding

The `groupBy` method paired with `mapValues` is great for building indexes:

```scala
val byTag = posts.groupBy(_.tag).view.mapValues(_.sortBy(_.date)).toMap
```

## Lazy Evaluation with LazyList

When working with potentially large sequences, `LazyList` avoids computing
elements you never use:

```scala
val fibs: LazyList[BigInt] =
  BigInt(0) #:: BigInt(1) #:: fibs.zip(fibs.tail).map(_ + _)
```

## Collect for Partial Matching

Use `collect` instead of `filter` + `map` for cleaner code:

```scala
val names = items.collect { case Item(name, true) => name }
```
