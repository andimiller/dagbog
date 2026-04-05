---
title: Getting Started with Cats Effect
tags: scala, cats-effect
og-description: A hands-on introduction to Cats Effect IO
mdoc-deps:
  - org.typelevel::cats-effect:3.5.7
---

[Cats Effect](https://typelevel.org/cats-effect/) provides a powerful `IO` monad for modelling effectful computations purely.

## Pure Values

```scala mdoc
import cats.effect.IO
import cats.effect.unsafe.implicits.global

val greeting = IO.pure("Hello from Cats Effect!")
greeting.unsafeRunSync()
```

## Composing Effects

IO values compose with `map` and `flatMap`:

```scala mdoc
val program = IO.pure(21).map(_ * 2)
program.unsafeRunSync()
```

## Error Handling

```scala mdoc
val safe = IO.raiseError[Int](new RuntimeException("boom"))
  .handleError(_ => 42)
safe.unsafeRunSync()
```
