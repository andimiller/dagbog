---
title: Why Functional Programming?
tags: scala, functional programming
og-description: A brief case for functional programming in Scala
---

<!--start-teaser-->
Functional programming brings clarity and safety to codebases. Here is why
it matters.
<!--end-teaser-->

## Referential Transparency

A function is referentially transparent if you can replace any call with its
result without changing the program's behaviour. This makes code easier to
reason about and test.

## Composition Over Inheritance

FP favours composing small functions rather than building deep class
hierarchies:

```scala
val process = validate andThen transform andThen persist
```

## Effect Systems

Libraries like **cats-effect** let you describe side effects as values,
keeping your core logic pure while still interacting with the outside world:

```scala
for
  data <- IO(fetchData())
  _    <- IO(writeFile(data))
yield ()
```

The result is code that is testable, composable, and easy to refactor.
