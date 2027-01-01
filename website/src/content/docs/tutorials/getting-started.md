---
title: Getting started
description: Add the dependency and write your first function that raises a typed error.
---

## Dependency

The library is available on Maven Central. To use it, add the following dependency to your `build.sbt` files:

```sbt
libraryDependencies += "in.rcard.raise4s" %% "core" % "@VERSION@"
```

The library is only available for Scala 3.

## The `Raise` DSL in Scala

The Raise DSL is a way to handle typed errors in Scala. You do not use a wrapper type for the happy path and the errors. The `Raise[E]` type describes the possibility that a function can raise a logical error of type `E`. A function that can raise an error of type `E` must execute in a scope that can also handle the error. In recent Scala, the name of this approach is _direct style_.

The easiest way to define a function that can raise an error of type `E` is a context function that has `Raise[E]` as the implicit parameter:

```scala
import in.rcard.raise4s.*

case class User(id: String, name: String)

sealed trait Error

case class UserNotFound(id: String) extends Error

def findUserById(id: String): Raise[Error] ?=> User = User(id, "Alice")
```

The `infix type raises` gives a shorter syntax:

```scala
def findUserById(id: String): User raises Error = User(id, "Alice")
```

How do we read the above syntax? The function `findUserById` returns a `User` and can raise an error of type `Error` or any of its subtypes.

The `Raise.raise` function stops the execution and raises an error:

```scala
def findUserById(id: String): User raises Error =
  if (id == "42") User(id, "Alice") else Raise.raise(UserNotFound(id))
```

The compiler checks the type of the error that a function can raise. If we raise an error of a different type, the compiler gives an error:

```scala
def findUserById(id: String): User raises Error =
  if (id == "42") User(id, "Alice") else Raise.raise("User not found")
```

The above code does not compile:

```
[error] 11 |  if (id == "42") User(id, "Alice") else Raise.raise("User not found")
[error]    |                                                                      ^
[error]    |No given instance of type in.rcard.raise4s.Raise.Unsafe[String] was found for parameter eff of method raise in object Raise
[error] one error found
```

To execute a function that raises errors, continue with [The Raise DSL](/raise4s/explanation/the-raise-dsl/).
