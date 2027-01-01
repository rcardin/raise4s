---
title: Convert to wrapped types
description: Go from the Raise context to Either, Option, Try or a nullable value, and back.
---

What if we want to convert a computation in the `Raise[E]` context to an `Either[E, A]`, an `Option[A]`, or a nullable value? The library has a builder for each of these types.

Let's start with `Either[E, A]`. The `either` builder converts the result of the [`findUserById`](/raise4s/tutorials/getting-started/) function to an `Either[Error, User]`:

```scala
val maybeUser: Either[Error, User] =
  Raise.either {
    findUserById("42")
  }
```

If we want to use the data of the user, we can use the `User` instance directly:

```scala
val maybeUserNameInUpperCase: Either[Error, String] =
  Raise.either {
    val user: User = findUserById("42")
    user.name.toUpperCase
  }
```

The code has no calls to `map` functions and no `match` expressions. This is the power of Scala direct style.

The `value` function does the opposite conversion, from an `Either[E, A]` to the `Raise[E]` context. The `value` function is an extension method in the `Raise` object, thus you must import it:

```scala
import in.rcard.raise4s.Raise.value

val userNameInUpperCaseRaiseLambda: Raise[Error] ?=> String = maybeUserNameInUpperCase.value
```

The `value` function is very useful when we compose functions that return an `Either[E, A]`:

```scala
val one: Either[Nothing, Int] = Right(1)
val two: Either[Nothing, Int] = Right(2)
val three = Raise.either {
  val oneValue = one.value
  val twoValue = two.value
  oneValue + twoValue
}
```

The `value` function calls the `raise` function if the `Either` instance is a `Left`. If not, it returns the value that the `Right` instance contains. The example shows how to compose functions that return an `Either[E, A]` without any `flatMap` function.

The `option` builder converts a computation to an `Option[A]`. The block must raise `None` as the error:

```scala
def findUserByIdWithNone(id: String): User raises None.type =
  if (id == "42") User(id, "Alice") else Raise.raise(None)

val maybeUserWithOpt: Option[User] =
  Raise.option {
    findUserByIdWithNone("42")
  }
```

The `nullable` builder converts a computation to a value of type `A | Null`. The block must raise `null` as the error:

```scala
def findUserByIdWithNull(id: String): User raises Null =
  if (id == "42") User(id, "Alice") else Raise.raise(null)

val maybeUserWithNull: User | Null =
  Raise.nullable {
    findUserByIdWithNull("43")
  }
// maybeUserWithNull is null
```

The `value` function is available for `Option[A]` and `Try[A]` also. For an `Option[A]`, the function raises `None`. For a `Try[A]`, the function raises the `Throwable` of the `Failure`. The example uses the `findUserByIdWithEx` function of [Handle exceptions](/raise4s/how-to/handle-exceptions/):

```scala
import scala.util.Try

val maybeUserWithTry: Try[User] = Try(findUserByIdWithEx("42"))

val userFromTry: Either[Throwable, User] = Raise.either {
  maybeUserWithTry.value
}
```
