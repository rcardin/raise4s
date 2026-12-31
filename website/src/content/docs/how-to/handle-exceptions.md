---
title: Handle exceptions
description: Change an exception into a typed error with the catching function.
---

An exception that the code throws in the `Raise[E]` context goes up the stack. The library does not change it into a logical typed error. To change an exception into a typed error, use the `catching` function. The function has two forms.

The examples use the `User` and `Error` types of [Getting started](/raise4s/tutorials/getting-started/).

The first form maps an exception to an error of type `E`. The second parameter is a function from `Throwable` to `E`:

```scala
def findUserByIdWithEx(id: String): User =
  if (id == "42") User(id, "Alice")
  else throw new IllegalArgumentException(s"User not found with id: $id")

val maybeUser: Either[Error, User] =
  Raise.either {
    Raise.catching {
      findUserByIdWithEx("43")
    } { _ => UserNotFound("43") }
  }
```

The library calls the mapping function for each non-fatal exception. Thus, the function must handle each `Throwable` that it can receive.

The second form raises the exceptions of type `E` as they are. The first type parameter is the type of the exception to catch. The second type parameter is the type of the result:

```scala
val maybeUser: Either[IllegalArgumentException, User] =
  Raise.either {
    Raise.catching[IllegalArgumentException, User] {
      findUserByIdWithEx("43")
    }
  }
```

The second form also catches the subclasses of `E`. It throws again an exception of a different type.

The two forms do not catch fatal exceptions. The page [Convert to wrapped types](/raise4s/how-to/convert-to-wrapped-types/) shows the `either` function.
