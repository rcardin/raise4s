---
title: React to errors
description: Ignore an error, consume it in a callback, or observe it.
---

The examples use the `User` type and the `findUserById` function of [Getting started](/raise4s/tutorials/getting-started/).

Some blocks of code return `Unit` and only do side effects. The library has two handlers for such blocks.

The `ignore` function executes the block and ignores the error, if any:

```scala
def sendNotification(user: User): Unit raises String =
  if (user.name.isEmpty) Raise.raise("The user has no name")

Raise.ignore {
  sendNotification(User("42", ""))
}
```

The `onError` function executes the block and calls a callback with the error, if any. The callback consumes the error:

```scala
Raise.onError {
  sendNotification(User("42", ""))
} { error =>
  println(s"Failed to send the notification: $error")
}
```

The `tapError` function is different. It calls a callback with the error and then raises the same error again to the outer `Raise[E]` context. If the block has no error, the library does not call the callback, and the function returns the result of the block. Use it to write a log of the error without a change to the error flow:

```scala
val maybeUser: Either[Error, User] = Raise.either {
  Raise.tapError[Error, User] {
    findUserById("43")
  } { error =>
    println(s"Observed error: $error")
  }
}
// Prints "Observed error: UserNotFound(43)"
// maybeUser is Left(UserNotFound("43"))
```

For `onError` and `tapError`, an exception that the callback throws goes to the caller.
