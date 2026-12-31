---
title: The Raise DSL
description: Where the library comes from, and how a function that raises errors runs.
---

Initially, the library was a port of the Raise DSL from the Arrow Kt Kotlin library. Now, it has diverged from the original library and has become a new library, implementing the effect of failing with a typed error. The API is aligned with the `Raise` effect of the [yaes](https://github.com/yaes-io/yaes) library.

The page [Getting started](/raise4s/tutorials/getting-started/) defines the `findUserById` function and the types that the examples use.

The `Raise { ... }` function lifts a block of code into the context `Raise[E] ?=> A`:

```scala
def aliceUser: User raises UserNotFound = Raise { User("42", "Alice") }
```

A function can also raise an error each time:

```scala
def userNotFound: User raises UserNotFound = Raise.raise(UserNotFound("42"))
```

One advantage of the `Raise[E]` context is that the return type of the function shows only the happy path. This is important when we compose functions that can raise errors.

As the [compiler error](/raise4s/tutorials/getting-started/#the-raise-dsl-in-scala) shows, the Raise DSL uses implicit resolution. To execute a function that uses the Raise DSL, we must supply an instance of the `Raise[E]` type for the error type `E`. The most generic way to do this is the `fold` function. The function has three parameter lists:

```scala
Raise.fold {
  findUserById("43")
} { error =>
  println(s"User not found: $error")
} { user =>
  println(s"User found: $user")
}
```

The first parameter is the block that we want to execute. The second parameter, `onError`, is a function that the library calls when the block raises a logical typed error of type `E`. The third parameter, `onSuccess`, is a function that the library calls when the block returns a value of type `A`, which is the happy path. The two handlers return a value of the same type `B`.

You can also use the names of the parameters:

```scala
val message: String = Raise.fold {
  findUserById("43")
}(onError = error => s"User not found: $error")(onSuccess = user => s"User found: $user")
```

The `fold` function "consumes" the context. It creates an instance of the `Raise[E]` type and executes the block in the context of that instance.

The `fold` function does not catch exceptions. An exception that the block throws goes to the caller.

If you only want the result or the error, use the `run` function. It returns a union type:

```scala
val maybeUser: Error | User = Raise.run {
  findUserById("42")
}
```
