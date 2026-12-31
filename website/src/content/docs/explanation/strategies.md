---
title: Strategies
description: How to define what happens when a function raises an error.
---

A _strategy_ is the way we handle the errors that a function raises. The `raise4s` library gives you many predefined strategies. For example, you can `fold` on a function, `run` it, `either` it, `option` it, and so on.

You can also define your own strategy. To do so, define a new instance of the `Raise[E]` type. The `Raise[E]` type is an alias of the `Raise.Unsafe[E]` trait, which defines how to handle the errors of type `E`:

```scala
type Raise[E] = Raise.Unsafe[E]

trait Unsafe[-E] {
  def raise(error: => E): Nothing
}
```

For example, you can define a strategy that throws an exception for each error that a function raises:

```scala
def loadConfiguration(file: String): Configuration raises ConfigurationError = ???

given Raise[Any] = new Raise.Unsafe[Any] {
  def raise(error: => Any): Nothing = throw new RuntimeException(error.toString)
}
val configuration = loadConfiguration("app.conf")
```

## `rethrowError` Strategy

The library has a predefined strategy for the errors of type `Throwable`. The `Raise.rethrowError` instance throws each error that the code raises. Use it at the border with code that uses exceptions:

```scala
def program(using Raise[Throwable]): Int = {
  Raise.raise(new RuntimeException("Something went wrong"))
  42
}

// Throws the RuntimeException
program(using Raise.rethrowError)
```

## `MapError` Strategy

The library defines a `withError` function to map an error that a function raises to an error of a different type:

```scala
val actual = Raise.either {
  Raise.withError[Int, String, Int](s => s.length) {
    Raise.raise("error")
  }
}
actual should be(Left(5))
```

In the above example, we map the error of type `String` that the block raises into an error of type `Int`. The `withError` function needs two lambdas. The first lambda maps the error, and the second lambda is the block that raises the error.

A dedicated strategy gives the same result. The `MapError` strategy maps an error of type `From` into an error of type `To`. The library defines the strategy as follows:

```scala
type MapError[From, To] = Raise.UnsafeMapError[From, To]

trait UnsafeMapError[From, To] extends Unsafe[From] {
  def map(error: From): To
}
```

To create the strategy, give the mapping function to the `MapError { ... }` constructor. The constructor needs a `Raise[To]` instance in the scope, because the strategy raises the mapped error to that instance:

```scala
import in.rcard.raise4s.Raise.MapError

val finalLambda: Raise[Int] ?=> String = {
  given MapError[String, Int] = MapError { _.length }
  Raise.raise("Oops!")
}
val result: Int | String = Raise.run(finalLambda)
result shouldBe 5
```

The code in the block shows only the happy path. The strategy defines how to handle the errors in a dedicated place.

The `mapTo` infix type is an alias of `MapError`. With the alias, a `given` instance or a `using` clause reads as a sentence, in the same way as the `raises` infix type. The alias is an addition of this library. The yaes library does not have it. Import the alias from the `Raise` object:

```scala
import in.rcard.raise4s.Raise.MapError
import in.rcard.raise4s.Raise.mapTo

case class User(id: String)

def findUser(id: String): User raises String = Raise.raise(s"User $id not found")

def loadUser(id: String)(using String mapTo Int): User = findUser(id)

val program: User raises Int = {
  given (String mapTo Int) = MapError { _.length }
  loadUser("42")
}
val result: Int | User = Raise.run(program)
result shouldBe 17
```

The result is `17` because that is the length of the message `User 42 not found`.
