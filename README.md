![GitHub Workflow Status (with branch)](https://img.shields.io/github/actions/workflow/status/rcardin/raise4s/scala.yml?branch=main)
![Maven Central](https://img.shields.io/maven-central/v/in.rcard.raise4s/core_3)
![GitHub release (latest by date)](https://img.shields.io/github/v/release/rcardin/raise4s)
[![javadoc](https://javadoc.io/badge2/in.rcard.raise4s/core_3/javadoc.svg)](https://javadoc.io/doc/in.rcard.raise4s/core_3)

# Raise4s

Initially, the library was a port of the Raise DSL from the Arrow Kt Kotlin library. Now, it has diverged from the original library and has become a new library, implementing the effect of failing with a typed error. The API is aligned with the `Raise` effect of the [yaes](https://github.com/yaes-io/yaes) library.

Available modules are:

* `core`: The Raise DSL for Scala 3.
* [`cats-raise4s`](cats-raise4s/README.md): The Raise DSL for Scala 3 with some useful Cats data structures.
* [`munit-raise4s`](munit-raise4s/README.md): MUnit integration for the Raise DSL.
* [`scalatest-raise4s`](scalatest-raise4s/README.md): ScalaTest integration for the Raise DSL.

(See the README.md files in the subdirectories for more information.)

## Dependency

The library is available on Maven Central. To use it, add the following dependency to your `build.sbt` files:

```sbt
libraryDependencies += "in.rcard.raise4s" %% "core" % "0.5.0"
```

The library is only available for Scala 3.

## Usage

### The `Raise` DSL in Scala

The Raise DSL is a way to handle typed errors in Scala. You do not use a wrapper type for the happy path and the errors. The `Raise[E]` type describes the possibility that a function can raise a logical error of type `E`. A function that can raise an error of type `E` must execute in a scope that can also handle the error. In recent Scala, the name of this approach is _direct style_.

The easiest way to define a function that can raise an error of type `E` is a context function that has `Raise[E]` as the implicit parameter:

```scala 3
import in.rcard.raise4s.*

case class User(id: String, name: String)

sealed trait Error

case class UserNotFound(id: String) extends Error

def findUserById(id: String): Raise[Error] ?=> User = User(id, "Alice")
```

The `infix type raises` gives a shorter syntax:

```scala 3
def findUserById(id: String): User raises Error = User(id, "Alice")
```

How do we read the above syntax? The function `findUserById` returns a `User` and can raise an error of type `Error` or any of its subtypes.

The `Raise.raise` function stops the execution and raises an error:

```scala 3
def findUserById(id: String): User raises Error =
  if (id == "42") User(id, "Alice") else Raise.raise(UserNotFound(id))
```

The compiler checks the type of the error that a function can raise. If we raise an error of a different type, the compiler gives an error:

```scala 3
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

The `Raise { ... }` function lifts a block of code into the context `Raise[E] ?=> A`:

```scala 3
def aliceUser: User raises UserNotFound = Raise { User("42", "Alice") }
```

A function can also raise an error each time:

```scala 3
def userNotFound: User raises UserNotFound = Raise.raise(UserNotFound("42"))
```

One advantage of the `Raise[E]` context is that the return type of the function shows only the happy path. This is important when we compose functions that can raise errors.

As the compiler error shows, the Raise DSL uses implicit resolution. To execute a function that uses the Raise DSL, we must supply an instance of the `Raise[E]` type for the error type `E`. The most generic way to do this is the `fold` function. The function has three parameter lists:

```scala 3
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

```scala 3
val message: String = Raise.fold {
  findUserById("43")
}(onError = error => s"User not found: $error")(onSuccess = user => s"User found: $user")
```

The `fold` function "consumes" the context. It creates an instance of the `Raise[E]` type and executes the block in the context of that instance.

The `fold` function does not catch exceptions. An exception that the block throws goes to the caller.

If you only want the result or the error, use the `run` function. It returns a union type:

```scala 3
val maybeUser: Error | User = Raise.run {
  findUserById("42")
}
```

#### Exceptions

An exception that the code throws in the `Raise[E]` context goes up the stack. The library does not change it into a logical typed error. To change an exception into a typed error, use the `catching` function. The function has two forms.

The first form maps an exception to an error of type `E`. The second parameter is a function from `Throwable` to `E`:

```scala 3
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

```scala 3
val maybeUser: Either[IllegalArgumentException, User] =
  Raise.either {
    Raise.catching[IllegalArgumentException, User] {
      findUserByIdWithEx("43")
    }
  }
```

The second form also catches the subclasses of `E`. It throws again an exception of a different type.

The two forms do not catch fatal exceptions. We will see the `either` function in a moment.

#### Recovering from Errors

To recover from a typed error, use the `recover` function. The function has two parameters: the block to execute, and a function from the error to a value:

```scala 3
case class NegativeAmount(amount: Double) extends Error

def convertToUsd(amount: Double, currency: String): Double raises NegativeAmount =
  if (amount < 0) Raise.raise(NegativeAmount(amount))
  else amount * 1.2

val usdAmount: Double =
  Raise.recover {
    convertToUsd(-1, "EUR")
  } { case NegativeAmount(amount) => 0.0d }
```

If the type of the error is not important, and you want a fixed value for each error, use the `withDefault` function:

```scala 3
val usdAmount: Double =
  Raise.withDefault(0.0d) {
    convertToUsd(-1, "EUR")
  }
```

#### Reacting to Errors

Some blocks of code return `Unit` and only do side effects. The library has two handlers for such blocks.

The `ignore` function executes the block and ignores the error, if any:

```scala 3
def sendNotification(user: User): Unit raises String =
  if (user.name.isEmpty) Raise.raise("The user has no name")

Raise.ignore {
  sendNotification(User("42", ""))
}
```

The `onError` function executes the block and calls a callback with the error, if any. The callback consumes the error:

```scala 3
Raise.onError {
  sendNotification(User("42", ""))
} { error =>
  println(s"Failed to send the notification: $error")
}
```

The `tapError` function is different. It calls a callback with the error and then raises the same error again to the outer `Raise[E]` context. If the block has no error, the library does not call the callback, and the function returns the result of the block. Use it to write a log of the error without a change to the error flow:

```scala 3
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

#### Checking Conditions

The `ensure` function raises an error if a condition is false. The `ensureNotNull` function raises an error if a value is `null`. If the value is not `null`, the function returns it:

```scala 3
def findUserByName(name: String | Null): User raises String = {
  val validName = Raise.ensureNotNull(name) { "The name is null" }
  Raise.ensure(validName.nonEmpty) { "The name is empty" }
  User("42", validName)
}
```

### Accumulating Errors

What if we want to accumulate more than one error in a dedicated data structure? For example, we have a list of ids, and we want to retrieve all the associated users.

```scala 3
def findUsersByIds(ids: List[String]): List[User] raises List[Error]
```

The library gives us a function that applies a transformation to each element of a collection and accumulates the errors in a `List[Error]`. The name of the function is `mapAccumulating`:

```scala 3
def findUsersByIds(ids: List[String]): List[User] raises List[Error] =
  Raise.mapAccumulating(ids) { id =>
    findUserById(id)
  }
```

If the transformation raises one or more errors, the `mapAccumulating` function raises all the errors in a `List[Error]`. If the transformation raises no error, the function returns a `List[User]`.

A second version of the `mapAccumulating` function uses a function to combine the errors. In this version, the type of the accumulated error is the same as the type of a single error:

```scala 3
case class Errors(errors: List[String])

def combineErrors(error1: Errors, error2: Errors): Errors =
  Errors(error1.errors ++ error2.errors)

val block: List[Int] raises Errors =
  Raise.mapAccumulating(List(1, 2, 3, 4, 5), combineErrors) { value =>
    if (value % 2 == 0) {
      Raise.raise(Errors(List(value.toString)))
    } else {
      value
    }
  }

val actual: Errors | List[Int] = Raise.run(block)
// actual is Errors(List("2", "4"))
```

Did anyone say `traverse`?

### The `accumulate` DSL

The `mapAccumulating` function combines the results of one transformation that we apply to a collection of elements of the same type. What if we want to combine transformations that we apply to objects of different types?

A classic example is the validation during the creation of an object. For example, we want a `Salary` type with the amount and the currency:

```scala 3
case class Salary(amount: Double, currency: String)
```

We do these two checks when we create a `Salary` object:

1. The amount must be greater than or equal to zero.
2. The currency must have three capital letters.

We define the following hierarchy of types to represent the above errors:

```scala 3
sealed trait SalaryError

case object NegativeAmount extends SalaryError

case class InvalidCurrency(message: String) extends SalaryError
```

In general, we want to prevent the creation of invalid objects. To do so, we can define a smart constructor. A smart constructor is a factory that looks like a regular constructor, does all the validations on the input data, and returns the valid object or some typed error.

The library has a DSL for this type of error accumulation. The [Arrow 2.0 library](https://arrow-kt.io/community/blog/2024/12/05/arrow-2-0/#simple-accumulation-in-raise) is the source of the idea. The DSL has two functions: `accumulate` and `accumulating`.

```scala 3
import in.rcard.raise4s.*
import in.rcard.raise4s.Raise.accumulating
import scala.language.implicitConversions

object Salary {
  def apply(amount: Double, currency: String): Salary raises List[SalaryError] =
    Raise.accumulate[List, SalaryError, Salary] {
      val validatedAmount = accumulating {
        Raise.ensure[SalaryError](amount >= 0.0)(NegativeAmount)
        amount
      }
      val validatedCurrency = accumulating {
        Raise.ensure[SalaryError](currency != null && currency.matches("[A-Z]{3}")) {
          InvalidCurrency("Currency must be not empty and valid")
        }
        currency
      }
      new Salary(validatedAmount, validatedCurrency)
    }
}

val salary: Either[List[SalaryError], Salary] = Raise.either {
  Salary(-1, "eur")
}
// salary is Left(List(NegativeAmount, InvalidCurrency("Currency must be not empty and valid")))
```

The `accumulate` function has three type parameters:

* `M[_]`: The type of the collection that contains the accumulated errors. We call it the collector type.
* `Error`: The type of a single error.
* `A`: The type of the result of the block.

The result of `Raise.accumulate[M, Error, A]` has the type `Raise[M[Error]] ?=> A`. The function returns the happy path, or it raises all the accumulated errors.

The collector type needs a given instance of the `Raise.AccumulateCollector[M]` type class. The `core` module has the instance for `List`. The `cats-raise4s` module adds the instances for `NonEmptyList` and `NonEmptyChain`.

Each `accumulating` block intercepts the error that its code raises and adds the error to the accumulated errors. The `accumulating` function does not return a value of type `A`. It returns a `Raise.LazyValue[A]`. The first time the code uses a `LazyValue[A]` as an `A`, the library applies an implicit conversion. If the `accumulating` block had an error, the conversion stops the `accumulate` block, and the `accumulate` function raises all the accumulated errors. Thus, call all the `accumulating` functions before you use the first `LazyValue`.

You do not need to import the conversion. The compiler gives a feature warning if `import scala.language.implicitConversions` is not in the file.

We can also use the `accumulate` DSL in place of the `mapAccumulating` function. For example, we can write the `findUsersByIds` function as follows:

```scala 3
def findUsersByIds(ids: List[String]): List[User] raises List[Error] =
  Raise.accumulate[List, Error, List[User]] {
    val users = ids.map(id => accumulating { findUserById(id) })
    users
  }
```

The above code uses a second implicit conversion, from a `List[LazyValue[User]]` to a `List[User]`. This conversion is available only for the `List` collector type.

Assign the list to a variable before you return it, as the example shows. If you return the result of the `map` function directly, the compiler gives the type `List[User]` to the `map` function. Then, the library converts each `LazyValue[User]` immediately, and the function raises only the first error.

### Conversion to Wrapped Types

What if we want to convert a computation in the `Raise[E]` context to an `Either[E, A]`, an `Option[A]`, or a nullable value? The library has a builder for each of these types.

Let's start with `Either[E, A]`. The `either` builder converts the result of the `findUserById` function to an `Either[Error, User]`:

```scala 3
val maybeUser: Either[Error, User] =
  Raise.either {
    findUserById("42")
  }
```

If we want to use the data of the user, we can use the `User` instance directly:

```scala 3
val maybeUserNameInUpperCase: Either[Error, String] =
  Raise.either {
    val user: User = findUserById("42")
    user.name.toUpperCase
  }
```

The code has no calls to `map` functions and no `match` expressions. This is the power of Scala direct style.

The `value` function does the opposite conversion, from an `Either[E, A]` to the `Raise[E]` context. The `value` function is an extension method in the `Raise` object, thus you must import it:

```scala 3
import in.rcard.raise4s.Raise.value

val userNameInUpperCaseRaiseLambda: Raise[Error] ?=> String = maybeUserNameInUpperCase.value
```

The `value` function is very useful when we compose functions that return an `Either[E, A]`:

```scala 3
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

```scala 3
def findUserByIdWithNone(id: String): User raises None.type =
  if (id == "42") User(id, "Alice") else Raise.raise(None)

val maybeUserWithOpt: Option[User] =
  Raise.option {
    findUserByIdWithNone("42")
  }
```

The `nullable` builder converts a computation to a value of type `A | Null`. The block must raise `null` as the error:

```scala 3
def findUserByIdWithNull(id: String): User raises Null =
  if (id == "42") User(id, "Alice") else Raise.raise(null)

val maybeUserWithNull: User | Null =
  Raise.nullable {
    findUserByIdWithNull("43")
  }
// maybeUserWithNull is null
```

The `value` function is available for `Option[A]` and `Try[A]` also. For an `Option[A]`, the function raises `None`. For a `Try[A]`, the function raises the `Throwable` of the `Failure`:

```scala 3
import scala.util.Try

val maybeUserWithTry: Try[User] = Try(findUserByIdWithEx("42"))

val userFromTry: Either[Throwable, User] = Raise.either {
  maybeUserWithTry.value
}
```

## Strategies

A _strategy_ is the way we handle the errors that a function raises. The `raise4s` library gives you many predefined strategies. For example, you can `fold` on a function, `run` it, `either` it, `option` it, and so on.

You can also define your own strategy. To do so, define a new instance of the `Raise[E]` type. The `Raise[E]` type is an alias of the `Raise.Unsafe[E]` trait, which defines how to handle the errors of type `E`:

```scala 3
type Raise[E] = Raise.Unsafe[E]

trait Unsafe[-E] {
  def raise(error: => E): Nothing
}
```

For example, you can define a strategy that throws an exception for each error that a function raises:

```scala 3
def loadConfiguration(file: String): Configuration raises ConfigurationError = ???

given Raise[Any] = new Raise.Unsafe[Any] {
  def raise(error: => Any): Nothing = throw new RuntimeException(error.toString)
}
val configuration = loadConfiguration("app.conf")
```

### `rethrowError` Strategy

The library has a predefined strategy for the errors of type `Throwable`. The `Raise.rethrowError` instance throws each error that the code raises. Use it at the border with code that uses exceptions:

```scala 3
def program(using Raise[Throwable]): Int = {
  Raise.raise(new RuntimeException("Something went wrong"))
  42
}

// Throws the RuntimeException
program(using Raise.rethrowError)
```

### `MapError` Strategy

The library defines a `withError` function to map an error that a function raises to an error of a different type:

```scala 3
val actual = Raise.either {
  Raise.withError[Int, String, Int](s => s.length) {
    Raise.raise("error")
  }
}
actual should be(Left(5))
```

In the above example, we map the error of type `String` that the block raises into an error of type `Int`. The `withError` function needs two lambdas. The first lambda maps the error, and the second lambda is the block that raises the error.

A dedicated strategy gives the same result. The `MapError` strategy maps an error of type `From` into an error of type `To`. The library defines the strategy as follows:

```scala 3
type MapError[From, To] = Raise.UnsafeMapError[From, To]

trait UnsafeMapError[From, To] extends Unsafe[From] {
  def map(error: From): To
}
```

To create the strategy, give the mapping function to the `MapError { ... }` constructor. The constructor needs a `Raise[To]` instance in the scope, because the strategy raises the mapped error to that instance:

```scala 3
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

```scala 3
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

### Tracing

When the code raises a logical error, the library does not print any information about the error. For debugging, a trace of the error is sometimes useful. The library has a strategy with the name `TraceWith` that processes the error together with a stack trace. The stack trace shows where the code raised the error.

To enable tracing for a block of code, put the block in the `traced` DSL and give a `TraceWith` strategy:

```scala 3
import in.rcard.raise4s.Raise.{TraceWith, traced}

given TraceWith[String] = trace => {
  println(s"Error occurred: ${trace.original}")
  trace.printStackTrace()
}
val lambda: Int raises String = traced {
  Raise.raise("Oops!")
}
val actual: String | Int = Raise.run(lambda)
actual shouldBe "Oops!"
```

The `Traced` exception that the tracing engine uses contains the original typed error in the `original` field. After the strategy processes the `Traced` exception, the `traced` function raises the original error to the outer `Raise[E]` context.

If you do not give a `TraceWith` strategy, the library uses the `Raise.defaultTracing` given instance. This instance prints the stack trace:

```scala 3
import in.rcard.raise4s.Raise.traced

val lambda: Int raises String = traced {
  Raise.raise("Oops!")
}
val actual: String | Int = Raise.run(lambda)
// Prints the stack trace
// actual is "Oops!"
```

Tracing decreases the performance, because the library creates an exception with a full stack trace for each error.

## Migrating from 0.5.0

Version 0.5.0 is the last release with the old API. This document describes the API that comes after version 0.5.0. All the functions are now in the `Raise` object. The following table shows the old name or form and the new name or form.

| Old name or form (0.5.0) | New name or form |
|:---|:---|
| `Raise.fold(block, catchBlock, recover, transform)` | `Raise.fold(block)(onError)(onSuccess)`. The function does not catch exceptions. `Raise.catching` in the block raises an exception as a typed error, which goes to `onError`. To keep a separate `catchBlock`, see [Keeping the exception handlers](#keeping-the-exception-handlers). |
| `Raise.fold(block, recover, transform)` | `Raise.fold(block)(onError)(onSuccess)` |
| `Raise.recover(block, recover, catchBlock)` | `Raise.recover(block)(recoverWith)`. `Raise.catching` in the block raises an exception as a typed error, which goes to `recoverWith`. To keep a separate `catchBlock`, see [Keeping the exception handlers](#keeping-the-exception-handlers). |
| `Raise.catching(() => block)(catchBlock)`, where `catchBlock` returns a fallback value | `Raise.catching(block)(mapException)`, where `mapException` returns the error to raise. To keep the fallback value, see [Keeping the exception handlers](#keeping-the-exception-handlers). |
| `block.catching(catchBlock)` extension | `Raise.catching(block)(mapException)`. To keep the fallback value, see [Keeping the exception handlers](#keeping-the-exception-handlers). |
| No equivalent | `Raise.catching[E, A](block)`, which raises the exceptions of type `E` |
| `Raise.asTry(block)` | `Raise.either[Throwable, A](block).toTry` |
| `value.succeed` | `Raise { value }` |
| `error.raise[A]` extension | `Raise.raise(error)` |
| `Raise.mapOrAccumulate(iterable)(transform)` | `Raise.mapAccumulating(iterable)(transform)` |
| `Raise.mapOrAccumulate(iterable, combine)(transform)` | `Raise.mapAccumulating(iterable, combine)(transform)` |
| `iterable.mapOrAccumulate(transform)` extension from `RaiseIterableDef` | `Raise.mapAccumulating(iterable)(transform)` |
| `iterable.values` extension from `RaiseIterableDef` | `Raise.mapAccumulating(iterable) { item => item }` |
| `iterable.combineErrors(combine)` extension from `RaiseIterableDef` | `Raise.mapAccumulating(iterable, combine) { item => item }` |
| `Raise.zipOrAccumulate(action1, ...)(block)` | `Raise.accumulate[List, Error, A]` with one `accumulating` block for each action |
| `Raise.zipOrAccumulate(combine)(action1, ...)(block)` | `Raise.withError[Error, List[Error], A](_.reduce(combine)) { Raise.accumulate[List, Error, A] { ... } }`, with one `accumulating` block for each action. The code raises one combined `Error`. |
| `Accumulation.accumulate { ... }` | `Raise.accumulate[List, Error, A] { ... }`. The type parameters are mandatory. |
| `Accumulation.accumulating { ... }` | `Raise.accumulating { ... }` |
| `Accumulation.Value[Error, A]` | `Raise.LazyValue[A]` |
| `Bind.value` extensions on `Either`, `Option` and `Try` | The same `value` extensions in the `Raise` object. Use `import in.rcard.raise4s.Raise.value`. |
| `List[Either[Error, A]].value` | `list.map(_.value)` |
| `Strategies.anyRaised` | `Raise[Any]` |
| `given Raise[E] = error => ...` | `given Raise[E] = new Raise.Unsafe[E] { def raise(error: => E): Nothing = ... }` |
| `Strategies.MapError`: `given MapError[From, To] = error => ...` | `Raise.MapError`: `given MapError[From, To] = MapError { error => ... }` |
| `From mapTo To` infix type from `Strategies` | The same `From mapTo To` infix type, an alias of `MapError[From, To]`, in the `Raise` object. Use `import in.rcard.raise4s.Raise.mapTo`. |
| `Strategies.RecoverWith` and `Raise.recoverable` | `Raise.recover(block)(recoverWith)` |
| `Strategies.TraceWith` and `Strategies.Traced` | `Raise.TraceWith` and `Raise.Traced` |
| No equivalent | `Raise.nullable`, `Raise.ignore`, `Raise.onError`, `Raise.tapError`, `Raise.rethrowError`, `Raise.defaultTracing` |

### Keeping the exception handlers

`Raise.catching` raises a typed error. It does not return a fallback value. To keep a fallback value for the exceptions, put each exception in a wrapper type, and then recover from that type. The wrapper keeps an exception apart from a typed error, also when the typed error is a `Throwable`.

You must give the type parameters to `recover`. Without the `[Thrown, A]` type parameters in the first example, the inner scope also captures the typed errors of the block. Then the handler throws a `MatchError` for a typed error.

```scala 3
final case class Thrown(exception: Throwable)

// 0.5.0: Raise.catching(() => block)(catchBlock)
val value: A =
  Raise.recover[Thrown, A] {
    Raise.catching(block)(ex => Thrown(ex))
  } { case Thrown(ex) => catchBlock(ex) }

// 0.5.0: Raise.recover(block, recover, catchBlock)
val recovered: A =
  Raise.recover[Error | Thrown, A] {
    Raise.catching(block)(ex => Thrown(ex))
  } {
    case Thrown(ex)   => catchBlock(ex)
    case error: Error => recover(error)
  }
```

The `fold` function of version 0.5.0 also sent the exceptions of `transform` to `catchBlock`. To keep this behavior, call `transform` in the `catching` block:

```scala 3
// 0.5.0: Raise.fold(block, catchBlock, recover, transform)
val folded: B =
  Raise.fold[Error | Thrown, B, B] {
    Raise.catching(transform(block))(ex => Thrown(ex))
  } {
    case Thrown(ex)   => catchBlock(ex)
    case error: Error => recover(error)
  }(identity)
```

### Try and NonFatal handlers in a Raise block

In version 0.5.0, a `Try` or a `NonFatal` handler in a `Raise` block did not capture a raised error. Now it does. A raised error travels as a `scala.util.boundary.Break`, which is a `RuntimeException`. Thus a handler for `RuntimeException` or `Exception` also captures it.

The old code still compiles, and the compiler gives no warning. But the typed error is lost, and the computation can return a success value. This applies to all the functions that handle a raised error, such as `Raise.either`, `Raise.fold` and `Raise.recover`. Examine each handler in your `Raise` blocks. Then put the `Try` around the `Raise` handler, or use `Raise.catching` in the block, which lets the raised error pass.

```scala 3
// 0.5.0 returns Left("boom"). Now the Try captures the raised error, and the result is Right(0)
Raise.either[String, Int] { Try { Raise.raise("boom"): Int }.getOrElse(0) }

// Put the Try around the handler. The result is Success(Left("boom"))
Try { Raise.either[String, Int] { Raise.raise("boom") } }

// Or use catching in the block. The result is Left("boom")
Raise.either[String, Int] {
  Raise.catching { Raise.raise("boom"): Int } { exception => exception.getMessage }
}
```

`Raise.catching` raises a typed error for an exception. To return a fallback value for the exceptions, see [Keeping the exception handlers](#keeping-the-exception-handlers).

### Changes in the `cats-raise4s` module

The following table shows the changes in the `cats-raise4s` module. See its [README.md](cats-raise4s/README.md) file for the details.

| Old name or form (0.5.0) | New name or form |
|:---|:---|
| `in.rcard.raise4s.cats.CatsRaise.mapOrAccumulate` | `in.rcard.raise4s.cats.accumulate.mapAccumulating` |
| `CatsRaise.mapOrAccumulateS` | `accumulate.mapAccumulatingS` |
| `CatsRaise.zipOrAccumulate` | `Raise.accumulate[NonEmptyList, Error, A]` with one `accumulating` block for each action |
| `CatsRaise.zipOrAccumulateS` | `Raise.withError[Error, NonEmptyList[Error], A](_.reduce) { Raise.accumulate[NonEmptyList, Error, A] { ... } }`, with one `accumulating` block for each action. The `reduce` method uses the `Semigroup[Error]` instance. |
| `CatsRaise.validated`, `CatsRaise.validatedNec`, `CatsRaise.validatedNel` | The same names in the `in.rcard.raise4s.cats.validated` object |
| `in.rcard.raise4s.cats.CatsBind.values` | `combineErrors` from `in.rcard.raise4s.syntax.accumulate` |
| `CatsBind.combineErrorsS` | `combineErrorsS` from `in.rcard.raise4s.syntax.accumulate` |
| `CatsBind.value` on `Validated` | `value` from `in.rcard.raise4s.syntax.validated` |
| `in.rcard.raise4s.cats.instances.raise.given` | `in.rcard.raise4s.instances.raise.given` |
| `in.rcard.raise4s.cats.RaiseNel` | `in.rcard.raise4s.RaiseNel` |
| No equivalent | `in.rcard.raise4s.RaiseNec`, `in.rcard.raise4s.instances.accumulate.given`, `in.rcard.raise4s.all` |

## Contributing

If you want to contribute to the project, please do it! Any help is welcome.

## Acknowledgments

The Raise DSL of the Arrow Kt library is the inspiration for this project. I want to thank the Arrow Kt team for their outstanding work. In detail, thanks to Simon Vergauwen for the great discussions we had on Slack. A lot of thanks also to Daniel Ciocîrlan, my mentor and friend.
