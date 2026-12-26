![GitHub Workflow Status (with branch)](https://img.shields.io/github/actions/workflow/status/rcardin/raise4s/scala.yml?branch=main)
![Maven Central](https://img.shields.io/maven-central/v/in.rcard.raise4s/cats-raise4s_3)
[![javadoc](https://javadoc.io/badge2/in.rcard.raise4s/cats-raise4s_3/javadoc.svg)](https://javadoc.io/doc/in.rcard.raise4s/cats-raise4s_3)
<a href="https://typelevel.org/cats/"><img src="https://typelevel.org/cats/img/cats-badge.svg" height="40px" align="right" alt="Cats friendly" /></a>
<br/>

# Raise4s for Cats

Integration of the Raise DSL with some useful Cats data structures.

## Dependency

The library is available on Maven Central. To use it, add the following dependency to your `build.sbt` files:

```sbt
libraryDependencies += "in.rcard.raise4s" %% "cats-raise4s" % "0.5.0"
```

The library is only available for Scala 3.

## Usage

In general, the integration lets you use the _Cats_ type classes and data types with the _Raise_ DSL.

### Layout of the Module

The module has these parts:

* `in.rcard.raise4s.cats.accumulate`: An object with the functions `mapAccumulating` and `mapAccumulatingS`.
* `in.rcard.raise4s.cats.validated`: An object with the builders `validated`, `validatedNec` and `validatedNel`.
* `in.rcard.raise4s.syntax.accumulate`: The extension methods `combineErrors` and `combineErrorsS`.
* `in.rcard.raise4s.syntax.validated`: The extension method `value` on the `Validated` type.
* `in.rcard.raise4s.syntax.all`: All the extension methods.
* `in.rcard.raise4s.instances.accumulate`: The collectors of the `Raise.accumulate` function for `NonEmptyList` and `NonEmptyChain`.
* `in.rcard.raise4s.instances.raise`: The `MonadError` instance.
* `in.rcard.raise4s.all`: All the above parts in one import.
* `in.rcard.raise4s.RaiseNel[E]`: A type alias for `Raise[NonEmptyList[E]]`.
* `in.rcard.raise4s.RaiseNec[E]`: A type alias for `Raise[NonEmptyChain[E]]`.

The module contains a package with the name `in.rcard.raise4s.cats`. Thus, do not use `import in.rcard.raise4s.*` together with an import that starts with `cats.`, because the compiler then looks for the Cats types in the `in.rcard.raise4s.cats` package. Import the names that you need, as the examples show, or write `_root_.cats`.

### Accumulating Errors with a `Semigroup`

The functions with the `S` suffix use the `Semigroup` type class to combine the errors. The `accumulate.mapAccumulatingS` function transforms each element of a collection. If the transformation raises errors, the function combines them and raises the result:

```scala 3
import cats.Semigroup
import in.rcard.raise4s.{Raise, raises}
import in.rcard.raise4s.cats.accumulate

case class MyError(errors: List[String])

given Semigroup[MyError] with {
  def combine(error1: MyError, error2: MyError): MyError =
    MyError(error1.errors ++ error2.errors)
}

val block: List[Int] raises MyError =
  accumulate.mapAccumulatingS(List(1, 2, 3, 4, 5)) { value =>
    if (value % 2 == 0) {
      Raise.raise(MyError(List(value.toString)))
    } else {
      value
    }
  }

val actual: MyError | List[Int] = Raise.run(block)
actual shouldBe MyError(List("2", "4"))
```

A second version of the function accepts a `NonEmptyList[A]` and returns a `NonEmptyList[B]`:

```scala 3
import cats.data.NonEmptyList

val block: NonEmptyList[Int] raises MyError =
  accumulate.mapAccumulatingS(NonEmptyList.of(1, 2, 3, 4, 5)) { value =>
    if (value % 2 == 0) {
      Raise.raise(MyError(List(value.toString)))
    } else {
      value
    }
  }
```

### Accumulating Errors in a `NonEmptyList`

The `accumulate.mapAccumulating` function transforms each element of a collection and accumulates the errors in a `NonEmptyList[E]`:

```scala 3
import cats.data.NonEmptyList
import in.rcard.raise4s.{Raise, raises}
import in.rcard.raise4s.cats.accumulate

val block: List[Int] raises NonEmptyList[String] =
  accumulate.mapAccumulating(List(1, 2, 3, 4, 5)) { value =>
    if (value % 2 == 0) {
      Raise.raise(value.toString)
    } else {
      value
    }
  }

val actual: NonEmptyList[String] | List[Int] = Raise.run(block)
actual shouldBe NonEmptyList.of("2", "4")
```

A second version of the function accepts a `NonEmptyList[A]` and returns a `NonEmptyList[B]`:

```scala 3
val block: NonEmptyList[Int] raises NonEmptyList[String] =
  accumulate.mapAccumulating(NonEmptyList.of(1, 2, 3, 4, 5)) { value =>
    if (value % 2 == 0) {
      Raise.raise(value.toString)
    } else {
      value
    }
  }
```

### The `combineErrors` and `combineErrorsS` Syntax

The extension methods in `in.rcard.raise4s.syntax.accumulate` work on a collection of computations that can raise an error.

The `combineErrors` method converts an `Iterable[A raises E]` into a `List[A] raises NonEmptyList[E]`:

```scala 3
import cats.data.NonEmptyList
import in.rcard.raise4s.{Raise, raises}
import in.rcard.raise4s.syntax.accumulate.*

val iterableWithInnerRaise: List[Int raises String] =
  List(1, 2, 3, 4, 5).map { value =>
    if (value % 2 == 0) {
      Raise.raise(value.toString)
    } else {
      value
    }
  }

val iterableWithOuterRaise: List[Int] raises NonEmptyList[String] =
  iterableWithInnerRaise.combineErrors

val actual: NonEmptyList[String] | List[Int] = Raise.run(iterableWithOuterRaise)
actual shouldBe NonEmptyList.of("2", "4")
```

The `combineErrorsS` method uses a `Semigroup[E]` instance to combine the errors. It converts an `Iterable[A raises E]` into a `List[A] raises E`:

```scala 3
import cats.Semigroup
import cats.data.NonEmptyList
import in.rcard.raise4s.{Raise, raises}
import in.rcard.raise4s.syntax.accumulate.*

given Semigroup[String] = Semigroup.instance(_ + _)

val iterableWithInnerRaise: NonEmptyList[Int raises String] =
  NonEmptyList.of(1, 2, 3, 4, 5).map { value =>
    if (value % 2 == 0) {
      Raise.raise(value.toString)
    } else {
      value
    }
  }

val iterableWithOuterRaise: NonEmptyList[Int] raises String =
  iterableWithInnerRaise.combineErrorsS

val actual: String | NonEmptyList[Int] = Raise.run(iterableWithOuterRaise)
actual shouldBe "24"
```

The two methods are available on `Iterable` and on `NonEmptyList`. On a `NonEmptyList`, they return a `NonEmptyList` of values, as the above example shows.

### Collectors for the `accumulate` DSL

The `Raise.accumulate` function of the `core` module has a type parameter for the collector type, which is the type of the collection of the accumulated errors. The `core` module has the collector for `List` only. The `in.rcard.raise4s.instances.accumulate` object adds the collectors for `NonEmptyList` and `NonEmptyChain`:

```scala 3
import cats.data.NonEmptyList
import in.rcard.raise4s.{Raise, raises}
import in.rcard.raise4s.Raise.accumulating
import in.rcard.raise4s.instances.accumulate.given
import scala.language.implicitConversions

def validatePositive(n: Int): Int raises String =
  if (n > 0) n else Raise.raise(s"$n is not positive")

val result: Either[NonEmptyList[String], (Int, Int)] = Raise.either {
  Raise.accumulate[NonEmptyList, String, (Int, Int)] {
    val a = accumulating { validatePositive(-1) }
    val b = accumulating { validatePositive(-2) }
    (a, b)
  }
}
// result is Left(NonEmptyList("-1 is not positive", List("-2 is not positive")))
```

The `RaiseNel[E]` and `RaiseNec[E]` type aliases make the signatures of the functions shorter:

```scala 3
import cats.data.{NonEmptyChain, NonEmptyList}
import in.rcard.raise4s.{RaiseNec, RaiseNel}

def validatePair(x: Int, y: Int): RaiseNel[String] ?=> (Int, Int) =
  Raise.accumulate[NonEmptyList, String, (Int, Int)] {
    val a = accumulating { validatePositive(x) }
    val b = accumulating { validatePositive(y) }
    (a, b)
  }

def validatePairNec(x: Int, y: Int): RaiseNec[String] ?=> (Int, Int) =
  Raise.accumulate[NonEmptyChain, String, (Int, Int)] {
    val a = accumulating { validatePositive(x) }
    val b = accumulating { validatePositive(y) }
    (a, b)
  }
```

With these two collectors, use each `accumulating` value one by one, as the examples show. The conversion from a `List` of `accumulating` values to a `List` of values is available only for the `List` collector. To transform a collection and accumulate the errors in a `NonEmptyList`, use the `accumulate.mapAccumulating` function.

### Conversion to and from `Validated`

The `in.rcard.raise4s.cats.validated` object has the builders that convert an `A raises E` block into a `Validated[E, A]`, a `ValidatedNec[E, A]` or a `ValidatedNel[E, A]` instance:

```scala 3
import cats.data.{NonEmptyChain, NonEmptyList, Validated}
import in.rcard.raise4s.Raise
import in.rcard.raise4s.cats.validated

validated.validated { Raise.raise("error") } should be(Validated.invalid("error"))
validated.validated { 42 } should be(Validated.valid(42))
validated.validatedNec { Raise.raise("error") } should be(Validated.invalid(NonEmptyChain.one("error")))
validated.validatedNel { Raise.raise("error") } should be(Validated.invalid(NonEmptyList.one("error")))
```

The `value` extension method in `in.rcard.raise4s.syntax.validated` does the opposite conversion. It converts a `Validated[E, A]` instance into an `A raises E` computation. It also works with `ValidatedNel` and `ValidatedNec`:

```scala 3
import cats.data.Validated
import in.rcard.raise4s.Raise
import in.rcard.raise4s.syntax.validated.*

val one: Validated[String, Int] = Validated.Valid(1)
val actual: Int = Raise.recover(one.value) { _ => 2 }
actual should be(1)
```

### The `MonadError` Instance

The `in.rcard.raise4s.instances.raise` object has a `MonadError[[A] =>> Raise[E] ?=> A, E]` instance. Use it to integrate with your existing code that uses `MonadError` or `ApplicativeError`:

```scala 3
import cats.ApplicativeError
import in.rcard.raise4s.Raise
import in.rcard.raise4s.instances.raise.given

def attemptDivideApplicativeError[F[_]](x: Int, y: Int)(implicit
    ae: ApplicativeError[F, String]
): F[Int] = {
  if (y == 0) ae.raiseError("divisor is zero")
  else {
    ae.pure(x / y)
  }
}

type OrError[A] = Raise[String] ?=> A
val actual: OrError[Int] = attemptDivideApplicativeError[OrError](30, 0)
Raise.run { actual } shouldBe "divisor is zero"
```

### One Import for All

The `in.rcard.raise4s.all` object exports the `accumulate` and `validated` objects, all the extension methods and all the given instances:

```scala 3
import cats.data.{NonEmptyList, Validated}
import in.rcard.raise4s.{Raise, raises}
import in.rcard.raise4s.all.{given, *}

val result: Validated[String, Int] = validated.validated {
  Raise.raise("error")
}

val block: List[Int] raises NonEmptyList[String] =
  accumulate.mapAccumulating(List(1, 2, 3, 4, 5)) { value =>
    if (value % 2 == 0) Raise.raise(value.toString) else value
  }
```

For production code, the granular imports are better.

## Migrating from 0.5.0

Version 0.5.0 is the last release with the old API. This document describes the API that comes after version 0.5.0. The section "Migrating from 0.5.0" of the [README.md](../README.md) file of the project has a table with the old names and the new names for this module.
