---
title: Accumulate errors
description: Collect all the errors of a computation, and not only the first one.
---

What if we want to accumulate more than one error in a dedicated data structure? For example, we have a list of ids, and we want to retrieve all the associated users. We use the `findUserById` function of [Getting started](/raise4s/tutorials/getting-started/).

```scala
def findUsersByIds(ids: List[String]): List[User] raises List[Error]
```

The library gives us a function that applies a transformation to each element of a collection and accumulates the errors in a `List[Error]`. The name of the function is `mapAccumulating`:

```scala
def findUsersByIds(ids: List[String]): List[User] raises List[Error] =
  Raise.mapAccumulating(ids) { id =>
    findUserById(id)
  }
```

If the transformation raises one or more errors, the `mapAccumulating` function raises all the errors in a `List[Error]`. If the transformation raises no error, the function returns a `List[User]`.

A second version of the `mapAccumulating` function uses a function to combine the errors. In this version, the type of the accumulated error is the same as the type of a single error:

```scala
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

## The `accumulate` DSL

The `mapAccumulating` function combines the results of one transformation that we apply to a collection of elements of the same type. What if we want to combine transformations that we apply to objects of different types?

A classic example is the validation during the creation of an object. For example, we want a `Salary` type with the amount and the currency:

```scala
case class Salary(amount: Double, currency: String)
```

We do these two checks when we create a `Salary` object:

1. The amount must be greater than or equal to zero.
2. The currency must have three capital letters.

We define the following hierarchy of types to represent the above errors:

```scala
sealed trait SalaryError

case object NegativeAmount extends SalaryError

case class InvalidCurrency(message: String) extends SalaryError
```

In general, we want to prevent the creation of invalid objects. To do so, we can define a smart constructor. A smart constructor is a factory that looks like a regular constructor, does all the validations on the input data, and returns the valid object or some typed error.

The library has a DSL for this type of error accumulation. The [Arrow 2.0 library](https://arrow-kt.io/community/blog/2024/12/05/arrow-2-0/#simple-accumulation-in-raise) is the source of the idea. The DSL has two functions: `accumulate` and `accumulating`.

```scala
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

The collector type needs a given instance of the `Raise.AccumulateCollector[M]` type class. The `core` module has the instance for `List`. The [`cats-raise4s`](/raise4s/how-to/use-with-cats/#collectors-for-the-accumulate-dsl) module adds the instances for `NonEmptyList` and `NonEmptyChain`.

Each `accumulating` block intercepts the error that its code raises and adds the error to the accumulated errors. The `accumulating` function does not return a value of type `A`. It returns a `Raise.LazyValue[A]`. The first time the code uses a `LazyValue[A]` as an `A`, the library applies an implicit conversion. If the `accumulating` block had an error, the conversion stops the `accumulate` block, and the `accumulate` function raises all the accumulated errors. Thus, call all the `accumulating` functions before you use the first `LazyValue`.

You do not need to import the conversion. The compiler gives a feature warning if `import scala.language.implicitConversions` is not in the file.

We can also use the `accumulate` DSL in place of the `mapAccumulating` function. For example, we can write the `findUsersByIds` function as follows:

```scala
def findUsersByIds(ids: List[String]): List[User] raises List[Error] =
  Raise.accumulate[List, Error, List[User]] {
    val users = ids.map(id => accumulating { findUserById(id) })
    users
  }
```

The above code uses a second implicit conversion, from a `List[LazyValue[User]]` to a `List[User]`. This conversion is available only for the `List` collector type.

Assign the list to a variable before you return it, as the example shows. If you return the result of the `map` function directly, the compiler gives the type `List[User]` to the `map` function. Then, the library converts each `LazyValue[User]` immediately, and the function raises only the first error.
