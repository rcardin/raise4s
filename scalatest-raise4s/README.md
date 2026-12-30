![GitHub Workflow Status (with branch)](https://img.shields.io/github/actions/workflow/status/rcardin/raise4s/scala.yml?branch=main)
<br/>

# ScalaTest Integration for Raise4s

Integration of the Raise DSL with the ScalaTest testing framework.

## Dependency

This module is new. It is not in a published release yet, and version 0.5.0 on Maven Central does not contain it. When a release contains the module, add the following dependency to your `build.sbt` files, with the version of that release in place of `0.5.0`:

```sbt
libraryDependencies += "in.rcard.raise4s" %% "scalatest-raise4s" % "0.5.0"
```

The library is only available for Scala 3.

## Usage

The library lets you test functions that can raise errors with the ScalaTest testing framework. Please refer to the [ScalaTest documentation](https://www.scalatest.org/) for more general information about the testing framework.

Mix the `RaiseSpec` trait into your spec class. The trait gives you two methods: `failOnRaise` and `interceptRaised`. For example:

```scala 3
import in.rcard.raise4s.{Raise, raises}
import in.rcard.raise4s.scalatest.RaiseSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DivideSpec extends AnyFlatSpec with Matchers with RaiseSpec {

  def divide(a: Int, b: Int): Int raises String =
    if (b == 0) Raise.raise("division by zero") else a / b

  "divide" should "return the quotient" in {
    val result = failOnRaise[String, Int] {
      divide(10, 2)
    }
    result shouldBe 5
  }

  it should "raise an error for a zero divisor" in {
    val error = interceptRaised[String, Int] {
      divide(10, 0)
    }
    error shouldBe "division by zero"
  }
}
```

The two methods have two type parameters: the type of the error and the type of the result.

### `failOnRaise`

The `failOnRaise` method executes a body that can raise errors and returns the result of the body. Use it to test the happy path:

```scala 3
val result = failOnRaise[String, Int] {
  42
}
result shouldBe 42
```

If the body raises an error, the test fails. For example, the following test fails:

```scala 3
failOnRaise[String, Int] {
  Raise.raise("oops")
}
```

The message we receive is:

```
org.scalatest.exceptions.TestFailedException: Expected the test not to raise any errors but it did with error 'oops'
```

### `interceptRaised`

The `interceptRaised` method executes a body that can raise errors and returns the error. Use it to assert some properties on the error:

```scala 3
val error = interceptRaised[String, Int] {
  Raise.raise("expected error")
}
error shouldBe "expected error"
```

If the body raises no error, the test fails with the following message:

```
org.scalatest.exceptions.TestFailedException: Expected an error to be raised but body evaluated successfully
```

The two methods do not need a `ClassTag`. Thus, they also work with union types of errors:

```scala 3
val error = interceptRaised[String | Int, Boolean] {
  Raise.raise("union error")
}
error shouldBe "union error"
```
