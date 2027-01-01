---
title: Test with MUnit
description: Test functions that can raise errors with MUnit.
---

Add the `munit-raise4s` module to your build first. The page [Modules](/raise4s/reference/modules/) has the line to add.

The library let you test functions that can raise errors with the `munit` testing framework. Please refer to the [mUnit documentation](https://scalameta.org/munit/) for more general information about the testing framework.

To declare a new test, use the `testR` method available through the `RaiseSuite` test suite. The method accepts a body that can raise errors. For example:

```scala
import in.rcard.raise4s.munit.RaiseSuite
import in.rcard.raise4s.{Raise, raises}

class RaiseSuiteSpec extends RaiseSuite {
  testR("A test should succeed on successful Raise instances") {
    val one: Int raises String = 1
    val two: Int raises String = 2
    assert(one < two)
  }
}
```

If the body raises an error, the test will fail with the error message. For example, the following test fails:

```scala
testR("A test should fail on failed Raise instances") {
  val one: Int raises String = Raise.raise("An error occurred")
  val two: Int raises String = 2
  assert(one < two)
}
```

The message we receive is:

```
munit.FailException: Expected the test not to raise any errors but it did with error 'An error occurred'
```

If you want to test if a block raises an error and you want to assert some properties on the error, you can use the `in.rcard.raise4s.munit.RaiseAssertions.interceptR` method:

```scala
testR("intercept assertion should succeed on a raised error") {
  val error: String = interceptR[String] {
    Raise.raise("An error occurred")
  }
  assertEquals(error, "An error occurred")
}
```
