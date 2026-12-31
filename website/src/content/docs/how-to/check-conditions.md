---
title: Check conditions
description: Raise an error when a condition is false or a value is null.
---

The example uses the `User` type of [Getting started](/raise4s/tutorials/getting-started/).

The `ensure` function raises an error if a condition is false. The `ensureNotNull` function raises an error if a value is `null`. If the value is not `null`, the function returns it:

```scala
def findUserByName(name: String | Null): User raises String = {
  val validName = Raise.ensureNotNull(name) { "The name is null" }
  Raise.ensure(validName.nonEmpty) { "The name is empty" }
  User("42", validName)
}
```
