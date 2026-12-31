---
title: Recover from errors
description: Replace a typed error with a value.
---

The examples use the `Error` type of [Getting started](/raise4s/tutorials/getting-started/).

To recover from a typed error, use the `recover` function. The function has two parameters: the block to execute, and a function from the error to a value:

```scala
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

```scala
val usdAmount: Double =
  Raise.withDefault(0.0d) {
    convertToUsd(-1, "EUR")
  }
```
