---
title: Trace errors
description: Get a stack trace that shows where the code raised an error.
---

When the code raises a logical error, the library does not print any information about the error. For debugging, a trace of the error is sometimes useful. The library has a strategy with the name `TraceWith` that processes the error together with a stack trace. The stack trace shows where the code raised the error.

To enable tracing for a block of code, put the block in the `traced` DSL and give a `TraceWith` strategy:

```scala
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

```scala
import in.rcard.raise4s.Raise.traced

val lambda: Int raises String = traced {
  Raise.raise("Oops!")
}
val actual: String | Int = Raise.run(lambda)
// Prints the stack trace
// actual is "Oops!"
```

Tracing decreases the performance, because the library creates an exception with a full stack trace for each error.
