---
title: Migrate from 0.5.0
description: The old name or form of each function of version 0.5.0, and the new one.
slug: how-to/migrate-from-0.5.0
---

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

## Keeping the exception handlers

`Raise.catching` raises a typed error. It does not return a fallback value. To keep a fallback value for the exceptions, put each exception in a wrapper type, and then recover from that type. The wrapper keeps an exception apart from a typed error, also when the typed error is a `Throwable`.

You must give the type parameters to `recover`. Without the `[Thrown, A]` type parameters in the first example, the inner scope also captures the typed errors of the block. Then the handler throws a `MatchError` for a typed error.

```scala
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

```scala
// 0.5.0: Raise.fold(block, catchBlock, recover, transform)
val folded: B =
  Raise.fold[Error | Thrown, B, B] {
    Raise.catching(transform(block))(ex => Thrown(ex))
  } {
    case Thrown(ex)   => catchBlock(ex)
    case error: Error => recover(error)
  }(identity)
```

## Changes in the `cats-raise4s` module

The following table shows the changes in the `cats-raise4s` module. See [Use Raise4s with Cats](/raise4s/how-to/use-with-cats/) for the details.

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
