---
title: Modules
description: The modules of the library, with the coordinates of each one.
---

Each module is one artifact on Maven Central. Add the coordinates of the modules that you need to the `libraryDependencies` setting of your build. The other modules bring `core` with them.

| Module | Coordinates | Description | Guide |
|:---|:---|:---|:---|
| `core` | `"in.rcard.raise4s" %% "core" % "@VERSION@"` | The Raise DSL for Scala 3. | [Getting started](/raise4s/tutorials/getting-started/) |
| `cats-raise4s` | `"in.rcard.raise4s" %% "cats-raise4s" % "@VERSION@"` | The Raise DSL for Scala 3 with some useful Cats data structures. | [Use Raise4s with Cats](/raise4s/how-to/use-with-cats/) |
| `munit-raise4s` | `"in.rcard.raise4s" %% "munit-raise4s" % "@VERSION@"` | MUnit integration for the Raise DSL. | [Test with MUnit](/raise4s/how-to/test-with-munit/) |
| `scalatest-raise4s` | `"in.rcard.raise4s" %% "scalatest-raise4s" % "@VERSION@"` | ScalaTest integration for the Raise DSL. | [Test with ScalaTest](/raise4s/how-to/test-with-scalatest/) |

The [API reference](/raise4s/api/) has the Scaladoc of the four modules.
