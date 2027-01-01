![GitHub Workflow Status (with branch)](https://img.shields.io/github/actions/workflow/status/rcardin/raise4s/scala.yml?branch=main)
![Maven Central](https://img.shields.io/maven-central/v/in.rcard.raise4s/core_3)
![GitHub release (latest by date)](https://img.shields.io/github/v/release/rcardin/raise4s)
[![javadoc](https://javadoc.io/badge2/in.rcard.raise4s/core_3/javadoc.svg)](https://javadoc.io/doc/in.rcard.raise4s/core_3)

# Raise4s

Raise4s is a library for typed errors in Scala 3. The signature of a function shows its result and the errors that it can raise, and the function needs no `Either` to do so.

Available modules are:

* [`core`](https://rcardin.github.io/raise4s/tutorials/getting-started/): The Raise DSL for Scala 3.
* [`cats-raise4s`](https://rcardin.github.io/raise4s/how-to/use-with-cats/): The Raise DSL for Scala 3 with some useful Cats data structures.
* [`munit-raise4s`](https://rcardin.github.io/raise4s/how-to/test-with-munit/): MUnit integration for the Raise DSL.
* [`scalatest-raise4s`](https://rcardin.github.io/raise4s/how-to/test-with-scalatest/): ScalaTest integration for the Raise DSL.

## Documentation

The guides, the reference and the API are on the site of the library: <https://rcardin.github.io/raise4s/>.

## Contributing

If you want to contribute to the project, please do it! Any help is welcome.

## Acknowledgments

The Raise DSL of the Arrow Kt library is the inspiration for this project. I want to thank the Arrow Kt team for their outstanding work. In detail, thanks to Simon Vergauwen for the great discussions we had on Slack. A lot of thanks also to Daniel Ciocîrlan, my mentor and friend.
