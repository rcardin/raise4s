package in.rcard.raise4s

/** Unified imports for all raise4s Cats integrations.
  *
  * For production code, prefer granular imports:
  * {{{
  * import in.rcard.raise4s.syntax.validated.given
  * import in.rcard.raise4s.instances.raise.given
  * }}}
  *
  * This object is provided for convenience and quick exploration.
  *
  * Example:
  * {{{
  * import in.rcard.raise4s.all.{given, *}
  *
  * // Now have access to all methods and syntax
  * val v = validated.validated { Raise.raise("error") }
  * }}}
  */
object all {
  export cats.validated
  export cats.accumulate

  export syntax.all.*

  export instances.raise.given
  export instances.accumulate.given
}
