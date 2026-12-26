package in.rcard.raise4s.syntax

/** Combined syntax extensions for all raise4s Cats integrations.
  *
  * Import this object to get all syntax extensions at once:
  * {{{
  * import in.rcard.raise4s.syntax.all.given
  * }}}
  */
object all extends AllSyntax

/** Trait combining all syntax extension traits.
  *
  * This trait can be mixed in to provide all syntax extensions.
  */
trait AllSyntax extends ValidatedSyntax with AccumulateSyntax
