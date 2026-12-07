package halotukozak.made.annotation

import language.experimental.captureChecking
import language.experimental.separationChecking

/**
 * Marks a field to use `SingletonBranch[F].empty` as its default value, where the field's type is `F[A]`.
 *
 * Requires a `SingletonBranch` instance for the field's type to be in implicit
 * scope. In the default resolution priority chain:
 * `@whenAbsent` > `@optionalParam` > constructor default.
 *
 * @see [[halotukozak.commons.SingletonBranch]]
 * @see [[whenAbsent]]
 * @see [[MetaAnnotation]]
 */
class optionalParam extends MetaAnnotation
