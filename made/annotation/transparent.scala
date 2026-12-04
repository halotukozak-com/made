package halotukozak.made.annotation

import language.experimental.captureChecking
import language.experimental.separationChecking

/**
 * Marks a case class for `Made.Transparent` derivation instead of `Made.Product`.
 *
 * The case class must have exactly one constructor field. `@generated`
 * members are not supported on `@transparent` types and will cause a
 * compile error. The resulting mirror provides `wrap`/`unwrap` methods
 * for the single field.
 *
 * @see [[halotukozak.made.Made.Transparent]]
 * @see [[halotukozak.made.TransparentWrapping]]
 * @see [[MetaAnnotation]]
 */
class transparent extends MetaAnnotation
