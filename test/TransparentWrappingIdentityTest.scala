package halotukozak.made

import language.experimental.captureChecking
import language.experimental.separationChecking

class TransparentWrappingIdentityTest extends munit.FunSuite:
  test("identity wraps and unwraps to the same value"):
    val wrapping = TransparentWrapping.identity[String]
    val value = "value"
    assert(wrapping.wrap(value) eq value)
    assert(wrapping.unwrap(value) eq value)
