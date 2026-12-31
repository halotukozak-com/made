package halotukozak.made
package outside

import language.experimental.captureChecking
import language.experimental.separationChecking

import halotukozak.made.hidden.{Abstract, AbstractClass, Child}

class DoneHiddenMembersFromOutsideTest extends munit.FunSuite:

  test("abstract protected and qualified private members are implemented, concrete ones are kept"):
    val instance = (
      () => 1,
      (args: (i: Int)) => args.i * 10,
      (args: (a: Int, b: String)) => args.b * args.a,
      () => "v",
      () => 5,
    ).materializeTo[Abstract]
    assertEquals(instance.read, "1 20 ccc v 5 0 1")

  test("an inherited abstract member is implemented, one that a child defines is kept"):
    val instance = Tuple1(() => 1).materializeTo[Child]
    assertEquals(instance.readParent, 11)

  test("an abstract protected member of a class"):
    assertEquals(Tuple1(() => 7).materializeTo[AbstractClass].read, 7)

  test("an abstract protected member is an operation that cannot be invoked"):
    val errors = scala.compiletime.testing.typeCheckErrors(
      """
        val instance = Tuple1(() => 7).materializeTo[AbstractClass]
        val done = Done.derived[AbstractClass]
        done.operations match
          case op *: EmptyTuple => op.apply(instance)
      """,
    )
    assert(errors.exists(_.message.contains("Required: op.Receiver")), errors)

  test("an abstract protected member cannot be invoked through the mirror"):
    val errors = scala.compiletime.testing.typeCheckErrors(
      """
        val instance = Tuple1(() => 7).materializeTo[AbstractClass]
        val done = Done.derived[AbstractClass]
        done.operations match
          case op *: EmptyTuple => done.invoke(op, instance, EmptyTuple)
      """,
    )
    assert(errors.exists(_.message.contains("Required: op.Receiver")), errors)
