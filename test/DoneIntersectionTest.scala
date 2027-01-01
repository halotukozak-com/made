package halotukozak.made

trait Reader:
  def read: Int
  def name: Any
  def shared: Int

trait Writer:
  def write(value: Int): Unit
  def name: String
  def shared: Int

abstract class Resource:
  def close: Int

trait Implemented:
  def label: String = "labelled"

trait Declared:
  def label: String

trait Base:
  def inherited: Int = 1

trait Overriding extends Base:
  override def inherited: Int = 2

trait Inheriting extends Base

class DoneIntersectionTest extends munit.FunSuite:

  test("a member which one part inherits and another overrides is one operation"):
    val both = Tuple1(() => 3).materializeTo[Inheriting & Overriding]

    assertEquals(both.inherited, 3)

  test("an intersection has one operation for a member its parts share"):
    var written = 0
    val both: Reader & Writer = (
      () => 1,
      () => "name",
      () => 2,
      (args: (value: Int)) => written = args.value,
    ).materializeTo[Reader & Writer]

    both.write(3)

    assertEquals((both.read, both.name: String, both.shared, written), (1, "name", 2, 3))

  test("an intersection of a trait and a class can be materialized"):
    val both = (() => 1, () => "name").materializeTo[Declared & Resource]

    assertEquals((both.close, both.label), (1, "name"))

  test("an implemented part of an intersection needs no other handler than an override"):
    val both = Tuple1(() => "overridden").materializeTo[Declared & Implemented]

    assertEquals(both.label, "overridden")

  test("the label of an intersection names its parts"):
    val done = Done.derived[Reader & Writer]

    summon[done.Label =:= "Reader & Writer"]

  test("parts with members of incompatible types are refused"):
    val errors = scala.compiletime.testing.typeCheckErrors(
      """
        trait A:
          def f: Int
        trait B:
          def f: String
        Done.derived[A & B]
      """,
    )
    assert(errors.exists(_.message.contains("members named f have incompatible types")), errors)
