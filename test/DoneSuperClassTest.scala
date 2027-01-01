package halotukozak.made

class SuperBase[A]:
  def inherited: Int = 1

trait Extending extends SuperBase[String]:
  def f: Int

class DoneSuperClassTest extends munit.FunSuite:

  test("a materialized trait which extends a class is also an instance of it"):
    val extending = (() => 2, () => 3).materializeTo[Extending]

    assertEquals((extending.inherited + extending.f, extending: SuperBase[String]), (5, extending))

  test("a trait which extends a class with parameters is refused"):
    val errors = scala.compiletime.testing.typeCheckErrors(
      """
        class Parent(x: Int)
        trait X extends Parent:
          def f: Int
        Tuple1(() => 1).materializeTo[X]
      """,
    )
    assert(errors.exists(_.message.contains("class Parent has parameters")), errors)
