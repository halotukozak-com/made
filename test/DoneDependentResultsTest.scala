package halotukozak.made

trait Key:
  type Value

trait NumberKey:
  type Value <: Number

trait DependentStore:
  def get(key: Key): key.Value
  def number(key: NumberKey): key.Value
  def same(a: String): a.type
  def plain: Int

trait DependentDefaults:
  def same(a: String): a.type = a
  def plain: Int

class DependentStoreImpl extends DependentStore:
  def get(key: Key): key.Value = null.asInstanceOf[key.Value]
  def number(key: NumberKey): key.Value = null.asInstanceOf[key.Value]
  def same(a: String): a.type = a
  def plain: Int = 1

class DoneDependentResultsTest extends munit.FunSuite:

  test("a result depending on a parameter is typed as its upper bound"):
    Done.derived[DependentStore].operations match
      case get *: number *: same *: _ *: EmptyTuple =>
        summon[get.OutputType =:= Any]
        summon[number.OutputType =:= Number]
        summon[same.OutputType =:= String]
        assertEquals(same(DependentStoreImpl(), Tuple1("x")), "x")

  test("a concrete method with a dependent result keeps its implementation"):
    Done.derived[DependentDefaults].operations match
      case same *: _ *: EmptyTuple => summon[same.Overridable =:= false]: Unit

    val defaults = Tuple1(() => 1).materializeTo[DependentDefaults]

    assertEquals((defaults.same("y"): String, defaults.plain), ("y", 1))

  test("an abstract method with a dependent result cannot be materialized"):
    val errors = scala.compiletime.testing.typeCheckErrors(
      """
        trait X:
          def same(a: String): a.type
        Tuple1((args: (a: String)) => args.a).materializeTo[X]
      """,
    )
    assert(errors.exists(_.message.contains("result type that depends on a parameter")), errors)
