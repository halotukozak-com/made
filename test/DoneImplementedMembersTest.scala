package halotukozak.made

trait PartlyImplemented:
  def hello: String = "hi"
  val eager: Int = 1
  def greet(name: String): String = s"$hello $name"
  def code: Int

trait FullyImplemented:
  def hello: String = "hi"

trait ImplementedWithTargetName:
  @scala.annotation.targetName("pp")
  def f: Int = 1
  def g: Int

abstract class ImplementedException extends Exception:
  def code: Int

class DoneImplementedMembersTest extends munit.FunSuite:

  test("materializeTo takes handlers only for abstract members"):
    val service = Tuple1(() => 2).materializeTo[PartlyImplemented]

    assertEquals((service.code, service.greet("you"), service.eager), (2, "hi you", 1))

  test("a type without abstract members takes no handlers"):
    val service = EmptyTuple.materializeTo[FullyImplemented]

    assertEquals(service.hello, "hi")

  test("an implemented method with a target name does not block materialization"):
    val service = Tuple1(() => 2).materializeTo[ImplementedWithTargetName]

    assertEquals((service.f, service.g), (1, 2))

  test("members inherited from Exception need no handler"):
    assertEquals(Tuple1(() => 1).materializeTo[ImplementedException].code, 1)
