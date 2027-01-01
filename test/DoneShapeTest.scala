package halotukozak.made

trait ShapeService:
  def size: Int
  def show(value: Any): Any
  final def twice: Int = size * 2

sealed trait ShapeSealed:
  def size: Int

class DoneShapeTest extends munit.FunSuite:

  test("the shape holds one handler per overridable operation"):
    val done = Done.derived[ShapeService]

    val handlers: done.Shape = (() => 1, (args: (value: Any)) => args.value)

    assertEquals(handlers.materializeTo[ShapeService].twice, 2)

  test("the shape of a type that cannot be materialized is Nothing"):
    val done = Done.derived[ShapeSealed]

    summon[done.Shape =:= Nothing]
