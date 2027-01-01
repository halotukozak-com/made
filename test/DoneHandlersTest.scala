package halotukozak.made

trait HandlersService:
  def size: Int
  def show(value: Any): Any
  final def twice: Int = size * 2

sealed trait HandlersSealed:
  def size: Int

class DoneHandlersTest extends munit.FunSuite:

  test("Done.Handlers holds one handler per overridable operation"):
    val done = Done.derived[HandlersService]

    val handlers: done.Handlers = (() => 1, (args: (value: Any)) => args.value)

    assertEquals(handlers.materializeTo[HandlersService].twice, 2)

  test("Done.Handlers of a type that cannot be materialized is Nothing"):
    val done = Done.derived[HandlersSealed]

    summon[done.Handlers =:= Nothing]
