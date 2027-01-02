package halotukozak.made

trait WithCompileTimeOnly:
  def a: Int = 1
  @scala.annotation.compileTimeOnly("nope")
  def c: Int = 2

class DoneCompileTimeOnlyTest extends munit.FunSuite:

  test("a concrete compileTimeOnly member is not an operation"):
    Done.derived[WithCompileTimeOnly].operations match
      case a *: EmptyTuple => assertEquals(a(new WithCompileTimeOnly {}), 1)
