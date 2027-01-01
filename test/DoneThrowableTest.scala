package halotukozak.made

abstract class Failure extends Exception:
  def code: Int

class DoneThrowableTest extends munit.FunSuite:

  test("a throwable takes handlers for its own members only and stays throwable"):
    val failure = Tuple1(() => 7).materializeTo[Failure]

    val thrown = intercept[Failure](throw failure)

    assertEquals(thrown.code, 7)
    assert(thrown.getStackTrace.nn.nonEmpty)
