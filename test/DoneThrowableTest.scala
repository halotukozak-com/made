package halotukozak.made

abstract class Failure extends Exception:
  def code: Int

abstract class Described extends Exception:
  override def getMessage: String = "default"

class DoneThrowableTest extends munit.FunSuite:

  test("members inherited from Throwable are not operations"):
    Done.derived[Failure].operations match
      case code *: EmptyTuple => summon[code.Label =:= "code"]: Unit

  test("an overridden Throwable member is still an operation"):
    Done.derived[Described].operations match
      case getMessage *: EmptyTuple => summon[getMessage.Label =:= "getMessage"]: Unit
