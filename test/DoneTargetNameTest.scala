package halotukozak.made

trait WithConcreteTargetName:
  @scala.annotation.targetName("pp")
  def f: Int = 1
  def g: Int

class DoneTargetNameTest extends munit.FunSuite:

  test("an implemented method with a target name is not overridable"):
    Done.derived[WithConcreteTargetName].operations match
      case f *: g *: EmptyTuple =>
        summon[f.Overridable =:= false]
        summon[g.Overridable =:= true]: Unit
