package halotukozak.made

trait LiteralMembers:
  val one: 1
  def name: "made"
  var flag: true

class DoneLiteralTypesTest extends munit.FunSuite:

  test("members of literal types keep them through derivation and materialization"):
    val done = Done.derived[LiteralMembers]
    val one *: name *: flag *: EmptyTuple = done.operations
    val getOne: () => 1 = () => 1
    val getName: () => "made" = () => "made"
    val getFlag: () => true = () => true
    val setFlag: true => Unit = _ => ()
    val service = (getOne, getName, (get = getFlag, set = setFlag)).materializeTo[LiteralMembers]

    summon[one.OutputType =:= 1]
    summon[name.OutputType =:= "made"]
    assertEquals[Any, Any](one.apply(service), 1)
    assertEquals[Any, Any](name.apply(service), "made")
    assertEquals[Any, Any](flag.apply(service), true)
