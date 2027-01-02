package halotukozak.made

import halotukozak.made.annotation.name

@name("custom")
trait NamedBase:
  def f: Int

type NamedAlias = NamedBase

class DoneAliasNameTest extends munit.FunSuite:

  test("derivation through a type alias keeps the name annotation"):
    val done = Done.derived[NamedAlias]

    summon[done.Label =:= "custom"]: Unit
