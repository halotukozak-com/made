package halotukozak.made

trait ConcreteShouting:
  extension (s: String) def shout: String = s.toUpperCase.nn
  def plain: Int

class DoneExtensionTest extends munit.FunSuite:

  test("a concrete extension method keeps its implementation"):
    val shouting = Tuple1(() => 1).materializeTo[ConcreteShouting]

    import shouting.shout

    assertEquals(("a".shout, shouting.plain), ("A", 1))

  test("an abstract extension method is refused with a reason"):
    val errors = scala.compiletime.testing.typeCheckErrors(
      """
        trait X:
          extension (s: String) def shout: String
        Tuple1((args: (s: String)) => args.s).materializeTo[X]
      """,
    )
    assert(errors.exists(_.message.contains("method shout is an extension method")), errors)
