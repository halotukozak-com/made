package halotukozak.made

trait SelfTyped:
  this: Serializable =>
  def f: Int

class DoneSelfTypeTest extends munit.FunSuite:

  test("a trait with a self type alone is refused with a reason"):
    val errors = scala.compiletime.testing.typeCheckErrors("Tuple1(() => 1).materializeTo[SelfTyped]")
    assert(errors.exists(_.message.contains("SelfTyped has a self type Serializable")), errors)
