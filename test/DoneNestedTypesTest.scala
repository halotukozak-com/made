package halotukozak.made

class Registry:
  class Key(val name: String)
  def read(key: Key): String = key.name

trait Factory:
  class Product(val id: Int)
  def make(id: Int): Product
  def id(product: Product): Int

class DoneNestedTypesTest extends munit.FunSuite:

  test("a derived operation takes an argument of a type nested in the mirrored one"):
    val op *: EmptyTuple = Done.derived[Registry].operations
    val registry = new Registry

    assertEquals(op.apply(registry, new registry.Key("a")), "a")

  test("materialized methods take and return a type nested in the mirrored one"):
    lazy val factory: Factory =
      (
        (args: (id: Int)) => new factory.Product(args.id),
        (args: (product: Factory#Product)) => args.product.id,
      ).materializeTo[Factory]

    assertEquals(factory.id(factory.make(3)), 3)
