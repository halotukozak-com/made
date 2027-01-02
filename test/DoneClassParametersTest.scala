package halotukozak.made

abstract class Greeter(val greeting: String, val times: Int):
  def name: String
  final def greet: String = List.fill(times)(s"$greeting $name").mkString(", ")

abstract class Chained[A](first: A)(second: List[A]):
  final def all: List[A] = first :: second
  def size: Int

abstract class ParameterizedBase(x: Int):
  def f: Int
  final def sum: Int = x + f

type ParameterizedAlias = ParameterizedBase

class DoneClassParametersTest extends munit.FunSuite:

  test("materializing a class with constructor parameters returns a function taking them"):
    val make = Tuple1(() => "Ada").materializeTo[Greeter]

    assertEquals(make("hi", 2).greet, "hi Ada, hi Ada")

  test("the handlers are shared by the instances"):
    val make: (String, Int) => Greeter = Tuple1(() => "Ada").materializeTo[Greeter]

    assertEquals((make("hi", 1).greet, make("yo", 1).greet), ("hi Ada", "yo Ada"))

  test("every parameter list is a function of its own, and type arguments are applied"):
    val make = Tuple1(() => 1).materializeTo[Chained[Int]]

    val curried = make(1)(List(2))

    assertEquals((curried.all, curried.size), (List(1, 2), 1))

  test("an alias of a class with constructor parameters can be materialized"):
    assertEquals(Tuple1(() => 1).materializeTo[ParameterizedAlias].apply(2).sum, 3)

  test("a constructor with a using clause is refused with a reason"):
    val errors = scala.compiletime.testing.typeCheckErrors(
      """
        abstract class X(using Ordering[Int]):
          def f: Int
        Tuple1(() => 1).materializeTo[X]
      """,
    )
    assert(errors.exists(_.message.contains("constructor with a using clause")), errors)
