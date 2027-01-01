package halotukozak.made

// capture and separation checking are off here: `Tuple.Map` over `op.InputElems` does not reduce
// https://github.com/halotukozak-com/made/issues/220

import scala.annotation.targetName

trait FormParams:
  def varargs(as: Int*): Int
  def varargsAfter(a: Int)(bs: String*): Int
  def named(a: Int)(using ordering: Ordering[Int]): Int
  def anonymous(using Ordering[Int]): Int
  def old(a: Int)(implicit ordering: Ordering[Int]): Int
  def contextParam(g: Ordering[Int] ?=> Int): Int
  def emptyLists()(): Int
  def bounds[A: {Ordering, Numeric}](a: A): A
  def union[A <: Int | String](a: A): A
  def singleton[A <: Singleton](a: A): A
  def wildcard(a: List[?]): Int

trait FormDefaults:
  def single(a: Int = 1): Int
  def curried(a: Int)(b: Int = a + 1): Int

trait FormVar:
  var x: Int

trait FormNothing:
  def mono(a: Int): Nothing
  def poly[A](a: A): Nothing

trait FormVarargsFirst:
  def explicit(as: Int*)(b: Int): Int
  def contextual(as: Int*)(using ordering: Ordering[Int]): Int

trait FormTargetName:
  @targetName("plus") def +(a: Int): Int

trait FormFixed:
  def load(id: Int): Int
  final def twice(id: Int): Int = load(id) * 2
  inline def thrice(id: Int): Int = load(id) * 3
  given ordering: Ordering[Int] = Ordering.Int

trait FormNames:
  def +:(a: Int): Int
  def ++(a: Int): Int
  def `my op`(`a b`: Int): Int
  def unary_- : Int
  def apply(i: Int): Int
  def update(i: Int, value: Int): Unit
  def x: Int
  def x_=(value: Int): Unit

trait FormMembers:
  val strict: Int
  given ordering: Ordering[Int] = scala.compiletime.deferred

trait FormAlias:
  type Out = Int
  def f[A](a: A): Out

trait FormBase[T]:
  def get: T
  def map[B](f: T => B): B

trait FormInherited extends FormBase[Int]

trait FormWide:
  def value: Any

trait FormNarrow extends FormWide:
  override def value: String

abstract class FormClass:
  def f(a: Int): Int

trait FormOverloaded:
  def f(a: Int): String
  def f(a: String): String

trait FormContextResult:
  def f(a: Int): Ordering[Int] ?=> Int

class DoneFormsTest extends munit.FunSuite:

  test("kinds of parameters and type parameters"):
    val params = (
      (args: (as: Seq[Int])) => args.as.sum,
      (args: (a: Int, bs: Seq[String])) => args.a + args.bs.size,
      (args: (a: Int, ordering: Ordering[Int])) => args.a,
      (args: (`x$1`: Ordering[Int])) => args.`x$1`.compare(1, 2),
      (args: (a: Int, ordering: Ordering[Int])) => args.a,
      (args: (g: Ordering[Int] ?=> Int)) => args.g(using Ordering.Int),
      () => 7,
      [A] => (args: (a: A, `evidence$1`: Ordering[A], `evidence$2`: Numeric[A])) => args.a,
      [A <: Int | String] => (args: (a: A)) => args.a,
      [A <: Singleton] => (args: (a: A)) => args.a,
      (args: (a: List[?])) => args.a.size,
    ).materializeTo[FormParams]

    assertEquals(params.varargs(1, 2, 3), 6)
    assertEquals(params.varargsAfter(1)("a", "b"), 3)
    assertEquals(params.named(1), 1)
    assertEquals(params.anonymous, -1)
    assertEquals(params.old(2), 2)
    assertEquals(params.contextParam(3), 3)
    assertEquals(params.emptyLists()(), 7)
    assertEquals(params.bounds(4), 4)
    assertEquals(params.union("a"), "a")
    assertEquals(params.singleton(5), 5)
    assertEquals(params.wildcard(List(1, 2)), 2)

  test("symbolic, right associative, backticked, unary, apply, update and setter names"):
    var written: List[(Int, Int)] = Nil
    var x = 1
    val names = (
      (args: (a: Int)) => args.a,
      (args: (a: Int)) => args.a + 1,
      (args: (`a b`: Int)) => args.`a b`,
      () => -1,
      (args: (i: Int)) => args.i * 10,
      (args: (i: Int, value: Int)) => written = (args.i, args.value) :: written,
      () => x,
      (args: (value: Int)) => x = args.value,
    ).materializeTo[FormNames]

    assertEquals(1 +: names, 1)
    assertEquals(names ++ 1, 2)
    assertEquals(names.`my op`(3), 3)
    assertEquals(-names, -1)
    assertEquals(names(2), 20)
    names(0) = 9
    assertEquals(written, List((0, 9)))
    names.x = 5
    assertEquals(names.x, 5)

  test("an abstract val and a deferred given"):
    val members = (() => 1, () => Ordering.Int.reverse).materializeTo[FormMembers]
    assertEquals(members.strict, 1)
    assertEquals(members.ordering.compare(1, 2), 1)

  test("a type alias member"):
    val alias = Tuple1([A] => (args: (a: A)) => 1).materializeTo[FormAlias]
    assertEquals(alias.f("a"), 1)

  test("members inherited from a generic trait"):
    val inherited = (() => 1, [B] => (args: (f: Int => B)) => args.f(1)).materializeTo[FormInherited]
    assertEquals(inherited.get, 1)
    assertEquals(inherited.map(_ + 1), 2)

  test("an override with a narrower type and an abstract class"):
    assertEquals(Tuple1(() => "s").materializeTo[FormNarrow].value, "s")
    assertEquals(Tuple1((args: (a: Int)) => args.a).materializeTo[FormClass].f(1), 1)

  test("overloaded methods take handlers in declaration order"):
    val overloaded = ((args: (a: Int)) => "int", (args: (a: String)) => "string").materializeTo[FormOverloaded]
    assertEquals(overloaded.f(1), "int")
    assertEquals(overloaded.f("a"), "string")

  test("a context function result"):
    // a lambda literal would be applied to the given `Ordering` at once
    val handler = new (((a: Int)) => Ordering[Int] ?=> Int):
      def apply(args: (a: Int)): Ordering[Int] ?=> Int = args.a
    assertEquals(Tuple1(handler).materializeTo[FormContextResult].f(1), 1)

  test("a method with default parameter values passes them to the handler"):
    val service: FormDefaults = (
      (args: (a: Int)) => args.a,
      (args: (a: Int, b: Int)) => args.a * 10 + args.b,
    ).materializeTo[FormDefaults]

    assertEquals(service.single(), 1)
    assertEquals(service.curried(2)(), 23)

  test("an abstract var reads and writes through its handlers"):
    var stored = 1
    val service: FormVar = Tuple1((get = () => stored, set = (value: Int) => stored = value)).materializeTo[FormVar]

    service.x = 5

    assertEquals(stored, 5)
    assertEquals(service.x, 5)

  test("methods returning Nothing fail with what the handler throws"):
    val service: FormNothing = (
      (args: (a: Int)) => sys.error(s"mono ${args.a}"): Nothing,
      [A] => (args: (a: A)) => sys.error(s"poly ${args.a}"): Nothing,
    ).materializeTo[FormNothing]

    assertEquals(intercept[RuntimeException](service.mono(1)).getMessage, "mono 1")
    assertEquals(intercept[RuntimeException](service.poly("x")).getMessage, "poly x")

  test("a var is one operation that reads and writes it"):
    val done = Done.derived[FormVar]
    val op *: EmptyTuple = done.operations
    var stored = 1
    val service: FormVar = Tuple1((get = () => stored, set = (value: Int) => stored = value)).materializeTo[FormVar]

    op.set(service, 7)

    summon[op.Label =:= "x"]
    assertEquals(op.apply(service), 7)

  test("a varargs clause may be followed by another clause"):
    val service: FormVarargsFirst = (
      (args: (as: Seq[Int], b: Int)) => args.as.sum * 10 + args.b,
      (args: (as: Seq[Int], ordering: Ordering[Int])) => args.as.max(using args.ordering),
    ).materializeTo[FormVarargsFirst]

    assertEquals(service.explicit(1, 2)(3), 33)
    assertEquals(service.contextual(1, 3, 2), 3)

  test("a method with a target name is mirrored but refused by materializeTo"):
    val done = Done.derived[FormTargetName]
    summon[Tuple1["+"] =:= Tuple1[Tuple.Head[done.Operations]#Label]]

    val errors = compileErrors("Tuple1((args: (a: Int)) => args.a).materializeTo[FormTargetName]")

    assert(errors.contains("method + has a @targetName"), errors)

  test("final and inline methods and concrete givens take no handler and keep their implementation"):
    val service: FormFixed = Tuple1((args: (id: Int)) => args.id + 1).materializeTo[FormFixed]

    assertEquals(service.twice(1), 4)
    assertEquals(service.thrice(1), 6)
    assertEquals(service.ordering.compare(1, 2), -1)

  test("final and inline methods and concrete givens are still operations"):
    val done = Done.derived[FormFixed]
    val _ *: twice *: _ = done.operations

    summon[Tuple.Size[done.Operations] =:= 4]
    assertEquals(twice.apply(Tuple1((args: (id: Int)) => args.id).materializeTo[FormFixed], Tuple1(3)), 6)
