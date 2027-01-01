package halotukozak.made

// capture and separation checking are off here: `Tuple.Map` over `op.InputElems` does not reduce
// https://github.com/halotukozak-com/made/issues/220

trait Generics:
  def id[A](a: A): A
  def pair[A <: CharSequence, B](a: A)(b: B): (A, B)
  def empty[A]: List[A]
  def unit[A](a: A): Unit
  def plain: Int

class Concrete:
  def pick[A](a: A, others: List[A]): A = others.headOption.getOrElse(a)

trait Largest:
  def largest[A: Ordering](a: A, b: A): A

trait Guarded:
  protected def wrap[A](a: A): Option[A]
  private[made] def read: Option[String] = wrap("x")

trait Holder[T]:
  def keep[A >: T](a: A): A

trait Repeated:
  def count[A](as: A*): Int

trait PolymorphicValues:
  def first[A](f: [B] => B => B, a: A): A
  def identityFor[A](a: A): [B] => B => B

trait Mapper[T]:
  def map[B](f: T => B): B

trait Overloaded:
  def show[A](a: A): String
  def show[A](a: A, b: A): String

trait Sorted:
  def max[A](a: A, b: A)(using ordering: Ordering[A]): A

trait Interleaved:
  def pair(a: Int)[B](b: B): (Int, B)
  def three[A](a: A)[B <: CharSequence](b: B)(c: A)[C](d: C): String
  def late()[B]: List[B]

class Curried:
  def pair(a: Int)[B](b: B)(c: Int): (Int, B) = (a + c, b)

class DonePolymorphicTest extends munit.FunSuite:

  test("materialize takes a polymorphic handler for a method with type parameters"):
    var seen: List[Any] = Nil
    val generics = (
      [A] => (args: (a: A)) => args.a,
      [A <: CharSequence, B] => (args: (a: A, b: B)) => (args.a, args.b),
      [A] => () => List.empty[A],
      [A] => (args: (a: A)) => seen = args.a :: seen,
      () => 1,
    ).materializeTo[Generics]

    assertEquals(generics.id(1), 1)
    assertEquals(generics.id("a"), "a")
    assertEquals(generics.pair("a")(2), ("a", 2))
    assertEquals(generics.empty[Int], Nil)
    generics.unit(3)
    assertEquals(seen, List[Any](3))
    assertEquals(generics.plain, 1)

  test("context bounds are passed to the handler"):
    val largest =
      Tuple1([A] => (args: (a: A, b: A, `evidence$1`: Ordering[A])) => args.`evidence$1`.max(args.a, args.b))
        .materializeTo[Largest]
    assertEquals(largest.largest(1, 2), 2)

  test("an abstract protected method with type parameters is implemented"):
    val guarded = Tuple1([A] => (args: (a: A)) => Some(args.a)).materializeTo[Guarded]
    assertEquals(guarded.read, Some("x"))

  test("a lower bound given by the type parameter of the trait"):
    val holder = Tuple1([A >: Int] => (args: (a: A)) => args.a).materializeTo[Holder[Int]]
    assertEquals(holder.keep(1), 1)

  test("a handler that is not polymorphic is rejected"):
    val errors = scala.compiletime.testing.typeCheckErrors(
      """
        (
          (args: (a: Int)) => args.a,
          [A <: CharSequence, B] => (args: (a: A, b: B)) => (args.a, args.b),
          [A] => () => List.empty[A],
          [A] => (args: (a: A)) => (),
          () => 1,
        ).materializeTo[Generics]
      """,
    )
    assert(errors.nonEmpty)

  test("a handler with a narrower bound is rejected"):
    val errors = scala.compiletime.testing.typeCheckErrors(
      """Tuple1([A <: String] => (args: (a: A)) => args.a).materializeTo[Holder[Int]]""",
    )
    assert(errors.nonEmpty)

  test("a method with type parameters is described at its upper bounds"):
    val done = Done.derived[Generics]
    val pair = done.operations match
      case _ *: pair *: _ => pair
    val _: (CharSequence, Any) = null.asInstanceOf[pair.TypeParams]
    val _: (CharSequence, Any) = null.asInstanceOf[pair.OutputType]
    val _: (CharSequence, Any) = null.asInstanceOf[pair.Args]
    val _: [A <: CharSequence, B] => (args: (a: A, b: B)) => (A, B) = null.asInstanceOf[pair.Handler]

  test("apply calls the method at the upper bounds, bind with chosen type arguments"):
    val done = Done.derived[Concrete]
    val concrete = Concrete()
    done.operations match
      case pick *: EmptyTuple =>
        val widened: Any = pick.apply(concrete, (1, List(2)))
        assertEquals(widened, 2)
        val narrowed: String = pick.bind(concrete)[String]((a = "a", others = Nil))
        assertEquals(narrowed, "a")

  test("bind of a method with no parameters and of one returning Unit"):
    val generics = (
      [A] => (args: (a: A)) => args.a,
      [A <: CharSequence, B] => (args: (a: A, b: B)) => (args.a, args.b),
      [A] => () => List.empty[A],
      [A] => (args: (a: A)) => (),
      () => 1,
    ).materializeTo[Generics]
    Done.derived[Generics].operations match
      case _ *: pair *: empty *: unit *: _ =>
        assertEquals(pair.bind(generics)[String, Int]((a = "a", b = 1)), ("a", 1))
        assertEquals(empty.bind(generics)[Int](), Nil)
        unit.bind(generics)[Int]((a = 1))

  test("abstract methods with unsupported signatures are compile errors"):
    val higherKinded = scala.compiletime.testing.typeCheckErrors(
      """
        trait X:
          def f[F[_]](a: F[Int]): Int
        Done.derived[X]
      """,
    )
    assert(higherKinded.exists(_.message.contains("higher-kinded")), higherKinded)
    val fBounded = scala.compiletime.testing.typeCheckErrors(
      """
        trait X:
          def f[A <: Comparable[A]](a: A): A
        Done.derived[X]
      """,
    )
    assert(fBounded.exists(_.message.contains("bound refers")), fBounded)
    val dependent = scala.compiletime.testing.typeCheckErrors(
      """
        trait X:
          def f[A](a: A): a.type
        Done.derived[X]
      """,
    )
    assert(dependent.exists(_.message.contains("depends on a parameter")), dependent)
    val monomorphicDependent = scala.compiletime.testing.typeCheckErrors(
      """
        trait X:
          def f(d: Dependency): d.T
        Done.derived[X]
      """,
    )
    assert(monomorphicDependent.exists(_.message.contains("depends on a parameter")), monomorphicDependent)

  test("abstract methods with types depending on a parameter are compile errors"):
    val singletonParam = scala.compiletime.testing.typeCheckErrors(
      """
        trait X:
          def f(a: String)(b: a.type): Int
        Done.derived[X]
      """,
    )
    assert(singletonParam.exists(_.message.contains("depends on a parameter")), singletonParam)
    val singletonResult = scala.compiletime.testing.typeCheckErrors(
      """
        trait X:
          def f(a: AnyRef): a.type
        Done.derived[X]
      """,
    )
    assert(singletonResult.exists(_.message.contains("depends on a parameter")), singletonResult)
    val pathResult = scala.compiletime.testing.typeCheckErrors(
      """
        trait X:
          def f(d: Dependency): d.T
        Done.derived[X]
      """,
    )
    assert(pathResult.exists(_.message.contains("depends on a parameter")), pathResult)
    val pathParam = scala.compiletime.testing.typeCheckErrors(
      """
        trait X:
          def f(d: Dependency)(t: d.T): Unit
        Done.derived[X]
      """,
    )
    assert(pathParam.exists(_.message.contains("depends on a parameter")), pathParam)
    val usingClause = scala.compiletime.testing.typeCheckErrors(
      """
        trait X:
          def f(a: String)(using Ordering[a.type]): Int
        Done.derived[X]
      """,
    )
    assert(usingClause.exists(_.message.contains("depends on a parameter")), usingClause)

  test("a repeated parameter of a method with type parameters is taken as a Seq"):
    val repeated = Tuple1([A] => (args: (as: Seq[A])) => args.as.size).materializeTo[Repeated]
    assertEquals(repeated.count(1, 2, 3), 3)
    assertEquals(repeated.count[String](), 0)
    Done.derived[Repeated].operations match
      case count *: EmptyTuple => assertEquals(count.bind(repeated)[Int]((as = Seq(1, 2))), 2)

  test("parameters and results may be polymorphic functions"):
    // the handler does not call `args.f`: the compiler fails to type that call in a polymorphic lambda
    val values = (
      [A] => (args: (f: [B] => B => B, a: A)) => args.a,
      [A] => (args: (a: A)) => [B] => (b: B) => b,
    ).materializeTo[PolymorphicValues]
    assertEquals(values.first([B] => (b: B) => b, 1), 1)
    assertEquals(values.identityFor("a")[Int](2), 2)

  test("a parameter type may use the type parameter of the trait"):
    val mapper = Tuple1([B] => (args: (f: Int => B)) => args.f(1)).materializeTo[Mapper[Int]]
    assertEquals(mapper.map(_ + 1), 2)

  test("overloaded methods with type parameters take their own handlers"):
    val overloaded = (
      [A] => (args: (a: A)) => s"${args.a}",
      [A] => (args: (a: A, b: A)) => s"${args.a} ${args.b}",
    ).materializeTo[Overloaded]
    assertEquals(overloaded.show(1), "1")
    assertEquals(overloaded.show(1, 2), "1 2")

  test("a using parameter is passed to the handler"):
    val sorted = Tuple1([A] => (args: (a: A, b: A, ordering: Ordering[A])) => args.ordering.max(args.a, args.b))
      .materializeTo[Sorted]
    assertEquals(sorted.max(1, 2), 2)

  test("a concrete method with type parameters is overridden by its handler"):
    val concrete = Tuple1([A] => (args: (a: A, others: List[A])) => args.a).materializeTo[Concrete]
    assertEquals(concrete.pick(1, List(2)), 1)

  test("a handler repeats the clauses of a method with type parameters after a parameter list"):
    val interleaved = (
      (args: (a: Int)) => [B] => (args2: (b: B)) => (args.a, args2.b),
      [A] =>
        (first: (a: A)) =>
          [B <: CharSequence] =>
            (second: (b: B, c: A)) => [C] => (third: (d: C)) => s"${first.a} ${second.b} ${second.c} ${third.d}",
      () => [B] => () => List.empty[B],
    ).materializeTo[Interleaved]

    assertEquals(interleaved.pair(1)("b"), (1, "b"))
    assertEquals(interleaved.three(1)("b")(2)(true), "1 b 2 true")
    assertEquals(interleaved.late()[Int], Nil)

    val done = Done.derived[Interleaved]
    val _: 3 = null.asInstanceOf[Tuple.Size[done.Operations]]
    val pair = done.operations(0)
    val three = done.operations(1)
    val late = done.operations(2)
    assertEquals(pair.bind(interleaved)((a = 3))[String]((b = "c")), (3, "c"))
    assertEquals(three.bind(interleaved)[Int]((a = 1))[String]((b = "b", c = 2))[Int]((d = 3)), "1 b 2 3")
    assertEquals(late.bind(interleaved)()[Int](), Nil)

  test("apply takes the arguments of all clauses, ParamLists leaves the type clauses out"):
    Done.derived[Curried].operations match
      case pair *: EmptyTuple =>
        val widened: Any = pair.apply(Curried(), (1, "b", 2))
        assertEquals(widened, (3, "b"))
        val _: (1, 1, 1) = null.asInstanceOf[pair.ParamLists]
