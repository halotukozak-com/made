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

  test("higher-kinded and self-referring type parameters are compile errors"):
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
