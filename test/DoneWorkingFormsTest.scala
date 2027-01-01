package halotukozak.made

trait WorkingLeft:
  def left: Int

trait WorkingRight:
  def right: Int

class WorkingMeters(val value: Int) extends AnyVal

trait WorkingTypes:
  def both(value: WorkingLeft & WorkingRight): Int
  def either(flag: Boolean): String | Int
  def nothingness(value: Null, unit: Unit): List[?]
  def combine(f: (Int, String) => Int): Int => Int
  def contextual: Ordering[Int] ?=> Int
  def arrays(values: Array[Int]): Array[Int]
  def named(pair: (a: Int, b: Int)): Int
  def meters(value: WorkingMeters): WorkingMeters
  var distance: WorkingMeters

trait WorkingDefaults:
  def sum(a: Int = 1, b: Int = 2)(c: Int = a + b): Int

trait WorkingHigherKinded[F[_]]:
  def wrap(value: Int): F[Int]

trait WorkingTop:
  def f: Int

trait WorkingFirst extends WorkingTop:
  override def f: Int = 1

trait WorkingSecond extends WorkingTop:
  override def f: Int = 2

trait WorkingDiamond extends WorkingFirst, WorkingSecond

trait WorkingUnreferenced:
  case class Request(a: Int)
  def f: Int

trait WorkingNestedObject:
  object Nested
  def f: Int

trait WorkingEvaluation:
  val eager: Int
  lazy val deferred: Int
  def each: Int

class WorkingParent:
  def f: Int = 1

class WorkingChild extends WorkingParent:
  override def f: Int = super.f + 1

class DoneWorkingFormsTest extends munit.FunSuite:

  test("parameter and result types are passed through"):
    val service = (
      (args: (value: WorkingLeft & WorkingRight)) => args.value.left + args.value.right,
      (args: (flag: Boolean)) => if args.flag then "yes" else 0: String | Int,
      (args: (value: Null, unit: Unit)) => List(args.value, args.unit): List[?],
      (args: (f: (Int, String) => Int)) => (x: Int) => args.f(x, "ab"),
      () => (ordering: Ordering[Int]) ?=> ordering.max(1, 2),
      (args: (values: Array[Int])) => args.values.map(_ * 2),
      (args: (pair: (a: Int, b: Int))) => args.pair.a - args.pair.b,
      (args: (value: WorkingMeters)) => new WorkingMeters(args.value.value + 1), {
        var stored = new WorkingMeters(0)
        (get = () => stored, set = (value: WorkingMeters) => stored = value)
      },
    ).materializeTo[WorkingTypes]
    val sides = new WorkingLeft with WorkingRight:
      def left = 1
      def right = 2

    service.distance = new WorkingMeters(5)

    assertEquals(service.both(sides), 3)
    assertEquals[Any, Any](service.either(true), "yes")
    assertEquals(service.nothingness(null, ()).size, 2)
    assertEquals(service.combine((x, s) => x + s.length)(1), 3)
    assertEquals(service.contextual, 2)
    assertEquals(service.arrays(Array(1, 2)).toList, List(2, 4))
    assertEquals(service.named((a = 3, b = 1)), 2)
    assertEquals(service.meters(new WorkingMeters(1)).value, 2)
    assertEquals(service.distance.value, 5)

  test("a default argument may refer to a parameter of an earlier clause"):
    val service = Tuple1((args: (a: Int, b: Int, c: Int)) => args.a * 100 + args.b * 10 + args.c)
      .materializeTo[WorkingDefaults]

    assertEquals(service.sum()(), 123)
    assertEquals(service.sum(b = 5)(), 156)

  test("a higher-kinded trait can be materialized"):
    val service = Tuple1((args: (value: Int)) => Option(args.value)).materializeTo[WorkingHigherKinded[Option]]

    assertEquals(service.wrap(1), Some(1))

  test("a member inherited through a diamond is one operation"):
    val service = Tuple1(() => 3).materializeTo[WorkingDiamond]

    assertEquals(service.f, 3)

  test("nested types that no operation refers to need no handler"):
    val service = Tuple1(() => 1).materializeTo[WorkingUnreferenced]

    assertEquals(service.f, 1)

  // an `object` is a member of the type, but there is nothing to implement
  test("a nested object needs no handler".fail):
    val errors = compileErrors("Tuple1(() => 1).materializeTo[WorkingNestedObject]")

    assert(errors.isEmpty, errors)

  test("handlers of a val run on creation, of a lazy val on first access, of a def on every call"):
    var events = List.empty[String]
    def record(event: String): Int = {
      events :+= event
      events.size
    }
    val service = (() => record("eager"), () => record("deferred"), () => record("each"))
      .materializeTo[WorkingEvaluation]
    assertEquals(events, List("eager"))

    val values = List(service.deferred, service.deferred, service.each, service.each, service.eager)

    assertEquals(values, List(2, 2, 3, 4, 1))

  test("an operation dispatches virtually to an override that calls super"):
    val op *: EmptyTuple = Done.derived[WorkingParent].operations

    assertEquals(op.apply(new WorkingChild), 2)
