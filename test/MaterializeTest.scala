package halotukozak.made

import language.experimental.captureChecking
import language.experimental.separationChecking

trait Calc:
  def add(a: Int, b: Int): Int
  def name: String
  def ping(): Boolean

trait Props:
  def magic: Int
  def message: String

trait Constants:
  val id: Int
  lazy val eager: Int = 0

class MaterializeTest extends munit.FunSuite:

  // --- negative: compile-time evidence checks ---

  test("too few handlers is rejected at compile time"):
    val err = scala.compiletime.testing.typeCheckErrors(
      """
        val handlers = (() => "calc", () => true)
        handlers.materializeTo[Calc]
      """,
    )
    assert(err.nonEmpty)

  test("too many handlers is rejected at compile time"):
    val err = scala.compiletime.testing.typeCheckErrors(
      """
        val handlers = ((args: (a: Int, b: Int)) => args.a + args.b, () => "calc", () => true, () => "extra")
        handlers.materializeTo[Calc]
      """,
    )
    assert(err.nonEmpty)

  test("wrong return type in handler is rejected at compile time"):
    val err = scala.compiletime.testing.typeCheckErrors(
      """
        val handlers = ((args: (a: Int, b: Int)) => "wrong", () => "calc", () => true)
        handlers.materializeTo[Calc]
      """,
    )
    assert(err.nonEmpty)

  test("wrong arg type in handler is rejected at compile time"):
    val err = scala.compiletime.testing.typeCheckErrors(
      """
        val handlers = ((args: (a: String, b: Int)) => 0, () => "calc", () => true)
        handlers.materializeTo[Calc]
      """,
    )
    assert(err.nonEmpty)

  test("using () handler for parametric method is rejected at compile time"):
    val err = scala.compiletime.testing.typeCheckErrors(
      """
        val handlers = (() => 0, () => "calc", () => true)
        handlers.materializeTo[Calc]
      """,
    )
    assert(err.nonEmpty)

  test("materialize synthesizes a working instance from a tuple of per-op handlers"):
    val handlers = (
      (args: (a: Int, b: Int)) => args.a + args.b,
      () => "calc",
      () => true,
    )
    val c: Calc = handlers.materializeTo[Calc]
    assertEquals(c.add(2, 3), 5)
    assertEquals(c.name, "calc")
    assertEquals(c.ping(), true)

  test("materialize supports def-only traits"):
    val handlers = (
      () => 42,
      () => "hello",
    )
    val v: Props = handlers.materializeTo[Props]
    assertEquals(v.magic, 42)
    assertEquals(v.message, "hello")

  test("materialize handlers are called on every invocation, not cached"):
    var count = 0
    val handlers = (
      () =>
        count += 1
        count
      ,
      () => "x",
    )
    val v: Props = handlers.materializeTo[Props]
    assertEquals(v.magic, 1)
    assertEquals(v.magic, 2)
    assertEquals(v.magic, 3)

  test("materialize calls the handler of a val once, when the instance is created"):
    var count = 0
    val handlers = (
      () =>
        count += 1
        count
      ,
      () => 7,
    )
    val v: Constants = handlers.materializeTo[Constants]
    assertEquals(count, 1)
    assertEquals(v.id, 1)
    assertEquals(v.id, 1)
    assertEquals(v.eager, 7)

  test("materialize supports multi-param-list methods"):
    val handler = (args: (left: String, right: Int)) => args.left + args.right.toString
    val svc: MultiListService = (handler *: EmptyTuple).materializeTo[MultiListService]
    assertEquals(svc.combine("x")(3), "x3")

  test("materialize supports Unit-returning side-effectful methods"):
    val log = collection.mutable.ArrayBuffer.empty[String]
    val handlers = (
      (args: (msg: String)) => log.append(args.msg),
      () => log.append("tick"),
    )
    val u = handlers.materializeTo[UnitReturning]
    u.log("hello")
    u.tick
    assertEquals(log.toList, List("hello", "tick"))

  test("materialize supports generic types"):
    val handler = (args: (raw: String)) => args.raw.toInt
    val conv: Converter[Int] = (handler *: EmptyTuple).materializeTo[Converter[Int]]
    assertEquals(conv.convert("42"), 42)

  trait Base:
    def fromBase: String

  trait Extended extends Base:
    def own: Int

  test("materialize includes inherited methods in source order"):
    val handlers = (
      () => "from-base",
      () => 99,
    )
    val v: Extended = handlers.materializeTo[Extended]
    assertEquals(v.fromBase, "from-base")
    assertEquals(v.own, 99)
