//> using target.platform jvm

package halotukozak.made

import halotukozak.made.util.SnippetCompiler

/**
 * Further forms `Done` does not handle yet. Each test states the wanted behaviour and is marked `.fail`: remove the
 * marker once the gap is closed. The snippets are compiled at run time, as some of these crash the compiler.
 */
class DoneUncoveredGapsTest extends munit.FunSuite:

  private def compile(definitions: String, code: String, captureChecking: Boolean, options: Seq[String]): List[String] = {
    val imports =
      if captureChecking then """import language.experimental.captureChecking
                                |import language.experimental.separationChecking
                                |""".stripMargin
      else ""

    SnippetCompiler
      .compile(
        s"""${imports}import halotukozak.made.*
           |$definitions
           |object Snippet:
           |  def test(): Unit =
           |${code.linesIterator.map("    " + _).mkString("\n")}
           |""".stripMargin,
        options,
      )
      .map(_.message)
  }

  private def assertCompiles(
    definitions: String,
    code: String,
    captureChecking: Boolean = false,
    options: Seq[String] = Nil,
  )(using munit.Location,
  ): Unit =
    val messages = compile(definitions, code, captureChecking, options)
    assert(messages.isEmpty, messages.mkString("\n"))

  private def assertRefused(definitions: String, code: String, options: Seq[String] = Nil)(using munit.Location): Unit =
    val messages = compile(definitions, code, captureChecking = false, options)
    assert(
      messages.exists(m => m.startsWith("Cannot derive Done") || m.startsWith("Cannot materialize")),
      messages.mkString("\n"),
    )

  test("a result of Any can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  def f(a: Int): Any""".stripMargin,
      "Tuple1((args: (a: Int)) => args.a: Any).materializeTo[Service]: Unit",
    )

  test("a result of AnyVal can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  def f(a: Int): AnyVal""".stripMargin,
      "Tuple1((args: (a: Int)) => args.a: AnyVal).materializeTo[Service]: Unit",
    )

  test("a result of a union with Unit can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  def f(a: Int): Int | Unit""".stripMargin,
      "Tuple1((args: (a: Int)) => args.a: Int | Unit).materializeTo[Service]: Unit",
    )

  test("a result typed by a type parameter can be materialized".fail):
    assertCompiles(
      """trait Service[A]:
        |  def f: A""".stripMargin,
      "def of[A](a: A): Service[A] = Tuple1(() => a).materializeTo[Service[A]]",
    )

  test("a Unit var can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  var x: Unit""".stripMargin,
      "Tuple1((get = () => (), set = (a: Unit) => ())).materializeTo[Service]: Unit",
    )

  test("a val of a literal type can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  val x: 1""".stripMargin,
      "Tuple1((() => 1): () => 1).materializeTo[Service]: Unit",
    )

  test("a var of a literal type can be derived".fail):
    assertCompiles(
      """trait Service:
        |  var x: 1""".stripMargin,
      "Done.derived[Service]: Unit",
    )

  test("a parameter typed by a nested class can be derived".fail):
    assertCompiles(
      """trait Service:
        |  class In
        |  def f(a: In): Int""".stripMargin,
      "Done.derived[Service]: Unit",
    )

  test("a result typed by a nested class can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  class In
        |  def f: In""".stripMargin,
      "Tuple1(() => ???).materializeTo[Service]: Unit",
    )

  test("a by-name repeated parameter of a generic method can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  def f[A](as: => A*): Int""".stripMargin,
      "Tuple1([A] => (args: (as: ByName[Seq[A]])) => args.as().size).materializeTo[Service]: Unit",
    )

  test("apply takes a thunk for a by-name repeated parameter".fail):
    assertCompiles(
      """class Service:
        |  def f(as: => Int*): Int = as.sum""".stripMargin,
      """Done.derived[Service].operations match
        |  case op *: EmptyTuple => op.apply(new Service, () => Seq(1, 2)): Unit""".stripMargin,
    )

  test("apply takes a Seq for a repeated parameter".fail):
    assertCompiles(
      """class Service:
        |  def f(as: Int*): Int = as.sum""".stripMargin,
      """Done.derived[Service].operations match
        |  case op *: EmptyTuple => op.apply(new Service, Tuple1(Seq(1, 2))): Unit""".stripMargin,
    )

  test("apply takes a tuple for a single Any parameter".fail):
    assertCompiles(
      """class Service:
        |  def f(a: Any): Any = a""".stripMargin,
      """Done.derived[Service].operations match
        |  case op *: EmptyTuple => op.apply(new Service, Tuple1(5)): Unit""".stripMargin,
    )

  test("a var can be materialized under capture checking".fail):
    assertCompiles(
      """import language.experimental.captureChecking
        |trait Service:
        |  var x: Int""".stripMargin,
      """val v: Var[Int] = (get = () => 1, set = (i: Int) => ())
        |Tuple1(v).materializeTo[Service]: Unit""".stripMargin,
    )

  test("a by-name parameter can be materialized under capture checking".fail):
    assertCompiles(
      """trait Service:
        |  def f(g: => Int): Int""".stripMargin,
      "Tuple1((args: (g: ByName[Int])) => 1).materializeTo[Service]: Unit",
      captureChecking = true,
    )

  test("apply takes a tuple of arguments under capture checking".fail):
    assertCompiles(
      """class Service:
        |  def f(a: Int): Int = a""".stripMargin,
      """Done.derived[Service].operations match
        |  case op *: EmptyTuple => op.apply(new Service, Tuple1(3)): Unit""".stripMargin,
      captureChecking = true,
    )

  test("a wildcard-applied generic trait is refused with a reason".fail):
    assertRefused(
      """trait Service[A]:
        |  def f(a: A): A""".stripMargin,
      "Done.derived[Service[?]]: Unit",
    )

  test("an erased parameter is refused with a reason".fail):
    assertRefused(
      """import language.experimental.erasedDefinitions
        |trait Service:
        |  def f(a: Int)(using erased b: DummyImplicit): Int""".stripMargin,
      "Done.derived[Service]: Unit",
      options = Seq("-experimental"),
    )

  test("a trait with parameters is refused with a reason".fail):
    assertRefused(
      """trait Service(x: Int):
        |  def f: Int""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("a trait extending a parameterized trait is refused with a reason".fail):
    assertRefused(
      """trait Parent(x: Int)
        |trait Service extends Parent:
        |  def f: Int""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("a trait extending a class can be materialized".fail):
    assertCompiles(
      """class Base
        |trait Service extends Base:
        |  def f: Int""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("an applied alias of a generic trait can be materialized".fail):
    assertCompiles(
      """trait Base[X]:
        |  def f: X
        |type Service = Base[Int]""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("an alias of a class with constructor parameters is refused with a reason".fail):
    assertRefused(
      """abstract class Base(x: Int):
        |  def f: Int
        |type Service = Base""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("derivation through a type alias keeps the name annotation".fail):
    assertCompiles(
      """import halotukozak.made.annotation.name
        |@name("custom") trait Base:
        |  def f: Int
        |type Service = Base""".stripMargin,
      """val done = Done.derived[Service]
        |summon[done.Label =:= "custom"]: Unit""".stripMargin,
    )

  test("an intersection target is refused with a reason".fail):
    assertRefused(
      """trait A:
        |  def a: Int
        |trait B:
        |  def b: Int""".stripMargin,
      "EmptyTuple.materializeTo[A & B]: Unit",
    )

  test("a union target is refused with a reason".fail):
    assertRefused(
      """trait A:
        |  def a: Int
        |trait B:
        |  def b: Int""".stripMargin,
      "EmptyTuple.materializeTo[A | B]: Unit",
    )

  test("a type parameter target is refused with a reason".fail):
    assertRefused(
      "",
      "def make[T]: T = EmptyTuple.materializeTo[T]",
    )

  test("a refinement target is refused with a reason".fail):
    assertRefused(
      """trait A:
        |  def a: Object""".stripMargin,
      "Tuple1(() => new Object).materializeTo[A { def a: String }]: Unit",
    )

  test("a sealed trait is refused with a reason".fail):
    assertRefused(
      """sealed trait Service:
        |  def f: Int""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("a trait extending Product is refused with a reason".fail):
    assertRefused(
      """trait Service extends Product:
        |  def f: Int""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("a trait extending Equals is refused with a reason".fail):
    assertRefused(
      """trait Service extends Equals:
        |  def f: Int""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("a trait extending reflect.Enum is refused with a reason".fail):
    assertRefused(
      """trait Service extends scala.reflect.Enum:
        |  def f: Int""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("deriving a tuple type is refused with a reason".fail):
    assertRefused(
      "",
      "Done.derived[(Int, String)]: Unit",
    )

  test("an opaque target seen from outside is refused with a reason".fail):
    assertRefused(
      """object O:
        |  trait Base:
        |    def f: Int
        |  opaque type Service = Base""".stripMargin,
      "Done.derived[O.Service]: Unit",
    )

  test("an abstract override method can be materialized or is refused with a reason".fail):
    assertRefused(
      """trait Parent:
        |  def f: Int
        |trait Service extends Parent:
        |  abstract override def f: Int = super.f + 1""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("a concrete var needs no handler".fail):
    assertCompiles(
      """trait Service:
        |  var x: Int = 0
        |  def f: Int""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("members inherited from Exception need no handler".fail):
    assertCompiles(
      """abstract class Service extends Exception:
        |  def code: Int""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("a concrete inline match does not break materialization".fail):
    assertCompiles(
      """trait Service:
        |  def g: Int
        |  inline def f[A](a: A): Int = inline a match
        |    case _: Int => 1
        |    case _: String => 2""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("a deprecated member causes no warning".fail):
    assertCompiles(
      """trait Service:
        |  @deprecated("old", "1") def f: Int""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
      options = Seq("-deprecation"),
    )

  test("a compileTimeOnly member does not break derivation".fail):
    assertCompiles(
      """trait Service:
        |  def a: Int = 1
        |  @scala.annotation.compileTimeOnly("nope") def c: Int = 2""".stripMargin,
      "Done.derived[Service]: Unit",
    )

  test("a member named like a default accessor is not dropped".fail):
    assertCompiles(
      """trait Service:
        |  def `a$default$2`: Int""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("a concrete method with a target name does not block materialization".fail):
    assertCompiles(
      """trait Service:
        |  @scala.annotation.targetName("pp") def f: Int = 1
        |  def g: Int""".stripMargin,
      "(() => 1, () => 2).materializeTo[Service]: Unit",
    )

  test("bind works for an array of a primitive type".fail):
    class Service:
      def first[A](a: Array[A]): A = a(0)

    Done.derived[Service].operations match
      case first *: EmptyTuple => assertEquals(first.bind(new Service)[Int]((a = Array(9))), 9)

  test("a class with a private constructor from a library is refused with a reason".fail):
    val diagnostics = SnippetCompiler.compileAgainst(
      """abstract class Service private ():
        |  def f: Int""".stripMargin,
      """import halotukozak.made.*
        |object Snippet:
        |  def test(): Unit =
        |    Tuple1(() => 1).materializeTo[Service]: Unit""".stripMargin,
    )
    val messages = diagnostics.map(_.message)
    assert(messages.exists(_.startsWith("Cannot materialize")), messages.mkString("\n"))
