//> using target.platform jvm

package halotukozak.made

import halotukozak.made.util.SnippetCompiler

/**
 * Modifiers, capture checking and dependent types `Done` does not handle yet. Each test states the wanted behaviour and
 * is marked `.fail`: remove the marker once the gap is closed. The snippets are compiled at run time, as some of these
 * crash the compiler.
 */
class DoneModifierGapsTest extends munit.FunSuite:

  private def compile(definitions: String, code: String, captureChecking: Boolean): List[String] = {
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
           |    $code
           |""".stripMargin,
      )
      .map(_.message)
  }

  private def assertCompiles(definitions: String, code: String, captureChecking: Boolean = false)(using munit.Location)
    : Unit =
    val messages = compile(definitions, code, captureChecking)
    assert(messages.isEmpty, messages.mkString("\n"))

  private def assertRefused(definitions: String)(using munit.Location): Unit =
    val messages = compile(definitions, "Done.derived[Service]: Unit", captureChecking = false)
    assert(messages.exists(_.startsWith("Cannot derive Done")), messages.mkString("\n"))

  test("a varargs clause followed by another clause can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  def f(as: Int*)(b: Int): Int""".stripMargin,
      "Tuple1((args: (as: Seq[Int], b: Int)) => args.b).materializeTo[Service]: Unit",
    )

  test("a varargs clause followed by a using clause can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  def f(as: Int*)(using o: Ordering[Int]): Int""".stripMargin,
      "Tuple1((args: (as: Seq[Int], o: Ordering[Int])) => 1).materializeTo[Service]: Unit",
    )

  test("a method with a target name can be materialized".fail):
    assertCompiles(
      """import scala.annotation.targetName
        |trait Service:
        |  @targetName("plus") def +(a: Int): Int""".stripMargin,
      "Tuple1((args: (a: Int)) => args.a).materializeTo[Service]: Unit",
    )

  test("an impure function parameter can be materialized under capture checking".fail):
    assertCompiles(
      """trait Service:
        |  def f(g: Int => Int): Int""".stripMargin,
      "Tuple1((args: (g: Int => Int)) => args.g(1)).materializeTo[Service]: Unit",
      captureChecking = true,
    )

  test("a capability parameter can be materialized under capture checking".fail):
    assertCompiles(
      """class Resource extends caps.SharedCapability
        |trait Service:
        |  def f(r: Resource): Unit""".stripMargin,
      "Tuple1((args: (r: Resource)) => ()).materializeTo[Service]: Unit",
      captureChecking = true,
    )

  test("a consume parameter can be materialized".fail):
    assertCompiles(
      """class Resource extends caps.ExclusiveCapability
        |trait Service:
        |  def f(consume r: Resource^): Unit""".stripMargin,
      "Tuple1((args: (r: Resource^)) => ()).materializeTo[Service]: Unit",
      captureChecking = true,
    )

  test("a consume method can be materialized".fail):
    assertCompiles(
      """trait Service extends caps.ExclusiveCapability, caps.Stateful:
        |  consume def f(): Unit""".stripMargin,
      "Tuple1(() => ()).materializeTo[Service]: Unit",
      captureChecking = true,
    )

  test("an update method can be materialized".fail):
    assertCompiles(
      """trait Service extends caps.ExclusiveCapability, caps.Stateful:
        |  update def f(): Unit""".stripMargin,
      "Tuple1(() => ()).materializeTo[Service]: Unit",
      captureChecking = true,
    )

  test("an abstract inline method is refused with a reason".fail):
    assertRefused(
      """trait Service:
        |  inline def f(a: Int): Int""".stripMargin,
    )

  test("a parameter typed by the singleton type of another is refused with a reason".fail):
    assertRefused(
      """trait Service:
        |  def f(a: String)(b: a.type): Int""".stripMargin,
    )

  test("a path-dependent result type is refused with a reason".fail):
    assertRefused(
      """trait Key:
        |  type Value
        |trait Service:
        |  def f(k: Key): k.Value""".stripMargin,
    )

  test("a path-dependent parameter type is refused with a reason".fail):
    assertRefused(
      """trait Key:
        |  type Value
        |trait Service:
        |  def f(k: Key)(v: k.Value): Unit""".stripMargin,
    )

  test("a using clause depending on a parameter is refused with a reason".fail):
    assertRefused(
      """trait Show[A]
        |trait Service:
        |  def f(a: String)(using Show[a.type]): Int""".stripMargin,
    )
