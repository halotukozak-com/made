//> using target.platform jvm

package halotukozak.made

import language.experimental.captureChecking
import language.experimental.separationChecking

import dotty.tools.dotc.reporting.Diagnostic
import halotukozak.made.util.SnippetCompiler

/**
 * Forms `Done` does not handle yet. Each test states the wanted behaviour and is marked `.fail`, so it starts failing
 * as soon as the gap is closed: remove the marker then. The snippets are compiled at run time, as some of these crash
 * the compiler.
 */
class DoneKnownGapsTest extends munit.FunSuite:

  private def snippet(definitions: String, code: String): String =
    s"""import halotukozak.made.*
       |$definitions
       |object Snippet:
       |  def test(): Unit =
       |    $code
       |""".stripMargin

  private def assertClean(diags: List[Diagnostic]): Unit =
    assert(diags.isEmpty, diags.map(_.message).mkString("\n"))

  private def assertCompiles(definitions: String, code: String)(using munit.Location): Unit =
    assertClean(SnippetCompiler.compile(snippet(definitions, code)))

  private def assertRefused(definitions: String, code: String)(using munit.Location): Unit =
    val messages = SnippetCompiler.compile(snippet(definitions, code)).map(_.message)
    assert(messages.exists(_.startsWith("Cannot derive Done")), messages.mkString("\n"))

  test("operations of a separately compiled type are in declaration order".fail):
    assertClean(
      SnippetCompiler.compileAgainst(
        """trait Service:
          |  def a: Int
          |  def b(x: Int): String
          |  val c: Boolean
          |  def d(x: Int): Char
          |  def e: Long
          |""".stripMargin,
        snippet(
          "",
          """(() => 1, (args: (x: Int)) => "b", () => true, (args: (x: Int)) => 'd', () => 1L).materializeTo[Service]: Unit""",
        ),
      ),
    )

  test("a method with a default parameter value can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  def f(a: Int = 1): Int""".stripMargin,
      "Tuple1((args: (a: Int)) => args.a).materializeTo[Service]: Unit",
    )

  test("an abstract var can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  var x: Int""".stripMargin,
      "(() => 1, (args: (`x$1`: Int)) => ()).materializeTo[Service]: Unit",
    )

  test("a method returning Nothing can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  def f(a: Int): Nothing""".stripMargin,
      """Tuple1((args: (a: Int)) => sys.error("no"): Nothing).materializeTo[Service]: Unit""",
    )

  test("a method with type parameters returning Nothing can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  def f[A](a: A): Nothing""".stripMargin,
      """Tuple1([A] => (args: (a: A)) => sys.error("no"): Nothing).materializeTo[Service]: Unit""",
    )

  test("a final method needs no handler".fail):
    assertCompiles(
      """trait Service:
        |  def a: Int
        |  final def b: Int = 1""".stripMargin,
      "Tuple1(() => 2).materializeTo[Service]: Unit",
    )

  test("a concrete given needs no handler".fail):
    assertCompiles(
      """trait Service:
        |  def a: Int
        |  given ord: Ordering[Int] = Ordering.Int""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("an extension method can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  extension (s: String) def shout: String""".stripMargin,
      "Tuple1((args: (s: String)) => args.s.toUpperCase.nn).materializeTo[Service]: Unit",
    )

  test("a type with an abstract type member can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  type Out
        |  def f(a: Int): Out""".stripMargin,
      "Tuple1((args: (a: Int)) => ???).materializeTo[Service]: Unit",
    )

  test("a method returning this.type can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  def f: this.type""".stripMargin,
      "Tuple1(() => ???).materializeTo[Service]: Unit",
    )

  test("a trait with a self type can be materialized".fail):
    assertCompiles(
      """trait Service:
        |  this: Serializable =>
        |  def f: Int""".stripMargin,
      "Tuple1(() => 1).materializeTo[Service]: Unit",
    )

  test("a method with more than 22 parameters can be materialized".fail):
    val params = (1 to 23).map(i => s"a$i: Int").mkString(", ")
    assertCompiles(
      s"""trait Service:
         |  def f($params): Int""".stripMargin,
      s"Tuple1((args: ($params)) => args.a23).materializeTo[Service]: Unit",
    )

  test("a dependent result type of a method without type parameters is refused with a reason".fail):
    assertRefused(
      """trait Service:
        |  def f(a: AnyRef): a.type""".stripMargin,
      "Done.derived[Service]: Unit",
    )

  test("an AnyKind type parameter is refused with a reason".fail):
    assertRefused(
      """trait Service:
        |  def f[A <: AnyKind]: Int""".stripMargin,
      "Done.derived[Service]: Unit",
    )

  // a limitation of the compiler rather than of `Done`
  test("a polymorphic handler can call a polymorphic function it takes".fail):
    assertCompiles(
      """trait Service:
        |  def f[A](g: [B] => B => B, a: A): A""".stripMargin,
      "Tuple1([A] => (args: (g: [B] => B => B, a: A)) => args.g(args.a)).materializeTo[Service]: Unit",
    )

  test("matching all operations of a type with interleaved clauses is exhaustive".fail):
    assertClean(
      SnippetCompiler.compile(
        snippet(
          """trait Service:
            |  def pair(a: Int)[B](b: B): (Int, B)
            |  def three[A](a: A)[B <: CharSequence](b: B)(c: A)[C](d: C): String
            |  def late()[B]: List[B]""".stripMargin,
          """Done.derived[Service].operations match
            |      case pair *: three *: late *: EmptyTuple => ()""".stripMargin,
        ),
      ),
    )
