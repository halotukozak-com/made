//> using target.platform jvm

package halotukozak.made

import halotukozak.made.util.SnippetCompiler

class DoneSeparateCompilationTest extends munit.FunSuite:

  test("operations of a separately compiled type are in declaration order, parents first"):
    val diags = SnippetCompiler.compileAgainst(
      """trait First:
        |  def z: Int
        |  def y(x: Int): String
        |trait Second:
        |  val x: Boolean
        |trait Service extends First, Second:
        |  def b(x: Int): Char
        |  def a: Long
        |""".stripMargin,
      """import halotukozak.made.*
        |@main def run(): Unit =
        |  (
        |    () => 1,
        |    (args: (x: Int)) => "y",
        |    () => true,
        |    (args: (x: Int)) => 'b',
        |    () => 1L,
        |  ).materializeTo[Service]: Unit
        |""".stripMargin,
    )
    assert(diags.isEmpty, diags.map(_.message).mkString("\n"))

  test("a var of a separately compiled type is one operation"):
    val diags = SnippetCompiler.compileAgainst(
      """trait Service:
        |  var x: Int
        |""".stripMargin,
      """import halotukozak.made.*
        |@main def run(): Unit =
        |  Tuple1((get = () => 1, set = (value: Int) => ())).materializeTo[Service]: Unit
        |""".stripMargin,
    )
    assert(diags.isEmpty, diags.map(_.message).mkString("\n"))
