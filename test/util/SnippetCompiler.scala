//> using target.platform jvm

package halotukozak.made.util

import language.experimental.captureChecking
import language.experimental.separationChecking

import dotty.tools.dotc.Driver
import dotty.tools.dotc.reporting.{Diagnostic, StoreReporter}

import java.nio.file.{Files, Path}
import scala.util.Using

/**
 * Compiles ad-hoc Scala snippets in-process via `dotty.tools.dotc.Driver` and exposes the raw
 * `Diagnostic` list, including warnings (`scala.compiletime.testing.typeCheckErrors` filters
 * those out even under `-Werror`).
 *
 * Use to assert macro `report.warning` / `report.info` output.
 */
object SnippetCompiler:

  /**
   * Compile `code` as a single source file against the current JVM classpath.
   *
   * @param code     full Scala source contents (no implicit imports)
   * @param options  extra scalac options (e.g. `-Werror`); classpath and outdir are added
   *                 automatically
   */
  def compile(code: String, options: Seq[String] = Nil): List[Diagnostic] =
    withOutDir(outDir => run(code, options, outDir, classpath = Nil))

  /**
   * Like [[compile]], but `code` sees `library` only as compiled classes, the way it sees a dependency: without the
   * source, and so without the trees of its definitions.
   */
  def compileAgainst(library: String, code: String): List[Diagnostic] =
    withOutDir: libraryDir =>
      val diags = run(library, Nil, libraryDir, classpath = Nil)
      if diags.nonEmpty then diags
      else withOutDir(outDir => run(code, Nil, outDir, classpath = List(libraryDir.toString)))

  private def withOutDir[A](use: Path => A): A =
    val outDir = Files.createTempDirectory("made-snippet-out-")
    try use(outDir)
    finally deleteRecursively(outDir)

  private def run(code: String, options: Seq[String], outDir: Path, classpath: List[String]): List[Diagnostic] = {
    val src = Files.createTempFile("made-snippet-", ".scala")
    val fullClasspath = (sys.props.getOrElse("java.class.path", "").nn :: classpath)
      .mkString(java.io.File.pathSeparator.nn)

    object reporter extends StoreReporter(null, fromTyperState = false):
      def diagnostics: List[Diagnostic] = if infos == null then Nil else infos.nn.toList

    try
      Files.writeString(src, code)
      new Driver().process(
        caps.freeze(options.concat(Seq("-classpath", fullClasspath, "-d", outDir.toString, src.toString)).toArray),
        reporter,
        null,
      ): Unit
      reporter.diagnostics
    finally Files.deleteIfExists(src): Unit
  }

  private def deleteRecursively(p: Path): Unit =
    if Files.exists(p) then
      Using.resource(Files.walk(p)): stream =>
        stream.sorted(java.util.Comparator.reverseOrder).nn.forEach(path => Files.deleteIfExists(path): Unit)

  extension (diags: List[Diagnostic])
    /** True iff any diagnostic's message contains `substring`. */
    def containsMessage(substring: String): Boolean =
      diags.iterator.filter(_ != null).map(_.message).exists(_.contains(substring))
