package dotty.tools
package dotc
package printing

import org.junit.Test
import org.junit.Assert.*

import scala.io.Codec
import core.Contexts.*
import ast.untpd
import util.SourceFile
import reporting.StoreReporter
import io.{Directory, PlainDirectory, PlainFile}

/** Round-trip tests for `MagicPrinter`. For every Magic source in `tests/pos-magic`,
 *  the printed trees must parse again without errors, the result must print the
 *  same, and the reparsed trees must be the same as the original ones.
 */
class MagicPrinterTest extends DottyTest:

  private def parse(source: SourceFile)(using Context): untpd.Tree =
    val reporter = StoreReporter(null)
    val parseCtx = ctx.fresh.setReporter(reporter).setCompilationUnit(CompilationUnit(source))
    val tree = magic.Parsers.Parser(source)(using parseCtx).parse()
    val errors = reporter.removeBufferedMessages.filter(_.isInstanceOf[reporting.Diagnostic.Error])
    assertTrue(
      s"errors when parsing ${source.name}:\n${errors.map(_.message).mkString("\n")}\n${source.textContent()}",
      errors.isEmpty)
    tree

  private def plain(tree: untpd.Tree)(using Context): String =
    tree.show(using ctx.fresh.setSetting(ctx.settings.YplainPrinter, true))

  private def roundTrip(file: PlainFile): Unit =
    val source = SourceFile(file, PlainDirectory(Directory(".")), Codec.UTF8)
    val tree = parse(source)
    if !tree.isEmpty then // an empty source has nothing to print
      val printed = tree.show
      val reparsed = parse(SourceFile.virtual(file.name, printed))
      assertEquals(s"printing ${file.name} is not idempotent", printed, reparsed.show)
      assertEquals(s"reparsed trees of ${file.name} differ", plain(tree), plain(reparsed))

  /** The Scala source `file` translated to Magic */
  private def scalaToMagic(file: PlainFile)(using Context): String =
    val source = SourceFile(file, PlainDirectory(Directory(".")), Codec.UTF8)
    inContext(ctx.fresh.setCompilationUnit(CompilationUnit(source))):
      val parser = parsing.Parsers.Parser(source)
      val tree = parser.parse()
      val scalaPrinter = RefinedPrinter(ctx.fresh.setSetting(ctx.settings.color, "never"))
      MagicPrinter(scalaPrinter, fromScala = true, parser.in.comments).toText(tree).mkString() + "\n"

  /** For every Scala source in `tests/scala-to-magic`, the translation to Magic must
   *  be the same as the contents of the `.mc` file of the same name. Translations
   *  without untranslatable parts in `{{<...>}}` must parse as Magic without errors.
   *  If a translation differs, it is written to a `.mc.out` file.
   */
  @Test def scalaToMagic: Unit =
    val files = Directory("tests/scala-to-magic").files.filter(_.name.endsWith(".scala")).toList
    assertTrue("no test files found", files.nonEmpty)
    for file <- files do
      val printed = scalaToMagic(PlainFile(file))
      val checkPath = file.path.stripSuffix(".scala") + ".mc"
      val checkFile = java.io.File(checkPath)
      val expected = if checkFile.exists then scala.io.Source.fromFile(checkFile).mkString else ""
      if printed != expected then
        java.nio.file.Files.writeString(java.nio.file.Paths.get(checkPath + ".out"), printed)
      assertEquals(s"translation of ${file.name} differs from $checkPath", expected, printed)
      if !file.name.startsWith("untranslatable") then // `{{` can occur in strings
        parse(SourceFile.virtual(file.name.stripSuffix(".scala") + ".mc", printed))

  @Test def posMagic: Unit =
    val files = Directory("tests/pos-magic").files.filter(_.name.endsWith(".mc")).toList
    assertTrue("no test files found", files.nonEmpty)
    for file <- files do roundTrip(PlainFile(file))
