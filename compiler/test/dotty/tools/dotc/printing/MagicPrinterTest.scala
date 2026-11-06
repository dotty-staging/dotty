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
    val errors = reporter.removeBufferedMessages(using parseCtx).filter(_.isInstanceOf[reporting.Diagnostic.Error])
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

  @Test def posMagic: Unit =
    val files = Directory("tests/pos-magic").files.filter(_.name.endsWith(".mc")).toList
    assertTrue("no test files found", files.nonEmpty)
    for file <- files do roundTrip(PlainFile(file))
