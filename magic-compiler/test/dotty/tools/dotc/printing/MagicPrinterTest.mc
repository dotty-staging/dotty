# package dotty.tools
# package dotc
# package printing
from .org.junit import Test
from .org.junit.Assert import *
from scala.io import Codec
from .core.Contexts import *
from .ast import untpd
from .util import SourceFile
from .reporting import StoreReporter
from .io import Directory, PlainDirectory, PlainFile

class MagicPrinterTest extends DottyTest:
    """ Round-trip tests for `MagicPrinter`. For every Magic source in `tests/pos-magic`,
        the printed trees must parse again without errors, the result must print the
        same, and the reparsed trees must be the same as the original ones.
    """
    private def parse(source: SourceFile)(using Context): untpd.Tree =
        reporter = StoreReporter(None)
        parseCtx = ctx.fresh.setReporter(reporter).setCompilationUnit(CompilationUnit(source))
        tree = magic.Parsers.Parser(source)(using parseCtx).parse()
        errors = reporter.removeBufferedMessages.filter(_.isInstanceOf[reporting.Diagnostic.Error])
        assertTrue(
            s"errors when parsing {source.name}:\n{errors.map(_.message).mkString("\n")}\n{source.textContent()}",
            errors.isEmpty
        )
        tree

    private def plain(tree: untpd.Tree)(using Context): String =
        tree.show(using ctx.fresh.setSetting(ctx.settings.YplainPrinter, True))

    private def roundTrip(file: PlainFile): Unit =
        source = SourceFile(file, PlainDirectory(Directory(".")), Codec.UTF8)
        tree = parse(source)
        if not tree.isEmpty:  # an empty source has nothing to print
            printed = tree.show
            reparsed = parse(SourceFile.virtual(file.name, printed))
            assertEquals(s"printing {file.name} is not idempotent", printed, reparsed.show)
            assertEquals(s"reparsed trees of {file.name} differ", plain(tree), plain(reparsed))

    private def scalaToMagic(file: PlainFile)(using Context): String =
        """ The Scala source `file` translated to Magic"""
        source = SourceFile(file, PlainDirectory(Directory(".")), Codec.UTF8)
        inContext(ctx.fresh.setCompilationUnit(CompilationUnit(source))):
            parser = parsing.Parsers.Parser(source)
            tree = parser.parse()
            scalaPrinter = RefinedPrinter(ctx.fresh.setSetting(ctx.settings.color, "never"))
            MagicPrinter(scalaPrinter, fromScala = True, parser.`in`.comments).toText(tree).mkString() + "\n"

    @Test def scalaToMagic: Unit =
        """ For every Scala source in `tests/scala-to-magic`, the translation to Magic must
            be the same as the contents of the `.mc` file of the same name. Translations
            without untranslatable parts in `{{<...>}}` must parse as Magic without errors.
            If a translation differs, it is written to a `.mc.out` file.
        """
        files = Directory("tests/scala-to-magic").files.filter(_.name.endsWith(".scala")).toList
        assertTrue("no test files found", files.nonEmpty)
        for file in files:
            printed = scalaToMagic(PlainFile(file))
            checkPath = file.path.stripSuffix(".scala") + ".mc"
            checkFile = java.io.File(checkPath)
            expected = if checkFile.exists: scala.io.Source.fromFile(checkFile).mkString else: ""
            if printed != expected:
                java.nio.file.Files.writeString(java.nio.file.Paths.get(checkPath + ".out"), printed)
            assertEquals(s"translation of {file.name} differs from {checkPath}", expected, printed)
            if not file.name.startsWith("untranslatable"):
                #[ `{{` can occur in strings ]# parse(SourceFile.virtual(file.name.stripSuffix(".scala") + ".mc", printed))

    @Test def posMagic: Unit =
        files = Directory("tests/pos-magic").files.filter(_.name.endsWith(".mc")).toList
        assertTrue("no test files found", files.nonEmpty)
        for file in files: roundTrip(PlainFile(file))
