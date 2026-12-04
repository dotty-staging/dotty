# package dotty.tools.dotc.core.tasty
import java.io.File as JFile
from java.nio.file import Files, Path
from scala.jdk.CollectionConverters import *
from .org.junit import Test
from .org.junit.Assert import assertFalse, assertTrue
from .dotty.tools.dotc import Main
from .dotty.tools.dotc.interfaces.Diagnostic import ERROR
from .dotty.tools.dotc.reporting import TestReporter
from .dotty.tools.io import Directory
from .dotty.tools.vulpix import TestConfiguration

class TastyToolsTest:
    """ Runs the tools that read TASTy back on freshly compiled code."""
    private def compile(name: String, source: String, options: *String): Path =
        """ Compile `source` with `options` and return the output directory."""
        dir = Path.of(s"out/testTastyTools/{name}")
        Directory(dir).deleteRecursively()
        classes = Files.createDirectories(dir.resolve("classes"))
        src = dir.resolve(s"{name}.scala")
        Files.writeString(src, source)
        flags = TestConfiguration.defaultOptions.`and`(*options).`and`("-d", classes.toString, src.toString)
        reporter = Main.process(flags.all, TestReporter.reporter(System.out, logLevel = ERROR))
        assertFalse(s"Compilation of {name} failed.", reporter.hasErrors)
        classes

    private def tastyFiles(classes: Path): List[Path] =
        Files.walk(classes).iterator.asScala.filter(_.toString.endsWith(".tasty")).toList

    private def classpath(classes: Path): String =
        s"{TestConfiguration.basicClasspath}{JFile.pathSeparator}{classes}"

    private def fromTasty(classes: Path): Unit =
        out = Files.createDirectories(classes.resolveSibling("from-tasty"))

        args =
            Array("-from-tasty", "-color:never", "-d", out.toString, "-classpath", classpath(classes)) ++ tastyFiles(classes).map(_.toString)

        reporter = Main.process(args, TestReporter.reporter(System.out, logLevel = ERROR))
        assertFalse("-from-tasty failed.", reporter.hasErrors)

    private def decompile(classes: Path): String =
        """ Decompile the TASTy in `classes` and return the decompiled source."""
        out = Files.createDirectories(classes.resolveSibling("decompiled"))

        args =
            Array("-color:never", "-d", out.toString, "-classpath", classpath(classes)) ++ tastyFiles(classes).map(_.toString)

        reporter =
            dotty.tools.dotc.decompiler.Main.process(args, TestReporter.reporter(System.out, logLevel = ERROR))

        assertFalse("Decompilation failed.", reporter.hasErrors)
        Files.readString(out.resolve("decompiled.scala"))

    private def printTasty(classes: Path): String =
        tastyFiles(classes).map(f => TastyPrinter.showContents(Files.readAllBytes(f), noColor = True, isBestEffortTasty = False)).mkString

    @Test def printSelectOuter(): Unit =
        # the inline body refers to the outer `this` through the self alias, pickled as SELECTouter
        classes =
            compile(
                "printSelectOuter",
                "trait O[T]:\n        |  outer =>\n        |  def c: Int\n        |  private trait R extends O[T]:\n        |    inline def c = outer.c\n        |".stripMargin
            )

        assertTrue(printTasty(classes).contains("SELECTouter"))

    @Test def printModifierTags(): Unit =
        tracked =
            compile(
                "printTracked",
                "class A(tracked val x: Int)\n",
                "-source",
                "future",
                "-language:experimental.modularity"
            )

        assertTrue(printTasty(tracked).contains("TRACKED"))
        into = compile("printInto", "import Conversion.into\ninto trait T\n")
        assertTrue(printTasty(into).contains("INTO"))

        subMatch =
            compile(
                "printSubMatch",
                "import scala.language.experimental.subCases\n        |def f(x: Option[Option[Int]]) = x match\n        |  case Some(y) if y match case Some(z) => z\n        |  case _ => 0\n        |".stripMargin
            )

        assertTrue(printTasty(subMatch).contains("SUBMATCH"))

    @Test def fromTastyQuotePattern(): Unit =
        # the only quotes are patterns, which also need staging when read back from TASTy
        fromTasty:
            compile(
                "fromTastyQuotePattern",
                "import scala.quoted.*\n        |def isTuple[A](t: Type[A])(using Quotes): Boolean = t match\n        |  case '[h *: t] => true\n        |  case _ => false\n        |".stripMargin
            )

    @Test def decompileSeqWildcard(): Unit =
        decompiled =
            decompile:
                compile(
                    "decompileSeqWildcard",
                    "def f(l: List[Int]) = l match\n        |  case List(1, xs*) => xs\n        |  case _ => Nil\n        |".stripMargin
                )

        assertTrue(decompiled, decompiled.contains("_*"))

    @Test def decompileCaptureAnnotations(): Unit =
        decompiled =
            decompile:
                compile(
                    "decompileCaptureAnnotations",
                    "import language.experimental.captureChecking\n        |class C extends caps.SharedCapability\n        |class Ref(val c: C):\n        |  val get: () ->{c} Int = () => 1\n        |def f(c: C) =\n        |  val r = Ref(c)\n        |  r.get\n        |".stripMargin
                )

        assertTrue(decompiled, decompiled.contains("retains"))
