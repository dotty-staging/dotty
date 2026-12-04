# package dotty
# package tools
# package dotc
# package printing
from .vulpix import FileDiff
from .vulpix import TestConfiguration
from .vulpix import ParallelTesting
from .reporting import TestReporter
from java.io import *
import java.nio.file.Path as JPath
from java.nio.charset import StandardCharsets
from .interfaces.Diagnostic import INFO
from .dotty.tools.io import Directory
from scala.io import Source
from .org.junit import Test
from scala.util import Using
from java.io import File

class PrintingTest:
    def options(phase: String, flags: List[String]) =
        outDir = new File(ParallelTesting.defaultOutputDir, "printing")
        outDir.mkdirs()
        List(s"-Vprint:{phase}", "-color:never", "-nowarn", "-d", outDir.getAbsolutePath, "-classpath", TestConfiguration.basicClasspath) ::: flags

    private def compileFile(path: JPath, phase: String): Boolean =
        baseFilePath = path.toString.stripSuffix(".scala").stripSuffix(".java")
        checkFilePath = baseFilePath + ".check"
        flagsFilePath = baseFilePath + ".flags"
        byteStream = new ByteArrayOutputStream
        reporter = TestReporter.reporter(new PrintStream(byteStream), INFO)

        flags =
            if (not (new File(flagsFilePath)).exists): Nil
            else: Using(Source.fromFile(flagsFilePath, StandardCharsets.UTF_8.name))(_.getLines().toList).get

        Main.process((path.toString :: options(phase, flags)).toArray, reporter, None)
        actualLines = byteStream.toString(StandardCharsets.UTF_8.name).linesIterator
        FileDiff.checkAndDumpOrUpdate(
            path.toString,
            actualLines.toIndexedSeq,
            checkFilePath,
            tolerateMissingCheckFile = False
        )

    def testIn(testsDir: String, phase: String) =
        res =
            Directory(testsDir).list.toList.filter(_.ext.isSourceExtension).map: f =>
                compileFile(f.jpath, phase)

        failed = res.filter(not _)
        msg = s"Pass: {res.length - failed.length}, Failed: {failed.length}"
        assert(failed.isEmpty, msg)
        println(msg)
    end testIn

    @Test def printing: Unit = testIn("tests/printing", "typer")
    @Test def posttyper: Unit = testIn("tests/printing/posttyper", "posttyper")
    @Test def untypedPrinting: Unit = testIn("tests/printing/untyped", "parser")
    @Test def transformedPrinting: Unit = testIn("tests/printing/transformed", "repeatableAnnotations")
    @Test def getters: Unit = testIn("tests/printing/getters", "getters")
    @Test def inlining: Unit = testIn("tests/printing/inlining", "inlining")
    @Test def tryCatchPatterns: Unit = testIn("tests/printing/tryCatchPatterns", "tryCatchPatterns")
