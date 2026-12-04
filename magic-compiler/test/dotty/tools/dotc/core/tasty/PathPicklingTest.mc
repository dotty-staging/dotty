# package dotty.tools.dotc.core.tasty
import java.io.File as JFile
from java.nio.file import Files, NoSuchFileException
from scala.sys.process import *
from .org.junit import Test
from .org.junit.Assert import assertTrue, assertFalse
from .dotty.tools.dotc import Main
from .dotty.tools.dotc.interfaces.Diagnostic import ERROR
from .dotty.tools.dotc.reporting import TestReporter
from .dotty.tools.io import Path, JarArchive
from .dotty.tools.vulpix import TestConfiguration

class PathPicklingTest:
    @Test def test(): Unit =
        out = JFile("out/testPathPickling")
        cwd = JFile("").getAbsolutePath()
        delete(out)
        out.mkdirs()
        locally:
            ignorantProcessLogger = ProcessLogger(_ => ())

            options =
                TestConfiguration.defaultOptions.`and`("-d", s"{out}/out.jar").`and`("-sourceroot", "tests/pos").`and`(
                    s"{cwd}/tests/pos/i10430/lib.scala",
                    s"{cwd}/tests/pos/i10430/app.scala"
                )

            reporter = TestReporter.reporter(System.out, logLevel = ERROR)
            rep = Main.process(options.all, reporter)
            assertFalse("Compilation failed.", rep.hasErrors)

        printedTasty =
            sb = new StringBuffer
            jar = JarArchive.open(Path(s"{out}/out.jar"))
            try:
                for file in jar.iterator:
                    if file.name.endsWith(".tasty"):
                        sb.append(TastyPrinter.showContents(file.toByteArray, noColor = True, isBestEffortTasty = False))
            finally: jar.close()
            sb.toString()

        assertTrue(printedTasty.contains(": i10430/lib.scala"))
        assertTrue(printedTasty.contains("[i10430/lib.scala]"))
        assertFalse(printedTasty.contains(": i10430\\lib.scala"))
        assertFalse(printedTasty.contains("[i10430\\lib.scala]"))
        assertTrue(printedTasty.contains(": i10430/app.scala"))
        assertTrue(printedTasty.contains("[i10430/app.scala]"))
        assertFalse(printedTasty.contains(": i10430\\app.scala"))
        assertFalse(printedTasty.contains("[i10430\\app.scala]"))

    private def delete(file: JFile): Unit =
        if (file.isDirectory): file.listFiles.foreach(delete)
        try: Files.delete(file.toPath)  # already deleted, everything's fine
        except NoSuchFileException: ()
