# package dotty.tools.dotc.typer
from .dotty.tools.dotc import Main
from .dotty.tools.dotc.interfaces.Diagnostic import ERROR
from .dotty.tools.dotc.reporting import TestReporter
from .dotty.tools.io import Directory, File
from .dotty.tools.vulpix import TestConfiguration
from .org.junit import Test
from .org.junit.Assert import assertFalse, assertTrue

class NamerRecompileTest:
    """ Regression test for https://github.com/scala/scala3/issues/23043

       A compiler plugin that collects per-symbol information will naturally write
       files into the class output directory using the symbol's full name split on
       dots as the path, e.g.

           val parts = symbol.fullName.split('.')
           val dir   = parts.init.foldLeft(outputDir)(_.subdirectoryNamed(_))
           dir.fileNamed(parts.last + ".myext")

       For an object `testpkg.Scope` this creates a directory `testpkg/Scope/`
       inside the class output. The classpath scanner then treats that directory as
       a package and on the next compilation (with the output dir on the classpath,
       as sbt does) the compiler throws:

           TypeError: package testpkg contains object and package with same name: Scope

       The fix skips entering a directory as a package when it conflicts with an
       existing symbol and the directory contains no class/tasty files or
       sub-packages.
    """
    @Test def spuriousPackageDirectoryDoesNotConflictWithObject(): Unit =
        Directory.inTempDirectory: tmp =>
            srcFile = tmp./(File("Test.scala")).toAbsolute
            srcFile.writeAll:
                "package testpkg\n          |\n          |object Scope:\n          |  enum MyEnum:\n          |    case A\n          |    case B(x: Int)\n          |".stripMargin
            out = tmp./("out")
            out.createDirectory()
            outPath = out.toAbsolute.toString
            baseOptions = TestConfiguration.defaultOptions.`and`("-d", outPath)
            # First compilation: should succeed
            options1 = baseOptions.`and`(srcFile.toString)
            reporter1 = TestReporter.reporter(System.out, logLevel = ERROR)
            Main.process(options1.all, reporter1)
            assertFalse("First compilation failed.", reporter1.hasErrors)
            # Simulate a compiler plugin writing per-symbol data into the output
            # directory. A plugin that does:
            #   val parts = "testpkg.Scope".split('.')     // Array("testpkg", "Scope")
            #   val dir   = parts.init.foldLeft(out)(_.subdirectoryNamed(_))
            #   dir.fileNamed(parts.last + ".sir")
            # will create  testpkg/Scope/  which the classpath scanner sees as a package.
            pluginDir = out./("testpkg")./("Scope")
            pluginDir.createDirectory()
            pluginFile = pluginDir./(File("MyEnum.sir")).toAbsolute
            pluginFile.writeAll("plugin data")
            assertTrue("Plugin directory should exist", pluginDir.isDirectory)
            # Second compilation with output on classpath (as sbt does):
            # should still succeed despite the plugin-created directory
            options2 = baseOptions.withClasspath(outPath).`and`(srcFile.toString)
            reporter2 = TestReporter.reporter(System.out, logLevel = ERROR)
            Main.process(options2.all, reporter2)
            assertFalse(
                "Second compilation failed with spurious package conflict (i23043).",
                reporter2.hasErrors
            )
