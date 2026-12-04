# package dotty.tools
from java.io import ByteArrayOutputStream
from java.nio.file import Files
from .org.junit.Assert import assertEquals
from .org.junit import Test

class MainGenericCompilerTest:
    @Test def targetScriptCanBeOpened(): Unit =
        script = Files.createTempFile("target-script", ".scala")
        initial = CompileSettings(scriptArgs = List("argument"))
        try:
            assertEquals(
                initial.copy(targetScript = script.toString),
                initial.withTargetScript(script.toString)
            )
        finally: Files.delete(script)

    @Test def targetScriptMustBeAnOpenableFile(): Unit =
        directory = Files.createTempDirectory("target-script")
        initial = CompileSettings(targetScript = "previous.scala")
        try:
            for path in List(directory.resolve("missing.scala"), directory):
                output = new ByteArrayOutputStream
                settings = Console.withOut(output)(initial.withTargetScript(path.toString))
                assertEquals(initial.copy(exitCode = 2), settings)
                assertEquals(s"not found {path}{System.lineSeparator()}", output.toString)
        finally: Files.delete(directory)

    @Test def javaPropertyValuesAreParsedInFull(): Unit =
        val cases: List[(String, (String, String))] =
            List(
                ("-Dkey=", (("key", ""))),
                ("-Dkey=x", (("key", "x"))),
                ("-Dkey=World3", (("key", "World3"))),
                ("-Dkey=a=b", (("key", "a=b")))
            )

        cases.foreach: (arg, expected) =>
            settings = MainGenericCompiler.process(List(arg), CompileSettings())
            assertEquals(List(expected), settings.javaProps)
            assertEquals(Nil, settings.residualArgs)
