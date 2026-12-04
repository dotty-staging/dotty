# package dotty
# package tools
# package scripting
from .TestCategories import BootstrappedOnlyTests
from .org.junit import Test, AfterClass
from .org.junit.Assert import assertEquals
from .org.junit.Assume import assumeFalse
from .org.junit.experimental.categories import Category
from .ScriptTestEnv import *

@Category(Array(classOf[BootstrappedOnlyTests])) class ExpressionTest:
    """  +. test scala -e <expression>"""
    # verify -e <expression> works.
    @Test def verifyCommandLineExpression =
        assumeFalse("Scripts do not yet support Scala 2 library TASTy", Properties.usingScalaLibraryTasty)
        printf("===> verify -e <expression> is properly handled by `dist/bin/scala`\n")
        expected = "9"
        expression = s"println(3*3)"
        result = getResult(expression)
        assert(
            result.contains(expected),
            s"expression [{expression}] did not send [{expected}] to stdout. It send [{result}]."
        )

    @Test def verifyImports: Unit =
        assumeFalse("Scripts do not yet support Scala 2 library TASTy", Properties.usingScalaLibraryTasty)

        expressionLines =
            List(
                "import java.nio.file.Paths",
                "import scala.util.Properties.userDir",
                "println(Paths.get(userDir).toFile.listFiles.toList.filter(_.isDirectory).size)"
            )

        expression = expressionLines.mkString(";")
        success = testExpression(expression)(result => result.matches("[0-9]+") and result.toInt > 0)
        assert(success)

    def getResult(expression: String): String =
        val (_, _, stdout, stderr) =
            bashCommand(s"{scalaPath} -e '{expression}' --power --offline --server=false")
        printf("stdout: %s\n", stdout.mkString("|"))
        printf("stderr: %s\n", stderr.mkString("\n", "\n", ""))
        stdout.filter(_.nonEmpty).mkString("")

    def testExpression(expression: String)(check: (result: String) => Boolean): Boolean =
        result = getResult(expression)
        check(result)

object ExpressionTest:
    @AfterClass def cleanup(): Unit = cleanupScalaCLIDirs()

    def main(args: Array[String]): Unit =
        tests = new ExpressionTest
        println("\n=== verifyCommandLineExpression ===")
        tests.verifyCommandLineExpression
        println("\n=== verifyImports ===")
        tests.verifyImports
