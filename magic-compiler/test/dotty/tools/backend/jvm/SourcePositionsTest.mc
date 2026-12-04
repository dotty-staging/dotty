# package dotty.tools.backend.jvm
from .dotty import DottyBytecodeTest
from .org.junit.Assert import *
from .org.junit import Test

class SourcePositionsTest extends DottyBytecodeTest:
    from .dotty.AsmConverters import *

    @Test def issue18238_a(): Unit =
        code =
            "\n      |class Test {\n      |  def test(): Unit = {\n      |    var x = 3\n      |    var y = 2\n      |    while(true) {\n      |      if (x < y)\n      |        if (x >= y)\n      |          x += 1\n      |        else\n      |          y -= 1\n      |    }\n      |  }\n      |}".stripMargin

        checkBCode(code): dir =>
            testClass = loadClassNode(lookupClass(dir, "Test.class"), skipDebugInfo = False)
            testMethod = getMethod(testClass, "test")

            lineNumbers =
                instructionsFromMethod(testMethod).collect:
                    case (ln: LineNumber): ln

            expected =  # <synthetic unit> point back to `if (x < y)
                List(
                    LineNumber(4, Label(0)),
                    #[ var x ]# LineNumber(5, Label(4)),
                    #[ var y ]# LineNumber(6, Label(8)),
                    #[ while(true) ]# LineNumber(7, Label(13)),
                    #[ if (x < y) ]# LineNumber(8, Label(18)),
                    #[   if (x >= y) ]# LineNumber(9, Label(23)),
                    #[     x += 1 ]# LineNumber(11, Label(27)),
                    #[     y -= 1 ]# LineNumber(7, Label(32))
                )

            assertEquals(expected, lineNumbers)

    @Test def issue18238_b(): Unit =
        code =
            "\n      |class Test {\n      |  def test(): Unit = {\n      |    var x = 3\n      |    var y = 2\n      |    while(true) {\n      |      if (x < y)\n      |        if (x >= y)\n      |          x += 1\n      |        else\n      |          y -= 1\n      |      else ()\n      |    }\n      |  }\n      |}".stripMargin

        checkBCode(code): dir =>
            testClass = loadClassNode(lookupClass(dir, "Test.class"), skipDebugInfo = False)
            testMethod = getMethod(testClass, "test")

            lineNumbers =
                instructionsFromMethod(testMethod).collect:
                    case (ln: LineNumber): ln

            expected =  # else ()
                List(
                    LineNumber(4, Label(0)),
                    #[ var x ]# LineNumber(5, Label(4)),
                    #[ var y ]# LineNumber(6, Label(8)),
                    #[ while(true) ]# LineNumber(7, Label(13)),
                    #[ if (x < y) ]# LineNumber(8, Label(18)),
                    #[   if (x >= y) ]# LineNumber(9, Label(23)),
                    #[     x += 1 ]# LineNumber(11, Label(27)),
                    #[     y -= 1 ]# LineNumber(12, Label(32))
                )

            assertEquals(expected, lineNumbers)

    @Test def issue18238_c(): Unit =
        code =
            "\n      |class Test {\n      |  def test(): Unit = {\n      |    var x = 3\n      |    var y = 2\n      |    while(true) {\n      |      if (x < y)\n      |        if (x >= y)\n      |          x += 1\n      |        else\n      |          y -= 1\n      |      println()\n      |    }\n      |  }\n      |}".stripMargin

        checkBCode(code): dir =>
            testClass = loadClassNode(lookupClass(dir, "Test.class"), skipDebugInfo = False)
            testMethod = getMethod(testClass, "test")

            lineNumbers =
                instructionsFromMethod(testMethod).collect:
                    case (ln: LineNumber): ln

            expected =  # println()
                List(
                    LineNumber(4, Label(0)),
                    #[ var x ]# LineNumber(5, Label(4)),
                    #[ var y ]# LineNumber(6, Label(8)),
                    #[ while(true) ]# LineNumber(7, Label(13)),
                    #[ if (x < y) ]# LineNumber(8, Label(18)),
                    #[   if (x >= y) ]# LineNumber(9, Label(23)),
                    #[     x += 1 ]# LineNumber(11, Label(27)),
                    #[     y -= 1 ]# LineNumber(12, Label(31))
                )

            assertEquals(expected, lineNumbers)

    @Test def i23413: Unit =
        code =
            "\n      |trait Test:\n      |  def mult(x: Int): Int\n      |\n      |  mult(3)\n      |  mult(4)\n      |  mult(5)\n      |\n      ".stripMargin

        checkBCode(code): dir =>
            testClass = loadClassNode(lookupClass(dir, "Test.class"), skipDebugInfo = False)
            testMethod = getMethod(testClass, "$init$")

            lineNumbers =
                instructionsFromMethod(testMethod).collect:
                    case (ln: LineNumber): ln

            expected = List(LineNumber(5, Label(0)), #[ mult(3) ]# LineNumber(6, Label(6)), #[ mult(4) ]# LineNumber(7, Label(12)))  # mult(5)
            assertEquals(expected, lineNumbers)
    end i23413
