# package dotty.tools.backend.jvm
from .dotty import DottyBytecodeTest
from .org.junit.Assert import *
from .org.junit import Test

class StringInterpolatorOptTest extends DottyBytecodeTest:
    from .dotty.AsmConverters import *

    @Test def testRawInterpolator =
        source =
            "\n        |class Foo {\n        |  val one = 1\n        |  val two = \"two\"\n        |  val three = 3.0\n        |\n        |  def meth1: String = raw\"$one plus $two$three\\n\"\n        |  def meth2: String = \"\" + one + \" plus \" + two + three + \"\\\\n\"\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn)
            meth1 = getMethod(clsNode, "meth1")
            meth2 = getMethod(clsNode, "meth2")
            instructions1 = instructionsFromMethod(meth1)
            instructions2 = instructionsFromMethod(meth2)
            assert(
                instructions1 == instructions2,
                "the `` string interpolator incorrectly converts to string concatenation\n" + diffInstructions(instructions1, instructions2)
            )

    @Test def testSInterpolator =
        source =
            "\n         |class Foo {\n         |  val one = 1\n         |  val two = \"two\"\n         |  val three = 3.0\n         |\n         |  def meth1: String = s\"$one plus $two$three\\n\"\n         |  def meth2: String = \"\" + one + \" plus \" + two + three + \"\\n\"\n         |}\n      ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn)
            meth1 = getMethod(clsNode, "meth1")
            meth2 = getMethod(clsNode, "meth2")
            instructions1 = instructionsFromMethod(meth1)
            instructions2 = instructionsFromMethod(meth2)
            assert(
                instructions1 == instructions2,
                "the `s` string interpolator incorrectly converts to string concatenation\n" + diffInstructions(instructions1, instructions2)
            )
