# package dotty.tools.backend.jvm
from .dotty import DottyBytecodeTest
from .org.junit import Test
from .org.junit.Assert import *
from .org.objectweb.asm.Opcodes import *

class IincTest extends DottyBytecodeTest:
    from .dotty.AsmConverters import *

    @Test def increment =
        test(
            "{\n      |  var i = x\n      |  i += 1\n      |  i += 54\n      |  i += 127\n      |  i -= 1\n      |  i -= 54\n      |  i -= 128\n      |  i\n      |}".stripMargin,
            List(1, 54, 127, -1, -54, -128)
        )

    @Test def wideIncrement =
        test(
            "{\n      |  var i = x\n      |  i += 128\n      |  i += 8765\n      |  i += 32767\n      |  i -= 129\n      |  i -= 8765\n      |  i -= 32768\n      |  i\n      |}".stripMargin,
            List(128, 8765, 32767, -129, -8765, -32768)
        )

    @Test def tooBigForIinc =
        test(
            "{\n      |  var i = x\n      |  i += 32768\n      |  i += 56789\n      |  i += 2147483647\n      |  i -= 32769\n      |  i -= 56789\n      |  i -= 2147483647\n      |  i\n      |}".stripMargin,
            Nil
        )

    private def test(code: String, expectedIincs: List[Int]) =
        source =
            s"class Increment {{\n         | def test(x: Int): Int = {code}\n         |}}\n       ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Increment.class")
            clsNode = loadClassNode(clsIn)
            meth = getMethod(clsNode, "test")

            foundIincs =
                instructionsFromMethod(meth).collect:
                    case (iinc: Incr): iinc.incr

            assertEquals(expectedIincs, foundIincs)
