# package dotty.tools.backend.jvm
from .dotty import DottyBytecodeTest
from .org.junit import Test
from .org.objectweb.asm import Opcodes
from .Opcodes import *

class LabelBytecodeTests extends DottyBytecodeTest:
    from .dotty.AsmConverters import *

    @Test def localLabelBreak =
        testLabelBytecodeEquals(
            "val local = boundary.Label[Long]()\n        |try break(5L)(using local)\n        |catch case ex: boundary.Break[Long] @unchecked =>\n        |  if ex.isSameLabelAs(local) then ex.value\n        |  else throw ex\n      ".stripMargin,
            "Long",
            Ldc(LDC, 5),
            Op(LRETURN)
        )

    @Test def simpleBoundaryBreak =
        testLabelBytecodeEquals(
            "boundary: l ?=>\n        |  break(2)(using l)\n      ".stripMargin,
            "Int",
            Op(ICONST_2),
            Op(IRETURN)
        )
        testLabelBytecodeEquals(
            "boundary:\n        |  break(3)\n      ".stripMargin,
            "Int",
            Op(ICONST_3),
            Op(IRETURN)
        )
        testLabelBytecodeEquals("boundary:\n        |  break()\n      ".stripMargin, "Unit", Op(RETURN))

    @Test def labelExtraction =
        # Test extra Inlined around the label
        testLabelBytecodeEquals(
            "boundary:\n        |  break(2)(using summon[boundary.Label[Int]])\n      ".stripMargin,
            "Int",
            Op(ICONST_2),
            Op(IRETURN)
        )
        # Test extra Block around the label
        testLabelBytecodeEquals(
            "boundary: l ?=>\n        |  break(2)(using { l })\n      ".stripMargin,
            "Int",
            Op(ICONST_2),
            Op(IRETURN)
        )

    @Test def boundaryLocalBreak =
        testLabelBytecodeExpect(
            "val x: Boolean = true\n        |boundary[Unit]:\n        |  var i = 0\n        |  while true do\n        |    i += 1\n        |    if i > 10 then break()\n      ".stripMargin,
            "Unit",
            not throws(_)
        )

    @Test def boundaryNonLocalBreak =
        testLabelBytecodeExpect(
            "boundary[Unit]:\n        |  nonLocalBreak()\n      ".stripMargin,
            "Unit",
            throws
        )
        testLabelBytecodeExpect(
            "boundary[Unit]:\n        |  def f() = break()\n        |  f()\n      ".stripMargin,
            "Unit",
            throws
        )

    @Test def boundaryLocalAndNonLocalBreak =
        testLabelBytecodeExpect(
            "boundary[Unit]: l ?=>\n        |  break()\n        |  nonLocalBreak()\n      ".stripMargin,
            "Unit",
            throws
        )

    private def throws(instructions: List[Instruction]): Boolean =
        instructions.exists:
            case Op(ATHROW): True
            case _: False

    private def testLabelBytecodeEquals(code: String, tpe: String, expected: *Instruction): Unit =
        checkLabelBytecodeInstructions(code, tpe): instructions =>
            expectedList = expected.toList
            assert(
                instructions == expectedList,
                "`test` was not properly generated\n" + diffInstructions(instructions, expectedList)
            )

    private def testLabelBytecodeExpect(code: String, tpe: String, expected: List[Instruction] => Boolean): Unit =
        checkLabelBytecodeInstructions(code, tpe): instructions =>
            assert(expected(instructions), "`test` was not properly generated\n" + instructions)

    private def checkLabelBytecodeInstructions(code: String, tpe: String)(checkOutput: List[Instruction] => Unit): Unit =
        source =
            s"import scala.util.boundary, boundary.break\n         |class Test:\n         |  def test: {tpe} = {{\n         |    {code.linesIterator.toList.mkString("", "\n    ", "")}\n         |  }}\n         |  def nonLocalBreak[T](value: T)(using boundary.Label[T]): Nothing = break(value)\n         |  def nonLocalBreak()(using boundary.Label[Unit]): Nothing = break(())\n      ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            method = getMethod(clsNode, "test")
            checkOutput(instructionsFromMethod(method))
