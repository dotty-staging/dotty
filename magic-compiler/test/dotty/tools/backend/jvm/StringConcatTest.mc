# package dotty.tools.backend.jvm
from .org.junit.runner import RunWith
from .org.junit.runners import JUnit4
from .org.junit import Test
from .org.objectweb.asm.Opcodes import *
from .org.junit.Assert import *
from .dotty.AsmConverters import *
from .dotty import DottyBytecodeTest

class StringConcatTest extends DottyBytecodeTest:
    from .dotty.AsmConverters import *

    @Test def appendOverloadNoBoxing(): Unit =
        code =
            "class C {\n        |  def t1(\n        |         v: Unit,\n        |         z: Boolean,\n        |         c: Char,\n        |         b: Byte,\n        |         s: Short,\n        |         i: Int,\n        |         l: Long,\n        |         f: Float,\n        |         d: Double,\n        |         str: String,\n        |         sbuf: java.lang.StringBuffer,\n        |         chsq: java.lang.CharSequence,\n        |         chrs: Array[Char]) = str.toString + this + v + z + c + b + s + i + f + l + d + sbuf + chsq + chrs\n        |\n        |  // similar, but starting off with any2stringadd\n        |  def t2(\n        |         v: Unit,\n        |         z: Boolean,\n        |         c: Char,\n        |         b: Byte,\n        |         s: Short,\n        |         i: Int,\n        |         l: Long,\n        |         f: Float,\n        |         d: Double,\n        |         str: String,\n        |         sbuf: java.lang.StringBuffer,\n        |         chsq: java.lang.CharSequence,\n        |         chrs: Array[Char]) = this.toString + str + v + z + c + b + s + i + f + l + d + sbuf + chsq + chrs\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            def instructions(meth: String): List[Instruction] =
                clsIn = lookupClass(dir, "C.class")
                clsNode = loadClassNode(clsIn)
                instructionsFromMethod(getMethod(clsNode, meth))

            def invokeNameDesc(m: String): List[String] =
                instructions(m).collect:
                    case Invoke(_, _, name, desc, _): name + desc

            assertEquals(List("toString()Ljava/lang/String;"), invokeNameDesc("t1"))
            assertEquals(List("toString()Ljava/lang/String;"), invokeNameDesc("t2"))

    @Test def concatPrimitiveCorrectness(): Unit =
        val obj: Object =
            new:
                override def toString = "TTT"

        def t(v: Unit, z: Boolean, c: Char, b: Byte, s: Short, i: Int, l: Long, f: Float, d: Double, str: String, sbuf: java.lang.StringBuffer, chsq: java.lang.CharSequence, chrs: Array[Char]) =
            s1 = str + obj + v + z + c + b + s + i + f + l + d + sbuf + chsq + chrs
            s2 = String.valueOf(obj) + str + v + z + c + b + s + i + f + l + d + sbuf + chsq + chrs
            s1 + "//" + s2

        def sbuf =
            r = new java.lang.StringBuffer
            r.append("sbuf")
            r

        def chsq: java.lang.CharSequence = "chsq"

        s =
            t(
                (),
                True,
                c'd',
                3: Byte,
                12: Short,
                3,
                (-32: Long),
                (12.3: Float),
                -4.2,
                "me",
                sbuf,
                chsq,
                Array(c'a', c'b')
            )

        r = s.replaceAll("\\[C@\\w+", "<ARRAY>")
        assertEquals(
            "meTTT()trued312312.3-32-4.2sbufchsq<ARRAY>//TTTme()trued312312.3-32-4.2sbufchsq<ARRAY>",
            r
        )
