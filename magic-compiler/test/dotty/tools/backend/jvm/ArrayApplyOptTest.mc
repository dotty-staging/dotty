# package dotty.tools
# package backend.jvm
from .dotty import DottyBytecodeTest
from .org.junit import Test
from .org.junit.Assert import *
from .org.objectweb.asm.Opcodes import *

class ArrayApplyOptTest extends DottyBytecodeTest:
    from .dotty.AsmConverters import *

    @Test def testArrayEmptyGenericApply =
        test(
            "Array[String]()",
            List(Op(ICONST_0), TypeOp(ANEWARRAY, "java/lang/String"), Op(POP), Op(RETURN))
        )
        test(
            "Array[Unit]()",
            List(Op(ICONST_0), TypeOp(ANEWARRAY, "scala/runtime/BoxedUnit"), Op(POP), Op(RETURN))
        )
        test(
            "Array[Object]()",
            List(Op(ICONST_0), TypeOp(ANEWARRAY, "java/lang/Object"), Op(POP), Op(RETURN))
        )
        test("Array[Boolean]()", newArray0Opcodes(T_BOOLEAN))
        test("Array[Byte]()", newArray0Opcodes(T_BYTE))
        test("Array[Short]()", newArray0Opcodes(T_SHORT))
        test("Array[Int]()", newArray0Opcodes(T_INT))
        test("Array[Long]()", newArray0Opcodes(T_LONG))
        test("Array[Float]()", newArray0Opcodes(T_FLOAT))
        test("Array[Double]()", newArray0Opcodes(T_DOUBLE))
        test("Array[Char]()", newArray0Opcodes(T_CHAR))
        test("Array[T]()", newArray0Opcodes(T_INT))
        test(
            "IArray[String]()",
            List(Op(ICONST_0), TypeOp(ANEWARRAY, "java/lang/String"), Op(POP), Op(RETURN))
        )
        test(
            "IArray[Unit]()",
            List(Op(ICONST_0), TypeOp(ANEWARRAY, "scala/runtime/BoxedUnit"), Op(POP), Op(RETURN))
        )
        test(
            "IArray[Object]()",
            List(Op(ICONST_0), TypeOp(ANEWARRAY, "java/lang/Object"), Op(POP), Op(RETURN))
        )
        test("IArray[Boolean]()", newArray0Opcodes(T_BOOLEAN))
        test("IArray[Byte]()", newArray0Opcodes(T_BYTE))
        test("IArray[Short]()", newArray0Opcodes(T_SHORT))
        test("IArray[Int]()", newArray0Opcodes(T_INT))
        test("IArray[Long]()", newArray0Opcodes(T_LONG))
        test("IArray[Float]()", newArray0Opcodes(T_FLOAT))
        test("IArray[Double]()", newArray0Opcodes(T_DOUBLE))
        test("IArray[Char]()", newArray0Opcodes(T_CHAR))
        test("IArray[T]()", newArray0Opcodes(T_INT))

    @Test def testArrayGenericApply =
        def opCodes(tpe: String) =
            List(
                Op(ICONST_2),
                TypeOp(ANEWARRAY, tpe),
                Op(DUP),
                Op(ICONST_0),
                Ldc(LDC, "a"),
                Op(AASTORE),
                Op(DUP),
                Op(ICONST_1),
                Ldc(LDC, "b"),
                Op(AASTORE),
                Op(POP),
                Op(RETURN)
            )

        test("Array(\"a\", \"b\")", opCodes("java/lang/String"))
        test("Array[Object](\"a\", \"b\")", opCodes("java/lang/Object"))
        test("IArray(\"a\", \"b\")", opCodes("java/lang/String"))
        test("IArray[Object](\"a\", \"b\")", opCodes("java/lang/Object"))

    @Test def testArrayApplyBoolean =
        init =
            List(
                Op(DUP),
                Op(ICONST_0),
                Op(ICONST_1),
                Op(BASTORE),
                Op(DUP),
                Op(ICONST_1),
                Op(ICONST_0),
                Op(BASTORE)
            )

        test("Array(true, false)", newArray2Opcodes(T_BOOLEAN, init))
        test("IArray(true, false)", newArray2Opcodes(T_BOOLEAN, init))

    @Test def testArrayApplyByte =
        init =
            List(
                Op(DUP),
                Op(ICONST_0),
                Op(ICONST_1),
                Op(BASTORE),
                Op(DUP),
                Op(ICONST_1),
                Op(ICONST_2),
                Op(BASTORE)
            )

        test("Array(1: Byte, 2: Byte)", newArray2Opcodes(T_BYTE, init))
        test("IArray(1: Byte, 2: Byte)", newArray2Opcodes(T_BYTE, init))

    @Test def testArrayApplyShort =
        init =
            List(
                Op(DUP),
                Op(ICONST_0),
                Op(ICONST_1),
                Op(SASTORE),
                Op(DUP),
                Op(ICONST_1),
                Op(ICONST_2),
                Op(SASTORE)
            )

        test("Array(1: Short, 2: Short)", newArray2Opcodes(T_SHORT, init))
        test("IArray(1: Short, 2: Short)", newArray2Opcodes(T_SHORT, init))

    @Test def testArrayApplyInt =
        init =
            List(
                Op(DUP),
                Op(ICONST_0),
                Op(ICONST_1),
                Op(IASTORE),
                Op(DUP),
                Op(ICONST_1),
                Op(ICONST_2),
                Op(IASTORE)
            )

        test("Array(1, 2)", newArray2Opcodes(T_INT, init))
        test("IArray(1, 2)", newArray2Opcodes(T_INT, init))

        init2 =
            List(
                Op(DUP),
                Op(ICONST_0),
                Field(GETSTATIC, "Foo$", "MODULE$", "LFoo$;"),
                Invoke(INVOKEVIRTUAL, "Foo$", "t", "()I", False),
                Op(IASTORE),
                Op(DUP),
                Op(ICONST_1),
                Field(GETSTATIC, "Foo$", "MODULE$", "LFoo$;"),
                Invoke(INVOKEVIRTUAL, "Foo$", "t", "()I", False),
                Op(IASTORE),
                TypeOp(CHECKCAST, "[I")
            )

        test("Array[T](t, t): Array[T]", newArray2Opcodes(T_INT, init2))
        test("IArray[T](t, t): IArray[T]", newArray2Opcodes(T_INT, init2))

    @Test def testArrayApplyLong =
        init =
            List(
                Op(DUP),
                Op(ICONST_0),
                Ldc(LDC, 2),
                Op(LASTORE),
                Op(DUP),
                Op(ICONST_1),
                Ldc(LDC, 3),
                Op(LASTORE)
            )

        test("Array(2L, 3L)", newArray2Opcodes(T_LONG, init))
        test("IArray(2L, 3L)", newArray2Opcodes(T_LONG, init))

    @Test def testArrayApplyFloat =
        init =
            List(
                Op(DUP),
                Op(ICONST_0),
                Ldc(LDC, (2.1: Float)),
                Op(FASTORE),
                Op(DUP),
                Op(ICONST_1),
                Ldc(LDC, (3.1: Float)),
                Op(FASTORE)
            )

        test("Array(2.1f, 3.1f)", newArray2Opcodes(T_FLOAT, init))
        test("IArray(2.1f, 3.1f)", newArray2Opcodes(T_FLOAT, init))

    @Test def testArrayApplyDouble =
        init =
            List(
                Op(DUP),
                Op(ICONST_0),
                Ldc(LDC, 2.2),
                Op(DASTORE),
                Op(DUP),
                Op(ICONST_1),
                Ldc(LDC, 3.2),
                Op(DASTORE)
            )

        test("Array(2.2d, 3.2d)", newArray2Opcodes(T_DOUBLE, init))
        test("IArray(2.2d, 3.2d)", newArray2Opcodes(T_DOUBLE, init))

    @Test def testArrayApplyChar =
        init =
            List(
                Op(DUP),
                Op(ICONST_0),
                IntOp(BIPUSH, 120),
                Op(CASTORE),
                Op(DUP),
                Op(ICONST_1),
                IntOp(BIPUSH, 121),
                Op(CASTORE)
            )

        test("Array('x', 'y')", newArray2Opcodes(T_CHAR, init))
        test("IArray('x', 'y')", newArray2Opcodes(T_CHAR, init))

    @Test def testArrayApplyUnit =
        test(
            "Array[Unit]((), ())",
            List(Op(ICONST_2), TypeOp(ANEWARRAY, "scala/runtime/BoxedUnit"), Op(DUP), Op(ICONST_0), Field(GETSTATIC, "scala/runtime/BoxedUnit", "UNIT", "Lscala/runtime/BoxedUnit;"), Op(AASTORE), Op(DUP), Op(ICONST_1), Field(GETSTATIC, "scala/runtime/BoxedUnit", "UNIT", "Lscala/runtime/BoxedUnit;"), Op(AASTORE), Op(POP), Op(RETURN))
        )
        test(
            "IArray[Unit]((), ())",
            List(Op(ICONST_2), TypeOp(ANEWARRAY, "scala/runtime/BoxedUnit"), Op(DUP), Op(ICONST_0), Field(GETSTATIC, "scala/runtime/BoxedUnit", "UNIT", "Lscala/runtime/BoxedUnit;"), Op(AASTORE), Op(DUP), Op(ICONST_1), Field(GETSTATIC, "scala/runtime/BoxedUnit", "UNIT", "Lscala/runtime/BoxedUnit;"), Op(AASTORE), Op(POP), Op(RETURN))
        )

    @Test def testArrayInlined =
        test(
            "{\n      |  inline def array(inline xs: Int*): Array[Int] = Array(xs*)\n      |  array(1, 2)\n      |}".stripMargin,
            newArray2Opcodes(T_INT, List(Op(DUP), Op(ICONST_0), Op(ICONST_1), Op(IASTORE), Op(DUP), Op(ICONST_1), Op(ICONST_2), Op(IASTORE), TypeOp(CHECKCAST, "[I")))
        )

    @Test def testArrayInlined2 =
        test(
            "{\n      |  inline def array(inline x: Int, inline xs: Int*): Array[Int] = Array(x, xs*)\n      |  array(1, 2)\n      |}".stripMargin,
            newArray2Opcodes(T_INT, List(Op(DUP), Op(ICONST_0), Op(ICONST_1), Op(IASTORE), Op(DUP), Op(ICONST_1), Op(ICONST_2), Op(IASTORE)))
        )

    @Test def testArrayInlined3 =
        test(
            "{\n      |  inline def array[T](inline xs: T*)(using inline ct: scala.reflect.ClassTag[T]): Array[T] = Array(xs*)\n      |  array(1, 2)\n      |}".stripMargin,
            newArray2Opcodes(T_INT, List(Op(DUP), Op(ICONST_0), Op(ICONST_1), Op(IASTORE), Op(DUP), Op(ICONST_1), Op(ICONST_2), Op(IASTORE), TypeOp(CHECKCAST, "[I")))
        )

    private def newArray0Opcodes(tpe: Int, init: List[Any] = Nil): List[Any] =
        Op(ICONST_0) :: IntOp(NEWARRAY, tpe) :: init ::: Op(POP) :: Op(RETURN) :: Nil

    private def newArray2Opcodes(tpe: Int, init: List[Any] = Nil): List[Any] =
        Op(ICONST_2) :: IntOp(NEWARRAY, tpe) :: init ::: Op(POP) :: Op(RETURN) :: Nil

    private def test(code: String, expectedInstructions: List[Any]) =
        source =
            s"class Foo {{\n         | import Foo.*\n         | def test: Unit = {code}\n         |}}\n         |object Foo {{\n         | opaque type T = Int\n         | def t: T = 1\n         |}}\n       ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn)
            meth = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(meth)
            assertEquals(expectedInstructions, instructions)

    @Test def emptyListApplyAvoidsIntermediateArray =
        checkApplyAvoidsIntermediateArray("EmptyList"):
            "import scala.collection.immutable.Nil\n        |class Foo {\n        |  def meth1: List[String] = List()\n        |  def meth2: List[String] = Nil\n        |}\n      ".stripMargin

    @Test def emptyRefListApplyAvoidsIntermediateArray =
        checkApplyAvoidsIntermediateArray("EmptyListOfRef"):
            "import scala.collection.immutable.Nil\n        |class Foo {\n        |  def meth1: List[String] = List[String]()\n        |  def meth2: List[String] = Nil\n        |}\n      ".stripMargin

    @Test def emptyPrimitiveListApplyAvoidsIntermediateArray =
        checkApplyAvoidsIntermediateArray("EmptyListOfInt"):
            "import scala.collection.immutable.Nil\n        |class Foo {\n        |  def meth1: List[Int] = List()\n        |  def meth2: List[Int] = Nil\n        |}\n      ".stripMargin

    @Test def primitiveListApplyAvoidsIntermediateArray =
        checkApplyAvoidsIntermediateArray("ListOfInt"):
            "import scala.collection.immutable.{ ::, Nil }\n        |class Foo {\n        |  def meth1: List[Int] = List(1, 2, 3)\n        |  def meth2: List[Int] = new ::(1, new ::(2, new ::(3, Nil)))\n        |}\n      ".stripMargin

    @Test def testListApplyAvoidsIntermediateArray =
        checkApplyAvoidsIntermediateArray("List"):
            "import scala.collection.immutable.{ ::, Nil }\n        |class Foo {\n        |  def meth1: List[String] = List(\"1\", \"2\", \"3\")\n        |  def meth2: List[String] = new ::(\"1\", new ::(\"2\", new ::(\"3\", Nil)))\n        |}\n      ".stripMargin

    @Test def testSeqApplyAvoidsIntermediateArray =
        checkApplyAvoidsIntermediateArray("Seq"):
            "import scala.collection.immutable.{ ::, Nil }\n        |class Foo {\n        |  def meth1: Seq[String] = Seq(\"1\", \"2\", \"3\")\n        |  def meth2: Seq[String] = new ::(\"1\", new ::(\"2\", new ::(\"3\", Nil)))\n        |}\n      ".stripMargin

    @Test def testSeqApplyAvoidsIntermediateArray2 =
        checkApplyAvoidsIntermediateArray("scala.collection.immutable.Seq"):
            "import scala.collection.immutable.{ ::, Seq, Nil }\n        |class Foo {\n        |  def meth1: Seq[String] = Seq(\"1\", \"2\", \"3\")\n        |  def meth2: Seq[String] = new ::(\"1\", new ::(\"2\", new ::(\"3\", Nil)))\n        |}\n    ".stripMargin

    @Test def testSeqApplyAvoidsIntermediateArray3 =
        checkApplyAvoidsIntermediateArray("scala.collection.Seq"):
            "import scala.collection.immutable.{ ::, Nil }, scala.collection.Seq\n        |class Foo {\n        |  def meth1: Seq[String] = Seq(\"1\", \"2\", \"3\")\n        |  def meth2: Seq[String] = new ::(\"1\", new ::(\"2\", new ::(\"3\", Nil)))\n        |}\n    ".stripMargin

    @Test def testListApplyAvoidsIntermediateArray_max1 =
        checkApplyAvoidsIntermediateArray_examples("max1"):
            "  def meth1: List[Object] = List[Object](\"1\", \"2\", \"3\", \"4\", \"5\", \"6\", \"7\")\n        |  def meth2: List[Object] = new ::(\"1\", new ::(\"2\", new ::(\"3\", new ::(\"4\", new ::(\"5\", new ::(\"6\", new ::(\"7\", Nil)))))))\n      ".stripMargin

    @Test def testListApplyAvoidsIntermediateArray_max2 =
        checkApplyAvoidsIntermediateArray_examples("max2"):
            "  def meth1: List[Object] = List[Object](\"1\", \"2\", \"3\", \"4\", \"5\", \"6\", List[Object]())\n        |  def meth2: List[Object] = new ::(\"1\", new ::(\"2\", new ::(\"3\", new ::(\"4\", new ::(\"5\", new ::(\"6\", new ::(Nil, Nil)))))))\n      ".stripMargin

    @Test def testListApplyAvoidsIntermediateArray_max3 =
        checkApplyAvoidsIntermediateArray_examples("max3"):
            "  def meth1: List[Object] = List[Object](\"1\", \"2\", \"3\", \"4\", \"5\", List[Object](\"6\"))\n        |  def meth2: List[Object] = new ::(\"1\", new ::(\"2\", new ::(\"3\", new ::(\"4\", new ::(\"5\", new ::(new ::(\"6\", Nil), Nil))))))\n      ".stripMargin

    @Test def testListApplyAvoidsIntermediateArray_max4 =
        checkApplyAvoidsIntermediateArray_examples("max4"):
            "  def meth1: List[Object] = List[Object](\"1\", \"2\", \"3\", \"4\", List[Object](\"5\", \"6\"))\n        |  def meth2: List[Object] = new ::(\"1\", new ::(\"2\", new ::(\"3\", new ::(\"4\", new ::(new ::(\"5\", new ::(\"6\", Nil)), Nil)))))\n      ".stripMargin

    @Test def testListApplyAvoidsIntermediateArray_over1 =
        checkApplyAvoidsIntermediateArray_examples("over1"):
            "  def meth1: List[Object] = List(\"1\", \"2\", \"3\", \"4\", \"5\", \"6\", \"7\", \"8\")\n        |  def meth2: List[Object] = List(wrapRefArray(Array(\"1\", \"2\", \"3\", \"4\", \"5\", \"6\", \"7\", \"8\"))*)\n      ".stripMargin

    @Test def testListApplyAvoidsIntermediateArray_over2 =
        checkApplyAvoidsIntermediateArray_examples("over2"):
            "  def meth1: List[Object] = List[Object](\"1\", \"2\", \"3\", \"4\", \"5\", \"6\", \"7\", List[Object]())\n        |  def meth2: List[Object] = List(wrapRefArray(Array[Object](\"1\", \"2\", \"3\", \"4\", \"5\", \"6\", \"7\", Nil))*)\n      ".stripMargin

    @Test def testListApplyAvoidsIntermediateArray_over3 =
        checkApplyAvoidsIntermediateArray_examples("over3"):
            "  def meth1: List[Object] = List[Object](\"1\", \"2\", \"3\", \"4\", \"5\", \"6\", List[Object](\"7\"))\n        |  def meth2: List[Object] = new ::(\"1\", new ::(\"2\", new ::(\"3\", new ::(\"4\", new ::(\"5\", new ::(\"6\", new ::(List(wrapRefArray(Array[Object](\"7\"))*), Nil)))))))\n      ".stripMargin

    @Test def testListApplyAvoidsIntermediateArray_over4 =
        checkApplyAvoidsIntermediateArray_examples("over4"):
            "  def meth1: List[Object] = List[Object](\"1\", \"2\", \"3\", \"4\", \"5\", List[Object](\"6\", \"7\"))\n        |  def meth2: List[Object] = new ::(\"1\", new ::(\"2\", new ::(\"3\", new ::(\"4\", new ::(\"5\", new ::(List(wrapRefArray(Array[Object](\"6\", \"7\"))*), Nil))))))\n      ".stripMargin

    @Test def testListApplyAvoidsIntermediateArray_max5 =
        checkApplyAvoidsIntermediateArray_examples("max5"):
            "  def meth1: List[Object] = List[Object](List[Object](List[Object](List[Object](List[Object](List[Object](List[Object](List[Object]())))))))\n        |  def meth2: List[Object] = new ::(new ::(new ::(new ::(new ::(new ::(new ::(Nil, Nil), Nil), Nil), Nil), Nil), Nil), Nil)\n      ".stripMargin

    @Test def testListApplyAvoidsIntermediateArray_over5 =
        checkApplyAvoidsIntermediateArray_examples("over5"):
            "  def meth1: List[Object] = List[Object](List[Object](List[Object](List[Object](List[Object](List[Object](List[Object](List[Object](List[Object]()))))))))\n        |  def meth2: List[Object] = new ::(new ::(new ::(new ::(new ::(new ::(new ::(List[Object](wrapRefArray(Array[Object](Nil))*), Nil), Nil), Nil), Nil), Nil), Nil), Nil)\n      ".stripMargin

    @Test def testListApplyAvoidsIntermediateArray_max6 =
        checkApplyAvoidsIntermediateArray_examples("max6"):
            "  def meth1: List[Object] = List[Object](\"1\", \"2\", List[Object](\"3\", \"4\", List[Object](List[Object]())))\n        |  def meth2: List[Object] = new ::(\"1\", new ::(\"2\", new ::(new ::(\"3\", new ::(\"4\", new ::(new ::(Nil, Nil), Nil))), Nil)))\n      ".stripMargin

    @Test def testListApplyAvoidsIntermediateArray_over6 =
        checkApplyAvoidsIntermediateArray_examples("over6"):
            "  def meth1: List[Object] = List[Object](\"1\", \"2\", List[Object](\"3\", \"4\", List[Object](\"5\")))\n        |  def meth2: List[Object] = new ::(\"1\", new ::(\"2\", new ::(new ::(\"3\", new ::(\"4\", new ::(new ::(\"5\", Nil), Nil))), Nil)))\n      ".stripMargin

    def checkApplyAvoidsIntermediateArray_examples(name: String)(body: String): Unit =
        checkApplyAvoidsIntermediateArray(s"List_{name}"):
            s"import scala.collection.immutable.{{ ::, Nil }}, scala.runtime.ScalaRunTime.wrapRefArray\n         |class Foo {{\n         |{body}\n         |}}\n      ".stripMargin

    def checkApplyAvoidsIntermediateArray(name: String)(source: String): Unit =
        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn)
            meth1 = getMethod(clsNode, "meth1")
            meth2 = getMethod(clsNode, "meth2")

            instructions1 =
                instructionsFromMethod(meth1).filter:
                    case TypeOp(CHECKCAST, _): False
                    case _: True

            instructions2 =
                instructionsFromMethod(meth2).filter:
                    case TypeOp(CHECKCAST, _): False
                    case _: True

            assert(
                instructions1 == instructions2,
                s"the {name}.apply method\n" + diffInstructions(instructions1, instructions2)
            )
