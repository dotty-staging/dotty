# package dotty.tools.backend.jvm
from .dotty import DottyBytecodeTest
from .org.junit.Assert import *
from .org.junit import Test
from .org.objectweb import asm
from .org.objectweb.asm import *
from .org.objectweb.asm.tree import *
from .org.objectweb.asm import Opcodes
from .org.objectweb.asm.Opcodes import *
from scala.jdk.CollectionConverters import *

class DottyBytecodeTests extends DottyBytecodeTest:
    from .dotty.AsmConverters import *

    @Test def nullChecks =
        source =
            "\n                 |class Foo {\n                 |  def foo(x: AnyRef): Int = {\n                 |    val bool = x == null\n                 |    if (x != null) 1\n                 |    else 0\n                 |  }\n                 |}\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn)
            methodNode = getMethod(clsNode, "foo")
            correctNumberOfNullChecks(2, methodNode.instructions)

    @Test def byNameParameters =
        source =
            "\n                   |class Foo {\n                   |  def byNameParam(str: => String): Unit = {}\n                   |}\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn)
            val methodNode: MethodNode = getMethod(clsNode, "byNameParam")
            assert(methodNode.signature == "(Lscala/Function0<Ljava/lang/String;>;)V")

    @Test def basicTransformNonAnnotated =
        """ This test verifies that simple matches are transformed if possible
            despite no annotation
        """
        source =
            "\n                 |object Foo {\n                 |  def foo(i: Int) = i match {\n                 |    case 2 => println(2)\n                 |    case 1 => println(1)\n                 |    case 0 => println(0)\n                 |  }\n                 |}".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Foo$.class")
            moduleNode = loadClassNode(moduleIn)
            methodNode = getMethod(moduleNode, "foo")
            assert(verifySwitch(methodNode))

    @Test def basicSwitch =
        """ This test verifies that simple matches with `@switch` annotations are
            indeed transformed to a switch
        """
        source =
            "\n                 |object Foo {\n                 |  import scala.annotation.switch\n                 |  def foo(i: Int) = (i: @switch) match {\n                 |    case 2 => println(2)\n                 |    case 1 => println(1)\n                 |    case 0 => println(0)\n                 |  }\n                 |}".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Foo$.class")
            moduleNode = loadClassNode(moduleIn)
            methodNode = getMethod(moduleNode, "foo")
            assert(verifySwitch(methodNode))

    @Test def switchWithAlternatives =
        source =
            "\n        |object Foo {\n        |  import scala.annotation.switch\n        |  def foo(i: Int) = (i: @switch) match {\n        |    case 2 => println(2)\n        |    case 1 | 3 | 5 => println(1)\n        |    case 0 => println(0)\n        |  }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Foo$.class")
            moduleNode = loadClassNode(moduleIn)
            methodNode = getMethod(moduleNode, "foo")
            assert(verifySwitch(methodNode))

    @Test def switchWithGuards =
        source =
            "\n        |object Foo {\n        |  import scala.annotation.switch\n        |  def foo(i: Int, b: Boolean) = (i: @switch) match {\n        |    case 2 => println(3)\n        |    case 1 if b => println(2)\n        |    case 1 => println(1)\n        |    case 0 => println(0)\n        |  }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Foo$.class")
            moduleNode = loadClassNode(moduleIn)
            methodNode = getMethod(moduleNode, "foo")
            assert(verifySwitch(methodNode))

    @Test def switchOnStrings =
        source =
            "\n        |object Foo {\n        |  import scala.annotation.switch\n        |  def foo(s: String) = s match {\n        |    case \"AaAa\" => println(3)\n        |    case \"BBBB\" | \"c\" => println(2)\n        |    case \"D\" | \"E\" => println(1)\n        |    case _ => println(0)\n        |  }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Foo$.class")
            moduleNode = loadClassNode(moduleIn)
            methodNode = getMethod(moduleNode, "foo")
            assert(verifySwitch(methodNode))

    @Test def switchOnUnionOfInts =
        source =
            "\n        |object Foo {\n        |  def foo(x: 1 | 2 | 3 | 4 | 5) = x match {\n        |    case 1 => println(3)\n        |    case 2 | 3 => println(2)\n        |    case 4 => println(1)\n        |    case 5 => println(0)\n        |  }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Foo$.class")
            moduleNode = loadClassNode(moduleIn)
            methodNode = getMethod(moduleNode, "foo")
            assert(verifySwitch(methodNode))

    @Test def switchOnUnionOfStrings =
        source =
            "\n        |object Foo {\n        |  def foo(s: \"one\" | \"two\" | \"three\" | \"four\" | \"five\") = s match {\n        |    case \"one\" => println(3)\n        |    case \"two\" | \"three\" => println(2)\n        |    case \"four\" | \"five\" => println(1)\n        |    case _ => println(0)\n        |  }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Foo$.class")
            moduleNode = loadClassNode(moduleIn)
            methodNode = getMethod(moduleNode, "foo")
            assert(verifySwitch(methodNode))

    @Test def switchOnUnionOfChars =
        source =
            "\n        |object Foo {\n        |  def foo(ch: 'a' | 'b' | 'c' | 'd' | 'e'): Int = ch match {\n        |    case 'a' => 1\n        |    case 'b' => 2\n        |    case 'c' => 3\n        |    case 'd' => 4\n        |    case 'e' => 5\n        |  }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Foo$.class")
            moduleNode = loadClassNode(moduleIn)
            methodNode = getMethod(moduleNode, "foo")
            assert(verifySwitch(methodNode))

    @Test def switchOnUnionOfIntSingletons =
        source =
            "\n        |object Foo {\n        |  final val One = 1\n        |  final val Two = 2\n        |  final val Three = 3\n        |  final val Four = 4\n        |  final val Five = 5\n        |  type Values = One.type | Two.type | Three.type | Four.type | Five.type\n        |\n        |  def foo(s: Values) = s match {\n        |    case One => println(3)\n        |    case Two | Three => println(2)\n        |    case Four => println(1)\n        |    case Five => println(0)\n        |  }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Foo$.class")
            moduleNode = loadClassNode(moduleIn)
            methodNode = getMethod(moduleNode, "foo")
            assert(verifySwitch(methodNode))

    @Test def switchOnUnionOfStringSingletons =
        source =
            "\n        |object Foo {\n        |  final val One = \"one\"\n        |  final val Two = \"two\"\n        |  final val Three = \"three\"\n        |  final val Four = \"four\"\n        |  final val Five = \"five\"\n        |  type Values = One.type | Two.type | Three.type | Four.type | Five.type\n        |\n        |  def foo(s: Values) = s match {\n        |    case One => println(3)\n        |    case Two | Three => println(2)\n        |    case Four => println(1)\n        |    case Five => println(0)\n        |  }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Foo$.class")
            moduleNode = loadClassNode(moduleIn)
            methodNode = getMethod(moduleNode, "foo")
            assert(verifySwitch(methodNode))

    @Test def matchWithDefaultNoThrowMatchError =
        source =
            "class Test {\n        |  def test(s: String) = s match {\n        |    case \"Hello\" => 1\n        |    case _       => 2\n        |  }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            method = getMethod(clsNode, "test")

            throwMatchError =
                instructionsFromMethod(method).exists:
                    case Op(Opcodes.ATHROW): True
                    case _: False

            assertFalse(throwMatchError)

    @Test def failTransform =
        source =
            "\n                 |object Foo {\n                 |  import scala.annotation.switch\n                 |  def foo(i: Any) = (i: @switch) match {\n                 |    case x: String => println(\"string!\")\n                 |    case x :: xs   => println(\"list!\")\n                 |  }\n                 |}".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Foo$.class")
            moduleNode = loadClassNode(moduleIn)
            methodNode = getMethod(moduleNode, "foo")
            assert(verifySwitch(methodNode, shouldFail = True))

    @Test def multidimArraysFromOfDim =
        """ Make sure that creating multidim arrays reduces to "multinewarray"
            instruction
        """
        source =
            "\n                 |object Arr {\n                 |  def arr = Array.ofDim[Int](2, 1)\n                 |}".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Arr$.class")
            moduleNode = loadClassNode(moduleIn)
            method = getMethod(moduleNode, "arr")

            hadCorrectInstr =
                instructionsFromMethod(method).collect:
                    case NewArray(op, _, dims) as x if op == Opcode.multianewarray and dims == 2: x
                .length > 0

            assert(
                hadCorrectInstr,
                "Did not contain \"multianewarray\" instruction in:\n" + instructionsFromMethod(method).mkString("\n")
            )

    @Test def arraysFromOfDim =
        source =
            "\n                 |object Arr {\n                 |  def arr1 = Array.ofDim[Int](2)\n                 |  def arr2 = Array.ofDim[Unit](2)\n                 |  def arr3 = Array.ofDim[String](2)\n                 |  def arr4 = Array.ofDim[Map[String, String]](2)\n                 |}".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Arr$.class")
            moduleNode = loadClassNode(moduleIn)
            arr1 = getMethod(moduleNode, "arr1")
            arr2 = getMethod(moduleNode, "arr2")
            arr3 = getMethod(moduleNode, "arr3")

            arr1CorrectInstr =
                instructionsFromMethod(arr1).collect:
                    case IntOp(op, oprnd) as x if op == Opcode.newarray and oprnd == Opcode.int: x
                .length > 0

            assert(
                arr1CorrectInstr,
                "Did not contain \"multianewarray\" instruction in:\n" + instructionsFromMethod(arr1).mkString("\n")
            )

            arr2CorrectInstr =
                instructionsFromMethod(arr2).collect:
                    case TypeOp(op, oprnd) as x if op == Opcode.anewarray and oprnd == Opcode.boxedUnit: x
                .length > 0

            assert(
                arr2CorrectInstr,
                "arr2 bytecode did not contain correct `anewarray` instruction:\n" + instructionsFromMethod(arr2) `mkString` ("\n")
            )

            arr3CorrectInstr =
                instructionsFromMethod(arr3).collect:
                    case TypeOp(op, oprnd) as x if op == Opcode.anewarray and oprnd == Opcode.javaString: x
                .length > 0

            assert(
                arr3CorrectInstr,
                "arr3 bytecode did not contain correct `anewarray` instruction:\n" + instructionsFromMethod(arr3).mkString("\n")
            )

    @Test def arraysFromDimAndFromNewEqual =
        source =
            "\n                 |object Arr {\n                 |  def arr1 = Array.ofDim[Int](2)\n                 |  def arr2 = new Array[Int](2)\n                 |}".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Arr$.class")
            moduleNode = loadClassNode(moduleIn)
            arr1 = getMethod(moduleNode, "arr1")
            arr2 = getMethod(moduleNode, "arr2")
            # First two instructions of `arr1` fetch the static reference to `Array`
            instructions1 = instructionsFromMethod(arr1).drop(2)
            instructions2 = instructionsFromMethod(arr2)
            assert(
                instructions1 == instructions2,
                "Creating arrays using `Array.ofDim[Int](2)` did not equal bytecode for `new Array[Int](2)`\n" + diffInstructions(instructions1, instructions2)
            )

    @Test def dontWrapArraysInJavaVarargs =
        """ Verifies that arrays are not unnecessarily wrapped when passed to Java varargs methods"""
        source =
            "\n        |import java.nio.file.*\n        |class Test {\n        |  def test(xs: Array[String]) = {\n        |     val p4 = Paths.get(\"Hello\", xs*)\n        |  }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Test.class")
            moduleNode = loadClassNode(moduleIn)
            method = getMethod(moduleNode, "test")

            arrayWrapped =
                instructionsFromMethod(method).exists:
                    case (inv: Invoke): inv.name.contains("wrapRefArray")
                    case _: False

            assert(not arrayWrapped, "Arrays should not be wrapped when passed to a Java varargs method\n")

    @Test def efficientTryCases =
        source =
            "\n        |class Test {\n        |  def test =\n        |    try print(\"foo\")\n        |    catch {\n        |      case _: scala.runtime.NonLocalReturnControl[_] => ()\n        |    }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Test.class")
            moduleNode = loadClassNode(moduleIn)
            method = getMethod(moduleNode, "test")

            hasInstanceof =
                instructionsFromMethod(method).exists:
                    case TypeOp(Opcodes.INSTANCEOF, _): True
                    case _: False

            assert(not hasInstanceof, "Try case should not issue INSTANCEOF opcode\n")

    @Test def noBoxingInSyntheticEquals =
        source =
            "\n        |case class Case(x: Long)\n        |class Value(val x: Long) extends AnyVal\n      ".stripMargin

        checkBCode(source): dir =>
            for (clsName, methodName) in List(("Case", "equals"), ("Value$", "equals$extension")):
                moduleIn = lookupClass(dir, s"{clsName}.class")
                moduleNode = loadClassNode(moduleIn)
                equalsMethod = getMethod(moduleNode, methodName)

                callsEquals =
                    instructionsFromMethod(equalsMethod).exists:
                        case Invoke(_, _, "equals", _, _) as i: True
                        case i: False

                assert(
                    not callsEquals,
                    s"equals method should not be called in the definition of {clsName}#{methodName}\n"
                )

    # See #4430
    @Test def javaBridgesAreNotVisible =
        source =
            "\n        |class Test {\n        |  def test = (new java.lang.StringBuilder()).append(Array[Char](), 0, 0)\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            # We check the method call signature to make sure we don't call a Java bridge
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            testMethod = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(testMethod)

            containsExpectedCall =
                instructions.exists:
                    case Invoke(_, "java/lang/StringBuilder", "append", "([CII)Ljava/lang/StringBuilder;", _): True
                    case _: False

            assertTrue(containsExpectedCall)

    @Test def partialFunctions =
        source =
            "object Foo {\n        |  def magic(x: Int) = x\n        |  val foo: PartialFunction[Int, Int] = { case x => magic(x) }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            # We test that the anonymous class generated for the partial function
            # holds the method implementations and does not use forwarders
            clsIn = lookupClass(dir, "Foo$$anon$1.class")
            clsNode = loadClassNode(clsIn)
            applyOrElse = getMethod(clsNode, "applyOrElse")
            instructions = instructionsFromMethod(applyOrElse)

            callMagic =
                instructions.exists:
                    case Invoke(_, _, "magic", _, _): True
                    case _: False

            assertTrue(callMagic)

    @Test def i4172 =
        source =
            "class Test {\n        |  inline def foo(first: Int*)(second: String = \"\") = {}\n        |\n        |  def test = {\n        |    foo(1)()\n        |  }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Test.class")
            moduleNode = loadClassNode(moduleIn)
            method = getMethod(moduleNode, "test")

            fooInvoke =
                instructionsFromMethod(method).exists:
                    case (inv: Invoke): inv.name == "foo"
                    case _: False

            assert(not fooInvoke, "foo should not be called\n")

    @Test def returnThrowInPatternMatch =
        source =
            "class Test {\n        |  def test(a: Any): Int = {\n        |    a match {\n        |      case _: Test => ???\n        |    }\n        |  }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, "Test.class")
            moduleNode = loadClassNode(moduleIn)
            method = getMethod(moduleNode, "test")
            instructions = instructionsFromMethod(method)

            hasReturn =
                instructions.exists:
                    case Op(Opcodes.RETURN): True
                    case _: False

            assertFalse(hasReturn)

    @Test def i5090 =
        """ Test that type lambda applications are properly dealias"""
        source =
            "class Test {\n        |  type T[X] = X\n        |\n        |  def test(i: T[Int]): T[Int] = i\n        |  def ref(i: Int): Int = i\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            test = getMethod(clsNode, "test")
            ref = getMethod(clsNode, "ref")
            testInstructions = instructionsFromMethod(test)
            refInstructions = instructionsFromMethod(ref)
            assert(
                testInstructions == refInstructions,
                "`T[Int]` was not properly dealias" + diffInstructions(testInstructions, refInstructions)
            )

    @Test def i5191 =
        """ Test that the receiver of a call to a method with varargs is not unnecessarily lifted"""
        source =
            "class Test {\n        |  def foo(args: String*): String = \"\"\n        |  def self = this\n        |\n        |  def test = self.foo()\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            method = getMethod(clsNode, "test")

            liftReceiver =
                instructionsFromMethod(method).exists:
                    case VarOp(Opcodes.ASTORE, _): True  # receiver lifted in local val
                    case _: False

            assertFalse("Receiver of a call to a method with varargs is unnecessarily lifted", liftReceiver)

    @Test def i5340 =
        """ Test that the size of the lazy val initialiazer is under a certain threshold

            - Fix to #5340 reduced the size from 39 instructions to 34
            - Fix to #505  reduced the size from 34 instructions to 32
        """
        source =
            "class Test {\n        |  def test = {\n        |    lazy val x = 1\n        |    x\n        |  }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            method = getMethod(clsNode, "x$lzyINIT1$1")
            assertEquals(32, instructionsFromMethod(method).size)

    @Test def i505 =
        """ Test that synchronize blocks don't box"""
        source = "class Test {\n        |  def test: Int = synchronized(1)\n        |}\n      ".stripMargin
        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            method = getMethod(clsNode, "test")

            doBox =
                instructionsFromMethod(method).exists:
                    case Invoke(_, _, name, _, _): name == "boxToInteger" or name == "unboxToInt"
                    case _: False

            assertFalse(doBox)

    @Test def lazyFields =
        """ Test that the size of lazy field accesors is under a certain threshold"""
        sourceUnsafe =
            "import scala.annotation.threadUnsafe\n        |\n        |class Test {\n        |  @threadUnsafe lazy val test = 1\n        |}\n      ".stripMargin

        sourceSafe = "class Test {\n        |  lazy val test = 1\n        |}\n      ".stripMargin
        checkBCode(sourceUnsafe): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            method = getMethod(clsNode, "test")
            assertEquals(14, instructionsFromMethod(method).size)
        checkBCode(sourceSafe): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            method = getMethod(clsNode, "test")
            assertEquals(23, instructionsFromMethod(method).size)

    # Test that vals in traits cause appropriate `releaseFence()` calls to be emitted.

    private def checkReleaseFence(releaseFenceExpected: Boolean, outputClassName: String, source: String): Unit =
        checkBCode(source): dir =>
            clsIn = lookupClass(dir, outputClassName)
            clsNode = loadClassNode(clsIn)
            method = getMethod(clsNode, "<init>")

            hasReleaseFence =
                instructionsFromMethod(method).exists:
                    case Invoke(_, _, "releaseFence", _, _): True
                    case _: False

            assertEquals(source, releaseFenceExpected, hasReleaseFence)

    @Test def testInsertReleaseFence(): Unit =
        # An empty trait does not cause a releaseFence.
        checkReleaseFence(
            False,
            "Bar.class",
            "trait Foo {\n        |}\n        |class Bar extends Foo\n      ".stripMargin
        )
        # A val in a class does not cause a releaseFence.
        checkReleaseFence(
            False,
            "Bar.class",
            "trait Foo {\n        |}\n        |class Bar extends Foo {\n        |  val x: Int = 5\n        |}\n      ".stripMargin
        )
        # A val in a trait causes a releaseFence.
        checkReleaseFence(
            True,
            "Bar.class",
            "trait Foo {\n        |  val x: Int = 5\n        |}\n        |class Bar extends Foo\n      ".stripMargin
        )
        # The presence of a var in the trait does not invalidate the need for a releaseFence.
        # Also, indirect mixin.
        checkReleaseFence(
            True,
            "Bar.class",
            "trait Parent {\n        |  val x: Int = 5\n        |  var y: Int = 6\n        |}\n        |trait Foo extends Parent\n        |class Bar extends Foo\n      ".stripMargin
        )
        # The presence of a var in the class does not invalidate the need for a releaseFence.
        checkReleaseFence(
            True,
            "Bar.class",
            "trait Foo {\n        |  val x: Int = 5\n        |}\n        |class Bar extends Foo {\n        |  var y: Int = 6\n        |}\n      ".stripMargin
        )
        # When inheriting trait vals through a superclass, no releaseFence is inserted.
        checkReleaseFence(
            False,
            "Bar.class",
            "trait Parent {\n        |  val x: Int = 5\n        |  var y: Int = 6\n        |}\n        |class Foo extends Parent // releaseFence in Foo, but not in Bar\n        |class Bar extends Foo\n      ".stripMargin
        )
        # Various other stuff that do not cause a releaseFence.
        checkReleaseFence(
            False,
            "Bar.class",
            "trait Foo {\n        |  var w: Int = 1\n        |  final val x = 2\n        |  def y: Int = 3\n        |  lazy val z: Int = 4\n        |\n        |  def add(a: Int, b: Int): Int = a + b\n        |}\n        |class Bar extends Foo\n      ".stripMargin
        )

    # Test that objects compile to *final* classes.

    private def checkFinalClass(outputClassName: String, source: String) =
        checkBCode(source): dir =>
            moduleIn = lookupClass(dir, outputClassName)
            moduleNode = loadClassNode(moduleIn)
            assert((moduleNode.access & Opcodes.ACC_FINAL) != 0)

    @Test def objectsAreFinal = checkFinalClass("Foo$.class", "object Foo")

    @Test def objectsInClassAreFinal =
        checkFinalClass(
            "Test$Foo$.class",
            "class Test {\n        |  object Foo\n        |}\n      ".stripMargin
        )

    @Test def objectsInObjsAreFinal =
        checkFinalClass(
            "Test$Foo$.class",
            "object Test {\n        |  object Foo\n        |}\n      ".stripMargin
        )

    @Test def objectsInObjDefAreFinal =
        checkFinalClass(
            "Test$Foo$2$.class",
            "\n        |object Test {\n        |  def bar() = {\n        |    object Foo\n        |  }\n        |}\n      ".stripMargin
        )

    @Test def objectsInClassDefAreFinal =
        checkFinalClass(
            "Test$Foo$2$.class",
            "\n        |class Test {\n        |  def bar() = {\n        |    object Foo\n        |  }\n        |}\n      ".stripMargin
        )

    @Test def objectsInObjValAreFinal =
        checkFinalClass(
            "Test$Foo$2$.class",
            "\n        |class Test {\n        |  val bar = {\n        |    object Foo\n        |  }\n        |}\n      ".stripMargin
        )

    @Test def i5750 =
        source =
            "class Test {\n        |  def foo: String = \"\"\n        |  def test(cond: Boolean): Int = {\n        |    if (cond) foo\n        |    1\n        |  }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            method = getMethod(clsNode, "test")

            boxUnit =
                instructionsFromMethod(method).exists:
                    case Field(Opcodes.GETSTATIC, "scala/runtime/BoxedUnit", _, _): True
                    case _: False

            assertFalse(boxUnit)

    @Test def i3271 =
        source =
            "class Test {\n        |  def test = {\n        |    var x = 0\n        |    while(x <= 5) {\n        |      println(x)\n        |      x += 1\n        |    }\n        |  }\n        |}\n      ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            method = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(method)

            expected =
                List(
                    Op(Opcodes.ICONST_0),
                    VarOp(Opcodes.ISTORE, 1),
                    Label(2),
                    FrameEntry(1, List(1), List()),
                    VarOp(Opcodes.ILOAD, 1),
                    Op(Opcodes.ICONST_5),
                    Jump(Opcodes.IF_ICMPGT, Label(13)),
                    Field(Opcodes.GETSTATIC, "scala/Predef$", "MODULE$", "Lscala/Predef$;"),
                    VarOp(Opcodes.ILOAD, 1),
                    Invoke(Opcodes.INVOKESTATIC, "scala/runtime/BoxesRunTime", "boxToInteger", "(I)Ljava/lang/Integer;", False),
                    Invoke(Opcodes.INVOKEVIRTUAL, "scala/Predef$", "println", "(Ljava/lang/Object;)V", False),
                    Incr(Opcodes.IINC, 1, 1),
                    Jump(Opcodes.GOTO, Label(2)),
                    Label(13),
                    FrameEntry(3, List(), List()),
                    Op(Opcodes.RETURN)
                )

            assert(
                instructions == expected,
                "`test` was not properly generated\n" + diffInstructions(instructions, expected)
            )

    @Test def i5924b =
        source =
            "|import scala.annotation.static\n         |trait Base\n         |\n         |object Base {\n         |  @static val x = 10\n         |  @static final val y = 10\n         |  @static def f: Int = 30\n         |}\n      ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Base.class")
            clsNode = loadClassNode(clsIn)
            f = getMethod(clsNode, "f")
            x = getField(clsNode, "x")
            y = getField(clsNode, "y")
            assert((f.access & Opcodes.ACC_STATIC) != 0)
            List(x, y).foreach: node =>
                assert((node.access & Opcodes.ACC_STATIC) != 0)
                assert((node.access & Opcodes.ACC_FINAL) != 0)

    @Test def i5924c =
        source =
            "|import scala.annotation.static\n         |class Base\n         |\n         |object Base {\n         |  @static val x = 10\n         |  @static final val y = 10\n         |  @static var a = 10\n         |  @static final var b = 10\n         |  @static def f: Int = 30\n         |}\n      ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Base.class")
            clsNode = loadClassNode(clsIn)
            f = getMethod(clsNode, "f")
            x = getField(clsNode, "x")
            y = getField(clsNode, "y")
            a = getField(clsNode, "a")
            b = getField(clsNode, "b")
            assert((f.access & Opcodes.ACC_STATIC) != 0)
            List(x, y).foreach: node =>
                assert((node.access & Opcodes.ACC_STATIC) != 0)
                assert((node.access & Opcodes.ACC_FINAL) != 0)
            List(a, b).foreach(node => assert((node.access & Opcodes.ACC_STATIC) != 0))

    @Test def stableNames =
        sourceA =
            "|class A {\n         |  def a1[T: Ordering]: Unit = {}\n         |  def a2[T: Ordering]: Unit = {}\n         |}\n      ".stripMargin

        sourceB =
            "|class B {\n         |  def b1[T: Ordering]: Unit = {}\n         |  def b2[T: Ordering]: Unit = {}\n         |}\n      ".stripMargin

        checkBCode(List(sourceA, sourceB)): dir =>
            clsNodeA = loadClassNode(lookupClass(dir, "A.class"), skipDebugInfo = False)
            clsNodeB = loadClassNode(lookupClass(dir, "B.class"), skipDebugInfo = False)
            a1 = getMethod(clsNodeA, "a1")
            a2 = getMethod(clsNodeA, "a2")
            b1 = getMethod(clsNodeB, "b1")
            b2 = getMethod(clsNodeB, "b2")

            def assertParamName(mn: MethodNode, expectedName: String) =
                actualName = mn.localVariables.get(1).name
                assert(
                    actualName == expectedName,
                    s"Method {mn.name} has parameter {actualName} but expected {expectedName}"
                )

            # Each definition should get the same names since there's no possible clashes.
            assertParamName(a1, "evidence$1")
            assertParamName(a2, "evidence$1")
            assertParamName(b1, "evidence$1")
            assertParamName(b2, "evidence$1")

    @Test def t9179(): Unit =  # wrong local variable table for methods containing while loops
        code =
            "class C {\n        |  def t(): Unit = {\n        |    var x = \"\"\n        |    while (x != null) {\n        |      foo()\n        |      x = null\n        |    }\n        |    bar()\n        |  }\n        |  def foo(): Unit = ()\n        |  def bar(): Unit = ()\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            c = loadClassNode(lookupClass(dir, "C.class"), skipDebugInfo = False)
            t = getMethod(c, "t")
            instructions = instructionsFromMethod(t)
            isFrameLine = (x: Instruction) => x.isInstanceOf[FrameEntry] or x.isInstanceOf[LineNumber]
            # TODO: The same test in scalac uses different labels because their LineNumberTable isn't the same as ours,
            # this should be investigated.
            assertSameCode(
                instructions.filterNot(isFrameLine),
                List(Label(0), Ldc(LDC, ""), VarOp(ASTORE, 1), Label(5), VarOp(ALOAD, 1), Jump(IFNULL, Label(19)), Label(10), VarOp(ALOAD, 0), Invoke(INVOKEVIRTUAL, "C", "foo", "()V", False), Label(14), Op(ACONST_NULL), VarOp(ASTORE, 1), Jump(GOTO, Label(5)), Label(19), VarOp(ALOAD, 0), Invoke(INVOKEVIRTUAL, "C", "bar", "()V", False), Op(RETURN), Label(25))
            )

            labels =
                instructions.collect:
                    case (l: Label): l

            x = convertMethod(t).localVars.find(_.name == "x").get
            assertEquals(x.start, labels(1))
            assertEquals(x.end, labels(5))

    @Test def i14773TailRecReuseParamSlots(): Unit =
        source =
            s"class Foo {{\n         |  @scala.annotation.tailrec // explicit @tailrec here\n         |  final def fact(n: Int, acc: Int): Int =\n         |    if n == 0 then acc\n         |    else fact(n - 1, acc * n)\n         |}}\n         |\n         |class IntList(head: Int, tail: IntList | Null) {{\n         |  // implicit @tailrec\n         |  final def sum(acc: Int): Int =\n         |    val t = tail\n         |    if t == null then acc + head\n         |    else t.sum(acc + head)\n         |}}\n         ".stripMargin

        checkBCode(source): dir =>
            # The mutable local vars for n and acc reuse the slots of the params n and acc

            fooClass = loadClassNode(lookupClass(dir, "Foo.class"))
            factMeth = getMethod(fooClass, "fact")
            assertSameCode(
                factMeth,
                List(Label(0), VarOp(ILOAD, 1), Op(ICONST_0), Jump(IF_ICMPNE, Label(7)), VarOp(ILOAD, 2), Op(IRETURN), Label(7), VarOp(ILOAD, 1), Op(ICONST_1), Op(ISUB), VarOp(ISTORE, 3), VarOp(ILOAD, 2), VarOp(ILOAD, 1), Op(IMUL), VarOp(ISTORE, 4), VarOp(ILOAD, 3), VarOp(ISTORE, 1), VarOp(ILOAD, 4), VarOp(ISTORE, 2), Jump(GOTO, Label(0)))
            )
            # The mutable local vars for this and acc reuse the slots of `this` and of the param acc

            intListClass = loadClassNode(lookupClass(dir, "IntList.class"))
            sumMeth = getMethod(intListClass, "sum")
            assertSameCode(
                sumMeth,
                List(Label(0), VarOp(ALOAD, 0), Field(GETFIELD, "IntList", "tail", "LIntList;"), VarOp(ASTORE, 2), VarOp(ALOAD, 2), Jump(IFNONNULL, Label(12)), VarOp(ILOAD, 1), VarOp(ALOAD, 0), Field(GETFIELD, "IntList", "head", "I"), Op(IADD), Op(IRETURN), Label(12), VarOp(ALOAD, 2), VarOp(ASTORE, 3), VarOp(ILOAD, 1), VarOp(ALOAD, 0), Field(GETFIELD, "IntList", "head", "I"), Op(IADD), VarOp(ISTORE, 4), VarOp(ALOAD, 3), VarOp(ASTORE, 0), VarOp(ILOAD, 4), VarOp(ISTORE, 1), Jump(GOTO, Label(0)))
            )

    @Test def patmatControlFlow(): Unit =
        source =
            s"class Foo {{\n         |  def m1(xs: List[Int]): Int = xs match\n         |    case x :: xr => x\n         |    case Nil     => 20\n         |\n         |  def m2(xs: List[Int]): Int = xs match\n         |    case (1 | 2) :: xr => 10\n         |    case x :: xr => x\n         |    case _ => 20\n         |}}\n         ".stripMargin

        checkBCode(source): dir =>
            fooClass = loadClassNode(lookupClass(dir, "Foo.class"))
            # ---------------

            m1Meth = getMethod(fooClass, "m1")
            assertSameCode(
                m1Meth,
                List(VarOp(ALOAD, 1), VarOp(ASTORE, 2), VarOp(ALOAD, 2), TypeOp(INSTANCEOF, "scala/collection/immutable/$colon$colon"), Jump(IFEQ, Label(19)), VarOp(ALOAD, 2), TypeOp(CHECKCAST, "scala/collection/immutable/$colon$colon"), VarOp(ASTORE, 3), VarOp(ALOAD, 3), Invoke(INVOKEVIRTUAL, "scala/collection/immutable/$colon$colon", "next", "()Lscala/collection/immutable/List;", False), VarOp(ASTORE, 4), VarOp(ALOAD, 3), Invoke(INVOKEVIRTUAL, "scala/collection/immutable/$colon$colon", "head", "()Ljava/lang/Object;", False), Invoke(INVOKESTATIC, "scala/runtime/BoxesRunTime", "unboxToInt", "(Ljava/lang/Object;)I", False), VarOp(ISTORE, 5), VarOp(ALOAD, 4), VarOp(ASTORE, 6), VarOp(ILOAD, 5), Op(IRETURN), Label(19), IntOp(BIPUSH, 20), Op(IRETURN))
            )
            # ---------------

            m2Meth = getMethod(fooClass, "m2")
            assertSameCode(
                m2Meth,
                List(VarOp(ALOAD, 1), VarOp(ASTORE, 2), VarOp(ALOAD, 2), TypeOp(INSTANCEOF, "scala/collection/immutable/$colon$colon"), Jump(IFEQ, Label(42)), VarOp(ALOAD, 2), TypeOp(CHECKCAST, "scala/collection/immutable/$colon$colon"), VarOp(ASTORE, 3), VarOp(ALOAD, 3), Invoke(INVOKEVIRTUAL, "scala/collection/immutable/$colon$colon", "head", "()Ljava/lang/Object;", False), Invoke(INVOKESTATIC, "scala/runtime/BoxesRunTime", "unboxToInt", "(Ljava/lang/Object;)I", False), VarOp(ISTORE, 4), VarOp(ALOAD, 3), Invoke(INVOKEVIRTUAL, "scala/collection/immutable/$colon$colon", "next", "()Lscala/collection/immutable/List;", False), VarOp(ASTORE, 5), Op(ICONST_1), VarOp(ILOAD, 4), Jump(IF_ICMPNE, Label(19)), Jump(GOTO, Label(28)), Label(19), Op(ICONST_2), VarOp(ILOAD, 4), Jump(IF_ICMPNE, Label(25)), Jump(GOTO, Label(28)), Label(25), Jump(GOTO, Label(34)), Label(28), VarOp(ALOAD, 5), VarOp(ASTORE, 6), IntOp(BIPUSH, 10), Op(IRETURN), Label(34), VarOp(ILOAD, 4), VarOp(ISTORE, 7), VarOp(ALOAD, 5), VarOp(ASTORE, 8), VarOp(ILOAD, 7), Op(IRETURN), Label(42), IntOp(BIPUSH, 20), Op(IRETURN))
            )

    @Test def switchControlFlow(): Unit =
        source =
            s"import scala.annotation.switch\n         |\n         |class Foo {{\n         |  def m1(x: Int): Int = (x: @switch) match\n         |    case 1 => 10\n         |    case 7 => 20\n         |    case 8 => 30\n         |    case 9 => 40\n         |    case _ => x\n         |\n         |  def m2(x: Int): Int = (x: @switch) match\n         |    case (1 | 2) => 10\n         |    case 7       => 20\n         |    case 8       => 30\n         |    case c if c > 100 => 20\n         |}}\n         ".stripMargin

        checkBCode(source): dir =>
            fooClass = loadClassNode(lookupClass(dir, "Foo.class"))
            # ---------------

            m1Meth = getMethod(fooClass, "m1")
            assertSameCode(
                m1Meth,
                List(VarOp(ILOAD, 1), VarOp(ISTORE, 2), VarOp(ILOAD, 2), LookupSwitch(LOOKUPSWITCH, Label(20), List(1, 7, 8, 9), List(Label(4), Label(8), Label(12), Label(16))), Label(4), IntOp(BIPUSH, 10), Op(IRETURN), Label(8), IntOp(BIPUSH, 20), Op(IRETURN), Label(12), IntOp(BIPUSH, 30), Op(IRETURN), Label(16), IntOp(BIPUSH, 40), Op(IRETURN), Label(20), VarOp(ILOAD, 1), Op(IRETURN))
            )
            # ---------------

            m2Meth = getMethod(fooClass, "m2")
            assertSameCode(
                m2Meth,
                List(VarOp(ILOAD, 1), VarOp(ISTORE, 2), VarOp(ILOAD, 2), LookupSwitch(LOOKUPSWITCH, Label(16), List(1, 2, 7, 8), List(Label(4), Label(4), Label(8), Label(12))), Label(4), IntOp(BIPUSH, 10), Op(IRETURN), Label(8), IntOp(BIPUSH, 20), Op(IRETURN), Label(12), IntOp(BIPUSH, 30), Op(IRETURN), Label(16), VarOp(ILOAD, 2), VarOp(ISTORE, 3), VarOp(ILOAD, 3), IntOp(BIPUSH, 100), Jump(IF_ICMPLE, Label(25)), IntOp(BIPUSH, 20), Op(IRETURN), Label(25), TypeOp(NEW, "scala/MatchError"), Op(DUP), VarOp(ILOAD, 2), Invoke(INVOKESTATIC, "scala/runtime/BoxesRunTime", "boxToInteger", "(I)Ljava/lang/Integer;", False), Invoke(INVOKESPECIAL, "scala/MatchError", "<init>", "(Ljava/lang/Object;)V", False), Op(ATHROW))
            )

    @Test def ifThenElseControlFlow(): Unit =
        # This is a test case coming from the Scala.js linker, where in Scala 2 we
        # had to introduce a "useless" `return` to make the bytecode size smaller,
        # measurably increasing performance (!).
        # In dotc, with or without the explicit `return`, the generated code is the same.

        source =
            s"import java.io.Writer\n         |\n         |final class SourceMapWriter(out: Writer) {{\n         |  private val Base64Map =\n         |      \"ABCDEFGHIJKLMNOPQRSTUVWXYZ\" +\n         |      \"abcdefghijklmnopqrstuvwxyz\" +\n         |      \"0123456789+/\"\n         |\n         |  private final val VLQBaseShift = 5\n         |  private final val VLQBase = 1 << VLQBaseShift\n         |  private final val VLQBaseMask = VLQBase - 1\n         |  private final val VLQContinuationBit = VLQBase\n         |\n         |  def entryPoint(value: Int): Unit = writeBase64VLQ(value)\n         |\n         |  private def writeBase64VLQ(value0: Int): Unit = {{\n         |    val signExtended = value0 >> 31\n         |    val value = (((value0 ^ signExtended) - signExtended) << 1) | (signExtended & 1)\n         |    if (value < 26) {{\n         |      out.write('A' + value) // was `return out...`\n         |    }} else {{\n         |      def writeBase64VLQSlowPath(value0: Int): Unit = {{\n         |        var value = value0\n         |        while ({{\n         |        // do {{\n         |          var digit = value & VLQBaseMask\n         |          value = value >>> VLQBaseShift\n         |          if (value != 0)\n         |            digit |= VLQContinuationBit\n         |          out.write(Base64Map.charAt(digit))\n         |        // }} while (\n         |          value != 0\n         |        // )\n         |        }}) ()\n         |      }}\n         |      writeBase64VLQSlowPath(value)\n         |    }}\n         |  }}\n         |}}\n         ".stripMargin

        checkBCode(source): dir =>
            sourceMapWriterClass = loadClassNode(lookupClass(dir, "SourceMapWriter.class"))
            # ---------------

            writeBase64VLQMeth = getMethod(sourceMapWriterClass, "writeBase64VLQ")
            assertSameCode(
                writeBase64VLQMeth,
                List(VarOp(ILOAD, 1), IntOp(BIPUSH, 31), Op(ISHR), VarOp(ISTORE, 2), VarOp(ILOAD, 1), VarOp(ILOAD, 2), Op(IXOR), VarOp(ILOAD, 2), Op(ISUB), Op(ICONST_1), Op(ISHL), VarOp(ILOAD, 2), Op(ICONST_1), Op(IAND), Op(IOR), VarOp(ISTORE, 3), VarOp(ILOAD, 3), IntOp(BIPUSH, 26), Jump(IF_ICMPGE, Label(26)), VarOp(ALOAD, 0), Field(GETFIELD, "SourceMapWriter", "out", "Ljava/io/Writer;"), IntOp(BIPUSH, 65), VarOp(ILOAD, 3), Op(IADD), Invoke(INVOKEVIRTUAL, "java/io/Writer", "write", "(I)V", False), Op(RETURN), Label(26), VarOp(ALOAD, 0), VarOp(ILOAD, 3), Invoke(INVOKESPECIAL, "SourceMapWriter", "writeBase64VLQSlowPath$1", "(I)V", False), Op(RETURN))
            )
            # ---------------

            writeBase64VLQSlowPathMeth = getMethod(sourceMapWriterClass, "writeBase64VLQSlowPath$1")
            assertSameCode(
                writeBase64VLQSlowPathMeth,
                List(VarOp(ILOAD, 1), VarOp(ISTORE, 2), Label(2), VarOp(ILOAD, 2), IntOp(BIPUSH, 31), Op(IAND), VarOp(ISTORE, 3), VarOp(ILOAD, 2), Op(ICONST_5), Op(IUSHR), VarOp(ISTORE, 2), VarOp(ILOAD, 2), Op(ICONST_0), Jump(IF_ICMPEQ, Label(19)), VarOp(ILOAD, 3), IntOp(BIPUSH, 32), Op(IOR), VarOp(ISTORE, 3), Label(19), VarOp(ALOAD, 0), Field(GETFIELD, "SourceMapWriter", "out", "Ljava/io/Writer;"), Field(GETSTATIC, "scala/Char$", "MODULE$", "Lscala/Char$;"), VarOp(ALOAD, 0), Field(GETFIELD, "SourceMapWriter", "Base64Map", "Ljava/lang/String;"), VarOp(ILOAD, 3), Invoke(INVOKEVIRTUAL, "java/lang/String", "charAt", "(I)C", False), Invoke(INVOKEVIRTUAL, "scala/Char$", "char2int", "(C)I", False), Invoke(INVOKEVIRTUAL, "java/io/Writer", "write", "(I)V", False), VarOp(ILOAD, 2), Op(ICONST_0), Jump(IF_ICMPNE, Label(2)), Op(RETURN))
            )

    @Test def getClazz: Unit =
        source =
            "\n                 |class Foo {\n                 |  def sideEffect(): Int = { println(\"hi\"); 1 }\n                 |  def before1: Class[Int] = sideEffect().getClass\n                 |  def before2: Class[Int] = sideEffect().getClass[Int]\n                 |  def after: Class[Int] = { sideEffect(); classOf[Int] }\n                 |}\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn)
            before1 = instructionsFromMethod(getMethod(clsNode, "before1"))
            before2 = instructionsFromMethod(getMethod(clsNode, "before2"))
            after = instructionsFromMethod(getMethod(clsNode, "after"))
            assert(
                before1 == after,
                "`before1` was not translated to the same bytecode as `after`\n" + diffInstructions(before1, after)
            )
            assert(
                before2 == after,
                "`before2` was not translated to the same bytecode as `after`\n" + diffInstructions(before2, after)
            )

    @Test def invocationReceivers(): Unit =
        from .Opcodes import *
        checkBCode(List(invocationReceiversTestCode.definitions("Object"))): dir =>
            c1 = loadClassNode(lookupClass(dir, "C1.class"))
            c2 = loadClassNode(lookupClass(dir, "C2.class"))
            assertSameCode(
                getMethod(c1, "clone"),
                List(VarOp(ALOAD, 0), Invoke(INVOKESTATIC, "T", "clone$", "(LT;)Ljava/lang/Object;", True), Op(ARETURN))
            )
            assertInvoke(getMethod(c1, "f1"), "T", "clone")
            assertInvoke(getMethod(c1, "f2"), "U", "clone")
            assertInvoke(getMethod(c1, "f3"), "C1", "clone")
            assertInvoke(getMethod(c2, "f1"), "T", "clone")
            assertInvoke(getMethod(c2, "f2"), "U", "clone")
            assertInvoke(getMethod(c2, "f3"), "C1", "clone")
        checkBCode(List(invocationReceiversTestCode.definitions("String"))): dir =>
            c1b = loadClassNode(lookupClass(dir, "C1.class"))
            c2b = loadClassNode(lookupClass(dir, "C2.class"))
            tb = loadClassNode(lookupClass(dir, "T.class"))
            ub = loadClassNode(lookupClass(dir, "U.class"))
            def ms(c: ClassNode, n: String) = c.methods.asScala.toList.filter(_.name == n)
            assert(ms(tb, "clone").length == 1)
            assert(ms(ub, "clone").isEmpty)
            val List(c1Clone) = ms(c1b, "clone").filter(_.desc == "()Ljava/lang/Object;")
            assert((c1Clone.access | Opcodes.ACC_BRIDGE) != 0)
            assertSameCode(
                c1Clone,
                List(VarOp(ALOAD, 0), Invoke(INVOKEVIRTUAL, "C1", "clone", "()Ljava/lang/String;", False), Op(ARETURN))
            )

            def iv(m: MethodNode) =
                getInstructions(c1b, "f1").collect:
                    case (i: Invoke): i

            assertSameCode(
                iv(getMethod(c1b, "f1")),
                List(Invoke(INVOKEINTERFACE, "T", "clone", "()Ljava/lang/String;", True))
            )
            assertSameCode(
                iv(getMethod(c1b, "f2")),
                List(Invoke(INVOKEINTERFACE, "T", "clone", "()Ljava/lang/String;", True))
            )
            # invokeinterface T.clone in C1 is OK here because it is not an override of Object.clone (different signature)
            assertSameCode(
                iv(getMethod(c1b, "f3")),
                List(Invoke(INVOKEINTERFACE, "T", "clone", "()Ljava/lang/String;", True))
            )

    @Test def invocationReceiversProtected(): Unit =
        # http://lrytz.github.io/scala-aladdin-bugtracker/displayItem.do%3Fid=455.html / 9954eaf
        # also https://github.com/scala/bug/issues/1430 / 0bea2ab (same but with interfaces)
        aC =
            "package a;\n        |/*package private*/ abstract class A {\n        |  public int f() { return 1; }\n        |  public int t;\n        |}\n      ".stripMargin

        bC = "package a;\n        |public class B extends A { }\n      ".stripMargin
        iC = "package a;\n        |/*package private*/ interface I { int f(); }\n      ".stripMargin
        jC = "package a;\n        |public interface J extends I { }\n      ".stripMargin

        cC =
            "package b\n        |class C {\n        |  def f1(b: a.B) = b.f\n        |  def f2(b: a.B) = { b.t = b.t + 1 }\n        |  def f3(j: a.J) = j.f\n        |}\n      ".stripMargin

        checkBCode(scalaSources = List(cC), javaSources = List(aC, bC, iC, jC)): dir =>
            clsIn = lookupClass(dir.subdirectoryNamed("b"), "C.class")
            c = loadClassNode(clsIn)
            assertInvoke(getMethod(c, "f1"), "a/B", "f")  # receiver needs to be B (A is not accessible in class C, package b)
            assertInvoke(getMethod(c, "f3"), "a/J", "f")  # receiver needs to be J

    @Test def specialInvocationReceivers(): Unit =
        code =
            "class C {\n        |  def f1(a: Array[String]) = a.clone()\n        |  def f2(a: Array[Int]) = a.hashCode()\n        |  def f3(n: Nothing) = n.hashCode()\n        |  def f4(n: Null) = n.toString()\n        |\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            c = loadClassNode(lookupClass(dir, "C.class"))
            assertInvoke(getMethod(c, "f1"), "[Ljava/lang/String;", "clone")  # array descriptor as receiver
            assertInvoke(getMethod(c, "f2"), "java/lang/Object", "hashCode")  # object receiver
            assertInvoke(getMethod(c, "f3"), "java/lang/Object", "hashCode")
            assertInvoke(getMethod(c, "f4"), "java/lang/Object", "toString")

    @Test def simpleTupleExtraction(): Unit =
        code =
            "class C {\n        |  def f1(t: (Int, String)) =\n        |    val (i, s) = t\n        |    i + s.length\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            c = loadClassNode(lookupClass(dir, "C.class"))
            f1 = getMethod(c, "f1")
            assertNoInvoke(f1, "scala/Tuple2$", "apply")  # no Tuple2.apply call

            # no `new` instruction
            hasNew =
                instructionsFromMethod(f1).exists:
                    case Op(Opcodes.NEW): True
                    case _: False

            assertFalse("f1 should not have NEW instruction", hasNew)

    @Test def deprecation(): Unit =
        code =
            "@deprecated\n        |class Test {\n        |  @deprecated\n        |  val v = 0\n        |\n        |  @deprecated\n        |  var x = 0\n        |\n        |  @deprecated(\"do not use this function!\")\n        |  def f(): Unit = ()\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            c = loadClassNode(lookupClass(dir, "Test.class"))
            assert((c.access & Opcodes.ACC_DEPRECATED) != 0)
            assert((getMethod(c, "f").access & Opcodes.ACC_DEPRECATED) != 0)
            assert((getField(c, "v").access & Opcodes.ACC_DEPRECATED) != 0)
            assert((getMethod(c, "v").access & Opcodes.ACC_DEPRECATED) != 0)
            assert((getField(c, "x").access & Opcodes.ACC_DEPRECATED) != 0)
            assert((getMethod(c, "x").access & Opcodes.ACC_DEPRECATED) != 0)
            assert((getMethod(c, "x_$eq").access & Opcodes.ACC_DEPRECATED) != 0)

    @Test def vcElideAllocations =
        source =
            s"class ApproxState(val bits: Int) extends AnyVal\n         |class Foo {{\n         |  val FreshApprox: ApproxState = new ApproxState(4)\n         |  var approx: ApproxState = FreshApprox\n         |  def meth1: Boolean = approx == FreshApprox\n         |  def meth2: Boolean = (new ApproxState(4): ApproxState) == FreshApprox\n         |}}\n         ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn)
            meth1 = getMethod(clsNode, "meth1")
            meth2 = getMethod(clsNode, "meth2")
            instructions1 = instructionsFromMethod(meth1)
            instructions2 = instructionsFromMethod(meth2)
            isFrameLine = (x: Instruction) => x.isInstanceOf[FrameEntry] or x.isInstanceOf[LineNumber]
            # No allocations of ApproxState

            assertSameCode(
                instructions1.filterNot(isFrameLine),
                List(VarOp(ALOAD, 0), Invoke(INVOKEVIRTUAL, "Foo", "approx", "()I", False), VarOp(ALOAD, 0), Invoke(INVOKEVIRTUAL, "Foo", "FreshApprox", "()I", False), Jump(IF_ICMPNE, Label(7)), Op(ICONST_1), Jump(GOTO, Label(10)), Label(7), Op(ICONST_0), Label(10), Op(IRETURN))
            )
            assertSameCode(
                instructions2.filterNot(isFrameLine),
                List(Op(ICONST_4), VarOp(ALOAD, 0), Invoke(INVOKEVIRTUAL, "Foo", "FreshApprox", "()I", False), Jump(IF_ICMPNE, Label(6)), Op(ICONST_1), Jump(GOTO, Label(9)), Label(6), Op(ICONST_0), Label(9), Op(IRETURN))
            )

    @Test def i10835 =
        """ Check that final mutable var accessors are final"""
        source = s"class A {{\n        |  final var x = 1\n        |}}\n        |".stripMargin
        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "A.class")
            clsNode = loadClassNode(clsIn)
            def isFinal(access: Int) = (access & Opcodes.ACC_FINAL) != 0
            field = clsNode.fields.asScala.find(_.name == "x").map(_.access)
            assertTrue("field is not final", field.exists(not isFinal(_)))
            assertTrue("field is private", field.exists(acc => (acc & Opcodes.ACC_PRIVATE) != 0))
            methods = clsNode.methods.asScala
            def methodAccess(name: String) = methods.find(_.name == name).map(_.access)
            assertTrue("getter is final", methodAccess("x").exists(isFinal))
            assertTrue("setter is final", methodAccess("x_$eq").exists(isFinal))

    @Test def i14970 =
        """ Check that erasure if `Int | Nothing` is `int`"""
        source =
            s"class Foo {{\n         |  def foo: Int | Nothing = 1\n         |  def bar: Nothing | Int = 1\n         |}}\n         ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn)

            def testSig(methodName: String, expectedDescriptor: String) =
                descriptor = clsNode.methods.asScala.filter(_.name == methodName).map(_.desc)
                assertEquals(List(expectedDescriptor), descriptor)

            testSig("foo", "()I")
            testSig("bar", "()I")

    @Test def i15535 =
        # primary goal of this test is to check that `LineNumber` have correct numbers
        source =
            "object Main {\n        |  def m(x: Int): Unit = {\n        |    x match {\n        |      case y =>\n        |        println(y)\n        |        println(y)\n        |    }\n        |  }\n        |}\n        ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Main$.class")
            clsNode = loadClassNode(clsIn, skipDebugInfo = False)
            method = getMethod(clsNode, "m")
            instructions = instructionsFromMethod(method).filter(_.isInstanceOf[LineNumber])

            expected =
                List(
                    LineNumber(3, Label(0)),
                    LineNumber(4, Label(5)),
                    #[ case y => ]# LineNumber(5, Label(9)),
                    LineNumber(6, Label(15))
                )

            assertSameCode(instructions, expected)

    @Test def i15535_2 =
        # primary goal of this test is to check that `LineNumber` have correct numbers
        source =
            "object Main {\n        |  def m(x: Matchable): Unit = {\n        |    x match {\n        |      case a if a == 3 =>\n        |        println(a)\n        |        println(a)\n        |      case b: Int =>\n        |        println(b)\n        |        println(b)\n        |      case c @ Left(l) =>\n        |        println(l)\n        |        println(c)\n        |      case d =>\n        |        println(d)\n        |        println(d)\n        |        println(d)\n        |    }\n        |  }\n        |}\n        ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Main$.class")
            clsNode = loadClassNode(clsIn, skipDebugInfo = False)
            method = getMethod(clsNode, "m")
            instructions = instructionsFromMethod(method).filter(_.isInstanceOf[LineNumber])

            expected =
                List(
                    LineNumber(3, Label(0)),
                    LineNumber(4, Label(5)),
                    #[ case a if a == 3 => ]# LineNumber(5, Label(15)),
                    LineNumber(6, Label(20)),
                    LineNumber(7, Label(26)),
                    #[ case b: Int => ]# LineNumber(8, Label(35)),
                    LineNumber(9, Label(41)),
                    LineNumber(10, Label(48)),
                    #[ case c @ Left(l) => ]# LineNumber(11, Label(63)),
                    LineNumber(12, Label(68)),
                    LineNumber(13, Label(74)),
                    #[ case d => ]# LineNumber(14, Label(79)),
                    LineNumber(15, Label(84)),
                    LineNumber(16, Label(89))
                )

            assertSameCode(instructions, expected)

    @Test def i18320(): Unit =
        c1 =
            "class C {\n        |  def m: Unit = {\n        |    val x = 1\n        |  }\n        |}\n        |".stripMargin

        checkBCode(c1): dir =>
            clsIn = lookupClass(dir, "C.class")
            clsNode = loadClassNode(clsIn, skipDebugInfo = False)
            method = getMethod(clsNode, "m")
            instructions = instructionsFromMethod(method).filter(_.isInstanceOf[LineNumber])
            expected = List(LineNumber(3, Label(0)))
            assertSameCode(instructions, expected)

    @Test def i18816 =
        # The primary goal of this test is to check that `LineNumber` have correct numbers
        source =
            "trait Context\n        |\n        |class A(x: Context) extends AnyVal:\n        |  given [T]: Context = x\n        |\n        |  def m1 =\n        |    println(m3)\n        |    def m2 =\n        |      m3 // line 9\n        |    println(m2)\n        |\n        |  def m3(using Context): String = \"\"\n        ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "A$.class")
            clsNode = loadClassNode(clsIn, skipDebugInfo = False)
            method = getMethod(clsNode, "m2$1")
            instructions = instructionsFromMethod(method).filter(_.isInstanceOf[LineNumber])
            # There used to be references to line 7 here
            expected = List(LineNumber(9, Label(0)))
            assertSameCode(instructions, expected)

    @Test def newInPrefixesOfDefaultParam =
        source =
            s"class A:\n         |  def f(x: Int = 1): Int = x\n         |\n         |class Test:\n         | def meth1() = (new A).f()\n         | def meth2() = {{ val a = new A; a.f() }}\n         ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            meth1 = getMethod(clsNode, "meth1")
            meth2 = getMethod(clsNode, "meth2")
            instructions1 = instructionsFromMethod(meth1)
            instructions2 = instructionsFromMethod(meth2)
            assert(
                instructions1 == instructions2,
                "`assert` was not properly inlined in `meth1`\n" + diffInstructions(instructions1, instructions2)
            )

    @Test def newInDependentOfDefaultParam =
        source =
            s"class A:\n         |  def i: Int = 1\n         |\n         |class Test:\n         |  def f(a: A)(x: Int = a.i): Int = x\n         |  def meth1() = f(new A)()\n         |  def meth2() = {{ val a = new A; f(a)() }}\n         ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            meth1 = getMethod(clsNode, "meth1")
            meth2 = getMethod(clsNode, "meth2")
            instructions1 = instructionsFromMethod(meth1)
            instructions2 = instructionsFromMethod(meth2)
            assert(
                instructions1 == instructions2,
                "`assert` was not properly inlined in `meth1`\n" + diffInstructions(instructions1, instructions2)
            )

    @Test def i15098 =
        source =
            "object Main {\n        |  def main(args: Array[String]): Unit = {\n        |    Array(1).foreach { n =>\n        |      val x = 123\n        |      println(n)\n        |    }\n        |  }\n        |}\n        ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Main$.class")
            clsNode = loadClassNode(clsIn, skipDebugInfo = False)
            method = getMethod(clsNode, "main")
            instructions = instructionsFromMethod(method).filter(_.isInstanceOf[LineNumber])
            expected = List(LineNumber(3, Label(0)))
            assertSameCode(instructions, expected)

    @Test def i15098_2 =
        source =
            "object Main {\n        |  def main(args: Array[String]): Unit = {\n        |    Array(1).map { n =>\n        |      val x = 123\n        |      x + n\n        |    }.foreach { n =>\n        |      println(n)\n        |      println(n)\n        |    }\n        |  }\n        |}\n        ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Main$.class")
            clsNode = loadClassNode(clsIn, skipDebugInfo = False)
            method = getMethod(clsNode, "main")
            instructions = instructionsFromMethod(method).filter(_.isInstanceOf[LineNumber])

            expected =
                List(
                    LineNumber(3, Label(0)),
                    LineNumber(6, Label(15)),
                    LineNumber(3, Label(24)),
                    LineNumber(6, Label(27))
                )

            assertSameCode(instructions, expected)

    @Test def deterministicAdditionalImports =
        """Test 'additional' imports are generated in deterministic order
           https://github.com/scala/scala3/issues/20496
        """
        javaSource =
            "interface Actor { default void receive() { } }\n      |interface Timers { default void timers() { } }".stripMargin

        source =
            "abstract class ShardCoordinator extends Actor with Timers\n      |class PersistentShardCoordinator extends ShardCoordinator:\n      |  def foo =\n      |    super.receive()\n      |    super.timers()".stripMargin

        checkBCode(scalaSources = List(source), javaSources = List(javaSource)): dir =>
            clsIn = lookupClass(dir, "PersistentShardCoordinator.class")
            clsNode = loadClassNode(clsIn)
            expected = List("Actor", "Timers")
            assertEquals(expected, clsNode.interfaces.asScala)

    # Test for https://github.com/scala/scala3/issues/24997
    # Automatic untupling should not introduce extra CHECKCAST instructions for unused tuple elements
    @Test def i24997 =
        source =
            "|class Wrapper[A](value: A):\n        |  def use[B](f: A => B): B = f(value)\n        |\n        |class Test:\n        |  def withCase: Int =\n        |    val w = Wrapper((\"42\", \"Answer\"))\n        |    w.use { case (s, _) => s.length }\n        |\n        |  def withoutCase: Int =\n        |    val w = Wrapper((\"42\", \"Answer\"))\n        |    w.use { (s, _) => s.length }\n        |".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)

            # Get instructions for both methods
            def getCheckCastCount(methodPrefix: String): Int =
                clsNode.methods.asScala.filter(_.name.startsWith(methodPrefix)).map: method =>
                    instructionsFromMethod(method).count:
                        case TypeOp(Opcodes.CHECKCAST, _): True
                        case _: False
                .sum

            withCaseCasts = getCheckCastCount("withCase")
            withoutCaseCasts = getCheckCastCount("withoutCase")
            # Both methods should have the same number of CHECKCAST instructions
            # (specifically, they should NOT have extra ones for unused wildcard elements)
            assertEquals(s"withCase should have 1 CHECKCAST", 1, withCaseCasts)
            assertEquals(s"withoutCase should have 1 CHECKCAST", 1, withoutCaseCasts)

    @Test def i24997_placeholder =
        # Regression test for https://github.com/scala/scala3/pull/25085
        # Ensure that placeholder syntax `_ + _` works correctly when tupled.
        # The previous fix accidentally removed the binding for the used synthetic parameters.
        source =
            "|class Test:\n        |  def use(f: ((Int, Int)) => Int): Int = f((1, 2))\n        |\n        |  def test: Int =\n        |    use { _ + _ }\n        |".stripMargin

        checkBCode(source): dir =>
            # The main verification is that it compiles.
            # We can also check that `test` method exists.
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            assert(clsNode.methods.asScala.exists(_.name == "test"))

    @Test def presenceOfGenericSignatures =
        source =
            "|object Test:\n         |  def no0(x: Int): Unit = ()\n         |  def no1(x: Array[Int]): Array[Int] = x\n         |  def no2(x: String): String = x\n         |  def no3(): Array[String] = Array.empty\n         |\n         |  def yes0[A](x: A): A = x\n         |  def yes1[A, B](x: A): B = ???\n         |  def yes2[A](x: Int): Unit = ()\n         |  def yes3[A](x: Array[A]): A = x(0)\n         |\n         |  @scala.annotation.varargs def v(x: String*): String = x(0)\n         |".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test$.class")
            clsNode = loadClassNode(clsIn)
            for noMeth in clsNode.methods.asScala:
                if noMeth.name.startsWith("no"):
                    assert(
                        noMeth.signature == None,
                        s"{noMeth.name} should not have a signature but does: {noMeth.signature}"
                    )
            for yesMeth in clsNode.methods.asScala:
                if yesMeth.name.startsWith("yes"):
                    assert(yesMeth.signature != None, s"{yesMeth.name} should have a signature but does not")
            # regression test for issue #10837
            varargMeths = clsNode.methods.asScala.filter(_.name.startsWith("v"))
            bridge = varargMeths.filter(_.desc == "([Ljava/lang/String;)Ljava/lang/String;").head
            assert(bridge.signature == None, "vararg bridges should not have generic signatures")

    @Test def javaRecordPatternsAreInlined =
        """ Java record patterns compile to plain accessor calls: the synthesized identity
            `unapply` and the anonymous class hosting it are eliminated by InlinePatterns,
            for monomorphic and polymorphic records alike.
        """
        recJava = "public record Rec(int x, String y) {}"
        recGenJava = "public record RecGen<T>(int x, T y) {}"

        source =
            "class Test {\n        |  def mono(r: Rec): String = r match {\n        |    case Rec(i, s) => s * i\n        |  }\n        |  def poly(r: RecGen[String]): String = r match {\n        |    case RecGen(i, s) => s * i\n        |  }\n        |}\n      ".stripMargin

        checkBCode(List(source), List(recJava, recGenJava)): dir =>
            classfiles = getGeneratedClassfiles(dir).map(_._1)
            assert(
                not classfiles.exists(_.contains("$anon")),
                s"no anonymous classes should be generated for record patterns, found: {classfiles}"
            )
            clsNode = loadClassNode(lookupClass(dir, "Test.class"))
            for methName in List("mono", "poly"):
                meth = getMethod(clsNode, methName)

                invokes =
                    instructionsFromMethod(meth).collect:
                        case (i: Invoke): i.name

                assert(
                    not invokes.contains("unapply"),
                    s"no unapply call should remain in {methName}, found calls to: {invokes}"
                )
                assert(
                    invokes.contains("x") and invokes.contains("y"),
                    s"{methName} should call the record's accessors directly, found calls to: {invokes}"
                )

    @Test def synchronizedClassMethods =
        source =
            "|class A {\n         |  def yesBasic: Int = synchronized {\n         |    1\n         |  }\n         |  def yesExplicit: Int =\n         |    this.synchronized {\n         |      1\n         |    }\n         |  def yesExplicitWithBraces: Int = {\n         |    this.synchronized {\n         |      1\n         |    }\n         |  }\n         |  inline def noIsInline: Int = synchronized {\n         |    1\n         |  }\n         |  def noHasOtherCode: Int =\n         |    synchronized {\n         |      ()\n         |    }\n         |    1\n         |}\n         |object A {\n         |  @scala.annotation.static\n         |  def yesStaticOne: Int = synchronized {\n         |    1\n         |  }\n         |  def yesInModule: Int = synchronized {\n         |    1\n         |  }\n         |}\n         |".stripMargin

        checkBCode(source): dir =>
            cls = loadClassNode(lookupClass(dir, "A.class"))
            clsMod = loadClassNode(lookupClass(dir, "A$.class"))
            # ignore the forwarder one
            meths = cls.methods.asScala.filter(_.name != "yesInModule") ++ clsMod.methods.asScala
            meths.filter(_.name.startsWith("yes")).foreach: m =>
                assert((m.access & ACC_SYNCHRONIZED) != 0, s"method {m.name} is not ACC_SYNCHRONIZED")
                assertSameCode(m, List(Op(ICONST_1), Op(IRETURN)))
            meths.filter(_.name.startsWith("no")).foreach: m =>
                assert((m.access & ACC_SYNCHRONIZED) == 0, s"method {m.name} is ACC_SYNCHRONIZED")

    @Test def synchronizedInterfaceMethod =
        source = "|trait Test:\n         |  def m(x: Int): Int = synchronized { x }\n         |".stripMargin
        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            meth = clsNode.methods.asScala.find(_.name == "m").get
            assert((meth.access & ACC_SYNCHRONIZED) == 0)  # illegal!
            instrs = instructionsFromMethod(meth)
            assert(instrs.contains(Op(MONITORENTER)))
            assert(instrs.contains(Op(MONITOREXIT)))

    @Test def arrayGetSetLength =
        source =
            "class Foo {\n         |  def get(a: Array[Int]) = a(1)\n         |  def set(a: Array[Double]) = a(2) = 0.0\n         |  def length(a: Array[Boolean]) = a.length\n         |}\n         ".stripMargin

        checkBCode(source): dir =>
            fooClass = loadClassNode(lookupClass(dir, "Foo.class"))
            assertSameCode(
                getMethod(fooClass, "get"),
                List(VarOp(ALOAD, 1), Op(ICONST_1), Op(IALOAD), Op(IRETURN))
            )
            assertSameCode(
                getMethod(fooClass, "set"),
                List(VarOp(ALOAD, 1), Op(ICONST_2), Op(DCONST_0), Op(DASTORE), Op(RETURN))
            )
            assertSameCode(getMethod(fooClass, "length"), List(VarOp(ALOAD, 1), Op(ARRAYLENGTH), Op(IRETURN)))
