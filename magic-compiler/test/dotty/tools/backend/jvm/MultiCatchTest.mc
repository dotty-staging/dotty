# package dotty.tools
# package backend.jvm
from .compilerSupport import VirtualJavaSource, withJavaCompiled
from .dotty import DottyBytecodeTest
from .io import *
from .org.junit import Test
from .org.junit.Assert import *
from .org.objectweb.asm.Opcodes import INSTANCEOF
from .org.objectweb.asm.tree import ClassNode

class MultiCatchTest extends DottyBytecodeTest:
    from .dotty.AsmConverters import *

    @Test def nameless =
        source =
            "\n    class X {\n      def test() =\n        try\n          throw new Exception()\n        catch\n          case _: (A | B) => System.out.println(\"A|B\")\n          case _ => ()\n    }\n    ".stripMargin

        javaSource =
            "\n      class J {\n        public J() {\n        }\n\n        public void test() {\n          try {\n            throw new Exception();\n          } catch (A | B ignored) {\n            System.out.println(\"A|B\");\n          } catch (Throwable ignored) {\n          }\n        }\n      }\n      "

        withJavaEquivalentCompiled("J.java", javaSource): (dir, sharedJavaSources) =>
            clsIn = lookupClass(dir, "J.class")
            clsNode = loadClassNode(clsIn)
            methJava = getMethod(clsNode, "test")
            handlers = convertMethod(methJava).handlers
            testHandlersInvariant(handlers)
            checkBCode(source :: Nil, sharedJavaSources): dir =>
                clsIn = lookupClass(dir, "X.class")
                clsNode = loadClassNode(clsIn)
                methScala = getMethod(clsNode, "test")
                handlers = convertMethod(methScala).handlers
                testHandlersInvariant(handlers)

    @Test def bound =
        source =
            "\n    class X {\n      def test() =\n        try\n          throw new Exception()\n        catch\n          case x: (A | B) => println(x)\n          case _ => ()\n    }\n    ".stripMargin

        javaSource =
            "\n      class J {\n        public J() {\n        }\n\n        public void test() {\n          try {\n            throw new Exception();\n          } catch (A | B x) {\n            System.out.println(x);\n          } catch (Throwable ignored) {\n          }\n        }\n      }\n    "

        withJavaEquivalentCompiled("J.java", javaSource): (dir, sharedJavaSources) =>
            clsIn = lookupClass(dir, "J.class")
            clsNode = loadClassNode(clsIn)
            methJava = getMethod(clsNode, "test")
            handlers = convertMethod(methJava).handlers
            testHandlersInvariant(handlers)
            checkBCode(source :: Nil, sharedJavaSources): dir =>
                clsIn = lookupClass(dir, "X.class")
                clsNode = loadClassNode(clsIn)
                meth = getMethod(clsNode, "test")
                instructions = instructionsFromMethod(meth)
                handlers = convertMethod(meth).handlers
                testHandlersInvariant(handlers)

    @Test def leadingUnapplyCase =
        source =
            "\n    case class Ex() extends Exception\n    class Z:\n      def test() =\n        try {\n          throw Ex();\n        } catch {\n          case Ex() => System.out.println(\"OK\");\n          case _: Exception => System.out.println(\"should be unreachable\");\n        }\n     "

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Z.class")
            clsNode = loadClassNode(clsIn)
            meth = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(meth)
            handlers = convertMethod(meth).handlers
            # catch cases are converted into a single catch block
            assertEquals(1, handlers.size)
            catchBlock = meth.tryCatchBlocks.get(0)
            assertTrue(hasInstanceOfInsideBlock(catchBlock, "Ex"))
            assertTrue(hasInstanceOfInsideBlock(catchBlock, "java/lang/Exception"))

    private def withJavaEquivalentCompiled(name: String, javaSource: String)(f: (AbstractFile, List[String]) => Unit) =
        sharedJavaSources =
            List(
                VirtualJavaSource("A.java", "class A extends Exception {}"),
                VirtualJavaSource("B.java", "class B extends Exception {}")
            )

        withJavaCompiled(*(sharedJavaSources :+ VirtualJavaSource(name, javaSource))): dir =>
            f(
                PlainDirectory(Directory(dir)),
                sharedJavaSources.map(_.getCharContent(ignoreEncodingErrors = True))
            )

    private def testHandlersInvariant(handlers: List[ExceptionHandler]) =
        # The compiler should emit the precise exception table for multi-catch.
        assertEquals(3, handlers.size)
        assertEquals(Some("A"), handlers(0).desc)
        assertEquals(Some("B"), handlers(1).desc)
        assertEquals(Some("java/lang/Throwable"), handlers(2).desc)
        # A and B should have the same start and end labels, and handler label,
        # since they are part of the same multi-catch block
        assertEquals(handlers(0).start, handlers(1).start)
        assertEquals(handlers(0).end, handlers(1).end)
        assertEquals(handlers(0).handler, handlers(1).handler)
        # The third handler is for Throwable, which is the second catch block.
        # It should have the same start and end labels, but a different handler label.
        assertEquals(handlers(0).start, handlers(2).start)
        assertEquals(handlers(0).end, handlers(2).end)
        assertNotEquals(handlers(0).handler, handlers(2).handler)
