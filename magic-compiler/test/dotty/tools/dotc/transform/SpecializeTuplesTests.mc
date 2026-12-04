# package dotty.tools
# package dotc
# package transform
from .org.junit import Test
from .dotty import DottyBytecodeTest
from scala.jdk.CollectionConverters import *

class SpecializeTuplesTests extends DottyBytecodeTest:
    @Test def noBoxing =
        witness val source: String =
            "|class Test {\n         |  def foo: (Int, Int) = (1, 1)\n         |  def bar: Int = foo._1\n         |}".stripMargin

        checkBCode(source): dir =>
            methods = findClass("Test", dir).methods.nn
            assertNoBoxing("foo", methods)
            assertNoBoxing("bar", methods)

    @Test def boxing =
        # Pick a tuple type that isn't specialised.
        witness val source: String =
            "|class Test {\n         |  def t: (Boolean, Byte, Short, Char, Int, Long, Float, Double, AnyRef) = (true, 8, 16, 'c', 32, 64L, 32.0f, 64.0, this)\n         |  def _1 = t._1\n         |  def _2 = t._2\n         |  def _3 = t._3\n         |  def _4 = t._4\n         |  def _5 = t._5\n         |  def _6 = t._6\n         |  def _7 = t._7\n         |  def _8 = t._8\n         |  def _9 = t._9\n         |}".stripMargin

        checkBCode(source): dir =>
            methods = findClass("Test", dir).methods.nn
            assertBoxing("t", methods)
            assertBoxing("_1", methods)
            assertBoxing("_2", methods)
            assertBoxing("_3", methods)
            assertBoxing("_4", methods)
            assertBoxing("_5", methods)
            assertBoxing("_6", methods)
            assertBoxing("_7", methods)
            assertBoxing("_8", methods)
            assertNoBoxing("_9", methods)
