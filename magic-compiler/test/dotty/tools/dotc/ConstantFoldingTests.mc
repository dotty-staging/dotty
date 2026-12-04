# package dotty.tools.dotc
from .dotty import DottyBytecodeTest
from .org.junit.Assert import *
from .org.junit import Test
from .dotty.tools.dotc.config import CompilerCommand
from .dotty.tools.dotc.core.Contexts import FreshContext
from .org.objectweb.asm.tree import MethodNode
from scala.jdk.CollectionConverters import *

class ConstantFoldingTests extends DottyBytecodeTest:
    val conditionSrc =
        "class Test {\n  def someCondition: Boolean = ???\n  final val t = true\n  final val f = false\n\n  def whenTrue  =\n    println(\"hi\")\n  def whenFalse =\n    ()\n  def whenCond  =\n    if (someCondition)\n      println(\"hi\")\n\n  def reduceToTrue1 =\n    if (t)\n      println(\"hi\")\n  def reduceToTrue2 =\n    if (t || someCondition)\n      println(\"hi\")\n  def reduceToTrue3 =\n    if (f || t || someCondition)\n      println(\"hi\")\n\n  def reduceToFalse1 =\n    if (f)\n      println(\"hi\")\n  def reduceToFalse2 =\n    if (f && someCondition)\n      println(\"hi\")\n  def reduceToFalse3 =\n    if (t && f && someCondition)\n      println(\"hi\")\n\n  def reduceToCond1 =\n    if (t && someCondition)\n      println(\"hi\")\n  def reduceToCond2 =\n    if (f || someCondition)\n      println(\"hi\")\n  def reduceToCond3 =\n    if ((t && f) || someCondition)\n      println(\"hi\")\n}\n"

    @Test def constantFoldConditions: Unit =
        from .dotty.AsmConverters import *
        checkBCode(conditionSrc): dir =>
            clsIn = lookupClass(dir, "Test.class")
            methods = loadClassNode(clsIn).methods.asScala
            whenTrue = methods.find(_.name == "whenTrue").get
            whenFalse = methods.find(_.name == "whenFalse").get
            whenCond = methods.find(_.name == "whenCond").get
            reduceToTrue = methods.filter(_.name.startsWith("reduceToTrue"))
            reduceToFalse = methods.filter(_.name.startsWith("reduceToFalse"))
            reduceToCond = methods.filter(_.name.startsWith("reduceToCond"))

            def compare(expected: MethodNode, actual: MethodNode) =
                expectedInstrs = instructionsFromMethod(expected)
                actualInstrs = instructionsFromMethod(actual)
                diff = diffInstructions(expectedInstrs, actualInstrs)
                assert(
                    expectedInstrs == actualInstrs,
                    s"Different bytecode between {expected.name} and {actual.name}\n{diff}"
                )

            reduceToTrue.foreach(compare(whenTrue, _))
            reduceToFalse.foreach(compare(whenFalse, _))
            reduceToCond.foreach(compare(whenCond, _))
