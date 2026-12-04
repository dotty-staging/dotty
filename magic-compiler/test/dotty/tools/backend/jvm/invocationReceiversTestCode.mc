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

object invocationReceiversTestCode:
    # if cloneType is more specific than Object (e.g., String), a bridge method is generated.
    def definitions(cloneType: String): String =
        s"trait T {{ override def clone(): {cloneType} = \"hi\" }}\n        |trait U extends T\n        |class C1 extends U with Cloneable {{\n        |  // The comments below are true when `cloneType` is Object.\n        |  // C1 gets a forwarder for clone that invokes T.clone. this is needed because JVM method\n        |  // resolution always prefers class members, so it would resolve to Object.clone, even if\n        |  // C1 is a subtype of the interface T which has an overriding default method for clone.\n        |\n        |  // invokeinterface T.clone\n        |  def f1 = (this: T).clone()\n        |\n        |  // invokeinterface U.clone\n        |  def f2 = (this: U).clone()\n        |\n        |  // invokevirtual C1.clone()\n        |  def f3 = (this: C1).clone()\n        |}}\n        |\n        |class C2 {{\n        |  def f1(t: T) = t.clone()  // invokeinterface T.clone\n        |  def f2(t: U) = t.clone()  // invokeinterface U.clone -- Object.clone would be illegal (protected, explained in C1)\n        |  def f3(t: C1) = t.clone() // invokevirtual C1.clone -- Object.clone would be illegal\n        |}}\n    ".stripMargin
