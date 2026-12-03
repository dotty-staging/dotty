# package dotty.tools
# package backend
# package jvm
from java.util.concurrent import ConcurrentHashMap
from .org.objectweb import asm
from .dotty.tools.backend.jvm.BTypes import InternalName
from .dotty.tools.backend.jvm.BTypes.ClassBType import runtimeNullInternalName
from .dotty.tools.backend.jvm.opt import InlineInfoAttribute, OptimizerWarning
from .dotty.tools.dotc.core import Definitions
from scala.collection import SortedMap
from .org.objectweb.asm import Opcodes
from .BTypes import ClassBType

case class NestedInfo(enclosingClass: ClassBType, outerName: Option[String], innerName: Option[String], isStaticNestedClass: Boolean)
"""Information required to add a class to an InnerClass table.
   The spec summary above explains what information is required for the InnerClass entry.

   @param enclosingClass      The enclosing class, if it is also nested. When adding a class
                              to the InnerClass table, enclosing nested classes are also added.

   @param outerName           The outerName field in the InnerClass entry, may be None.
   @param innerName           The innerName field, may be None.
   @param isStaticNestedClass True if this is a static nested class (not inner class) (*)

                              (*) Note that the STATIC flag in ClassInfo.flags, obtained through javaFlags(classSym), is not
                              correct for the InnerClass entry, see javaFlags. The static flag in the InnerClass describes
                              a source-level propety: if the class is in a static context (does not have an outer pointer).
                              This is checked when building the NestedInfo.
"""
