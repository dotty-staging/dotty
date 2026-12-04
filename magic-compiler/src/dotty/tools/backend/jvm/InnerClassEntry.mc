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

case class InnerClassEntry(name: String, outerName: String | Null, innerName: String | Null, flags: Int)
"""This class holds the data for an entry in the InnerClass table. See the InnerClass summary
   above in this file.

   There's some overlap with the class NestedInfo, but it's not exactly the same and cleaner to
   keep separate.

   @param name      The internal name of the class.
   @param outerName The internal name of the outer class, may be null.
   @param innerName The simple name of the inner class, may be null.
   @param flags     The flags for this class in the InnerClass entry.
"""
