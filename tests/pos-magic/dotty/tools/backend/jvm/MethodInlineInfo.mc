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

case class MethodInlineInfo(effectivelyFinal: Boolean = False, annotatedInline: Boolean = False, annotatedNoInline: Boolean = False)
"""Metadata about a method, used by the inliner.

   @param effectivelyFinal  True if the method cannot be overridden (in Scala)
   @param annotatedInline   True if the method is annotated `@inline`
   @param annotatedNoInline True if the method is annotated `@noinline`
"""
