# package dotty.tools
# package backend.jvm
# package opt
from .OptimizerWarning import CalleeInfoWarning, MethodInlineInfoError, MethodInlineInfoIncomplete, MethodInlineInfoMissing
from .BTypes import BType, ClassBType
from scala.collection.concurrent import TrieMap
from scala.collection.immutable import IntMap
from scala.collection import concurrent, mutable
from scala.jdk.CollectionConverters import *
from .org.objectweb.asm.tree import *
from .org.objectweb.asm import Opcodes, Type
from .dotty.tools.backend.jvm.analysis.TypeFlowAnalyzer.TypeFlowInterpreter import LMFValue, ParamValue
from .dotty.tools.backend.jvm.analysis import AnalysisUtils, *
from .dotty.tools.backend.jvm.analysis.TypeFlowAnalyzer import NonLubbingTypeFlowAnalyzer
from .AnalysisUtils import LambdaMetaFactoryCall
from .BCodeUtils import *
from .dotty.tools.dotc.util import NoSourcePosition, SourcePosition

#  final case class ArgTypeInfo(argType: BType, isPrecise: Boolean, knownNotNull: Boolean) extends ArgInfo
# can be extended, e.g., with constant types

case class Callee(callee: MethodNode, calleeDeclarationClass: ClassBType, isStaticallyResolved: Boolean, sourceFilePath: Option[String], annotatedInline: Boolean, annotatedNoInline: Boolean, samParamTypes: IntMap[ClassBType], calleeInfoWarning: Option[CalleeInfoWarning]):
    """A callee in the call graph.

       @param callee                 The callee, as it appears in the invocation instruction. For
                                     virtual calls, an override of the callee might be invoked. Also,
                                     the callee can be abstract.
       @param calleeDeclarationClass The class in which the callee is declared
       @param isStaticallyResolved   True if the callee cannot be overridden
       @param annotatedInline        True if the callee is annotated @inline
       @param annotatedNoInline      True if the callee is annotated @noinline
       @param samParamTypes          A map from parameter positions to SAM parameter types
       @param calleeInfoWarning      An inliner warning if some information was not available while
                                     gathering the information about this callee.
    """
    override def toString = s"Callee({calleeDeclarationClass}.{callee.name})"
    def isAbstract: Boolean = isAbstractMethod(callee)

    def isSpecialMethod: Boolean =
        isConstructor(callee) or isNativeMethod(callee) or hasCallerSensitiveAnnotation(callee)
