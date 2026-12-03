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
from .OptimizerCallGraph import ArgInfo

case class ClosureInstantiation(lambdaMetaFactoryCall: LambdaMetaFactoryCall, ownerMethod: MethodNode, ownerClass: ClassBType, capturedArgInfos: IntMap[ArgInfo]):
    """Metadata about a closure instantiation, stored in the call graph

       @param lambdaMetaFactoryCall the InvokeDynamic instruction
       @param ownerMethod           the method where the closure is allocated
       @param ownerClass            the class containing the above method
       @param capturedArgInfos      information about captured arguments. Used for updating the call
                                    graph when re-writing a closure invocation to the body method.
    """
    override def toString =
        s"ClosureInstantiation({lambdaMetaFactoryCall}, {ownerMethod.name + ownerMethod.desc}, {ownerClass})"
