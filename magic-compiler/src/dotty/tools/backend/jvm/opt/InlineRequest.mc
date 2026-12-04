# package dotty.tools
# package backend.jvm
# package opt
from .OptimizerCallGraph import ForwardedParam, FunctionLiteral, KnownCallsite, StaticallyKnownArray, UnknownCallsite
from .OptimizerWarning import CalleeNotFinal, CannotInlineWarning, NoBytecode, SynchronizedMethod
from java.util.regex import Pattern
from scala.annotation import tailrec
from scala.collection import mutable
from scala.jdk.CollectionConverters import *
from .org.objectweb.asm import Type
from .org.objectweb.asm.tree import MethodNode
from .dotty.tools.backend.jvm.BTypes import InternalName
from .dotty.tools.backend.jvm.opt.InlinerHeuristics import *
from .dotty.tools.backend.jvm.BCodeUtils import isSynchronizedMethod
from .dotty.tools.backend.jvm.analysis import AnalysisUtils
from .dotty.tools.dotc import report
from .OptimizerUtils import *

case class InlineRequest(callsite: KnownCallsite, reason: InlineReason, logAnyInline: Boolean, inlineEverything: Boolean):
    # non-null if `-Yopt-log-inline` is active, it explains why the callsite was selected for inlining
    def logText: String | Null =
        if (logAnyInline): None
        else if (inlineEverything): "-Yopt-inline-heuristics:everything is enabled"
        else:
            callee = callsite.callee
            match reason:
            case AnnotatedInline:
                what = if (callee.annotatedInline): "callee" else: "callsite"
                s"the {what} is annotated `@inline`"
            case HigherOrderWithLiteral | HigherOrderWithForwardedParam:
                paramNames = Option(callee.callee.parameters).map(_.asScala.map(_.name).toVector)

                def param(i: Int) =
                    def syn = s"<param {i}>"
                    paramNames.fold(syn)(v => v.applyOrElse(i, (_: Int) => syn))

                def samInfo(i: Int, sam: String, arg: String) =
                    s"the argument for parameter ({param(i)}: {sam}) is a {arg}"

                argInfos =
                    callee.samParamTypes.traverse:
                        case (i, sam):
                            for info in callsite.argInfos.get(i).iterator:
                                yield:
                                    argKind =
                                        match info:
                                        case FunctionLiteral: "function literal"
                                        case ForwardedParam(_): "parameter of the callsite method"
                                        case StaticallyKnownArray: ""  # should not happen, just included to avoid potential crash

                                    samInfo(i, sam.internalName.split(c'/').last, argKind)

                s"the callee is a higher-order method, {argInfos.mkString(", ")}"
            case SyntheticForwarder: "the callee is a synthetic forwarder method"
            case TrivialMethod: "the callee is a small trivial method"
            case FactoryMethod: "the callee is a factory method"
            case BoxingForwarder: "the callee is a forwarder method with boxing adaptation"
            case GenericForwarder: "the callee is a forwarder or alias method"
            case RefParam: "the callee has a Ref type parameter"
            case KnownArrayOp:
                "ScalaRuntime.array_apply and array_update are inlined if the array has a statically known type"
