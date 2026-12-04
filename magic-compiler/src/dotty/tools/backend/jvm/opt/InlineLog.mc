# package dotty.tools
# package backend.jvm
# package opt
from .OptimizerCallGraph import Callsite, KnownCallsite
from .OptimizerWarning import CannotInlineWarning, IllegalAccessCheckFailed, IllegalAccessInstructions, MethodWithHandlerCalledOnNonEmptyStack, ResultingMethodTooLarge, UnknownInvokeDynamicInstruction
from .BTypes import ArrayBType, BType, ClassBType, PrimitiveBType
from scala.annotation import tailrec
from scala.collection import mutable
from scala.jdk.CollectionConverters import *
from .org.objectweb import asm
from .org.objectweb.asm.Opcodes import *
from .org.objectweb.asm import Opcodes, Type
from .org.objectweb.asm.tree import *
from .org.objectweb.asm.tree.analysis import Value
from .dotty.tools.backend.jvm.BTypes import InternalName
from .dotty.tools.backend.jvm.analysis import *
from .AnalysisUtils import LambdaMetaFactoryCall
from .BCodeUtils import *

class InlineLog(optLogInline: Option[String]):
    from .InlineLog import *
    private var _active := False
    var roots: mutable.ArrayBuffer[InlineLogResult] | Null := None
    var downstream: mutable.Map[Callsite, mutable.ArrayBuffer[InlineLogResult]] | Null := None
    var callsiteInfo: String | Null := None

    # A bit of a hack.. We check the -Yopt-log-inline flag when logging the first inline request.
    # Because the InlineLog is part of the MethodInlinerState, subsequent requests will all be
    # for the same callsite class / method. At the point where the MethodInlinerState is created
    # we don't have access to the enclosing class.
    private def active(callsiteClass: ClassBType, callsiteMethod: MethodNode): Boolean =
        if (roots == None):
            match optLogInline:
            case Some("_"): _active := True
            case Some(prefix):
                _active := s"{callsiteClass.internalName}.{callsiteMethod.name}".startsWith(prefix)
            case _: _active := False
            if (_active):
                roots := mutable.ArrayBuffer.empty[InlineLogResult]
                downstream := mutable.Map.empty[Callsite, mutable.ArrayBuffer[InlineLogResult]]
                callsiteInfo := s"Inlining into {callsiteClass.internalName}.{callsiteMethod.name}"
        _active

    private def active(callsite: KnownCallsite): Boolean =
        active(callsite.callsiteClass, callsite.callsiteMethod)

    private def bufferForOuter(outer: Option[Callsite]) =
        match outer:
        case Some(o): downstream.nn.getOrElse(o, roots.nn)
        case _: roots.nn

    def logSuccess(request: InlineRequest, sizeBefore: Int, sizeAfter: Int, outer: Option[Callsite]): Unit =
        if (active(request.callsite)):
            bufferForOuter(outer) += InlineLogSuccess(request, sizeBefore, sizeAfter)
            downstream.nn(request.callsite) := mutable.ArrayBuffer.empty

    def logClosureRewrite(closureInit: ClosureInstantiation, invocations: mutable.ArrayBuffer[(MethodInsnNode, Int)], outer: Option[Callsite]) =
        if (active(closureInit.ownerClass, closureInit.ownerMethod)):
            bufferForOuter(outer) += InlineLogRewrite(closureInit, invocations.map(_._1).toList)

    def logFail(request: InlineRequest, warning: CannotInlineWarning, outer: Option[Callsite]) =
        if (active(request.callsite)): bufferForOuter(outer) += InlineLogFail(request, warning)

    def logRollback(callsite: KnownCallsite, reason: String, outer: Option[Callsite]) =
        if (active(callsite)): bufferForOuter(outer) += InlineLogRollback(reason)

    def nonEmpty = roots != None

    def print(): Unit =
        if (roots != None):
            def printChildren(indent: Int, callsite: Callsite): Unit =
                match downstream.nn.get(callsite):
                case Some(logs): logs.foreach(l => printLog(indent, l))
                case _: ()

            def printLog(indent: Int, log: InlineLogResult): Unit =
                println(log.entryString(indent))
                match log:
                case (s: InlineLogSuccess): printChildren(indent + 1, s.request.callsite)
                case _: ()

            match roots.nn.size:
            case 0: ()
            case 1:
                Console.print(callsiteInfo)
                Console.print(": ")
                printLog(0, roots.nn(0))
            case _:
                println(callsiteInfo)
                for log in roots.nn: printLog(1, log)

object InlineLog:
    sealed trait InlineLogResult:
        def entryString(indent: Int): String =
            def calleeString(r: InlineRequest) =
                callee = r.callsite.callee
                callee.calleeDeclarationClass.internalName + "." + callee.callee.name

            indentString = " " * indent
            match self:
            case InlineLogSuccess(r, sizeBefore, sizeAfter):
                s"{indentString}inlined {calleeString(r)} ({r.logText}). Before: {sizeBefore} ins, after: {sizeAfter} ins."
            case InlineLogRewrite(closureInit, invocations):
                s"{indentString}rewrote invocations of closure allocated in {closureInit.ownerClass.internalName}.{closureInit.ownerMethod.name} with body {closureInit.lambdaMetaFactoryCall.implMethod.getName}: {invocations.map(LogUtils.textify).mkString(", ")}"
            case InlineLogFail(r, w):
                s"{indentString}failed {calleeString(r)} ({r.logText}). {w.toString.replace(c'\n', c' ')}"
            case InlineLogRollback(reason): s"{indentString}rolled back: {reason}."

    case class InlineLogSuccess(request: InlineRequest, sizeBefore: Int, sizeAfter: Int) extends InlineLogResult
    case class InlineLogRewrite(closureInit: ClosureInstantiation, invocations: List[MethodInsnNode]) extends InlineLogResult
    case class InlineLogFail(request: InlineRequest, warning: CannotInlineWarning) extends InlineLogResult
    case class InlineLogRollback(reason: String) extends InlineLogResult
