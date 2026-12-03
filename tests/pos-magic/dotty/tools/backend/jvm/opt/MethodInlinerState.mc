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

# The state accumulated across inlining rounds for a single MethodNode
class MethodInlinerState(optLogInline: Option[String]):
    # Instructions that were copied into a method and would cause an IllegalAccess. They need to
    # be inlined in a later round, otherwise the method is rolled back to its original state.
    val illegalAccessInstructions = mutable.Set.empty[AbstractInsnNode]
    # A map from invocation instructions that were copied (inlined) into this method to the
    # inlined callsite from which they originate.
    # Note: entries are not removed from this map, even if an inlined callsite gets inlined in a
    # later round. This allows re-constructing the inline chain.
    val inlinedCalls = mutable.Map.empty[AbstractInsnNode, InlinedCallsite]
    var undoLog: Option[UndoLog] := `None`
    var inlineLog := new InlineLog(optLogInline)

    override def clone(): MethodInlinerState =
        r = new MethodInlinerState(optLogInline)
        r.illegalAccessInstructions ++= illegalAccessInstructions
        r.inlinedCalls ++= inlinedCalls
        # The clone references the same InlineLog, so no logs are discarded when rolling back
        r.inlineLog := inlineLog
        # Skip undoLog: clone() is only called when undoLog == NoUndoLogging
        r

    def outerCallsite(call: AbstractInsnNode): Option[Callsite] =
        inlinedCalls.get(call).map(_.eliminatedCallsite)

    # The chain of inlined callsites that that lead to some (call) instruction. Don't include
    # synthetic forwarders if skipForwarders is true (don't show those in inliner warnings, as they
    # don't show up in the source code).
    # Also used to detect inlining cycles.
    def inlineChain(call: AbstractInsnNode, skipForwarders: Boolean): List[KnownCallsite] =
        @tailrec def impl(insn: AbstractInsnNode, res: List[KnownCallsite]): List[KnownCallsite] =
            match inlinedCalls.get(insn):
            case Some(inlinedCallsite):
                cs = inlinedCallsite.eliminatedCallsite

                res1 =
                    if (skipForwarders and AnalysisUtils.isTraitSuperAccessorOrMixinForwarder(cs.callee.callee, cs.callee.calleeDeclarationClass)):
                        res
                    else: cs :: res

                impl(cs.callsiteInstruction, res1)
            case _: res

        impl(call, Nil)

    # In a chain of inlined calls which lead to some (call) instruction, return the root `InlinedCallsite`
    # which has a delayed warning . When inlining `call` fails, warn about the root instruction instead of
    # the downstream inline request that tried to eliminate an illegalAccess instruction.
    # This method skips over forwarders. For example in `trait T { def m = ... }; class A extends T`
    # the inline chain is `A.m (mixin forwarder) - T.m$ (static accessor) - T.m`. The method returns
    # `T.m` (even if the root callsite is `A.m`.
    # If the chain has only forwarders, `returnForwarderIfNoOther` determines whether to return `None`
    # or the last inlined forwarder.
    def rootInlinedCallsiteWithWarning(call: AbstractInsnNode, returnForwarderIfNoOther: Boolean): Option[InlinedCallsite] =
        def isForwarder(callsite: KnownCallsite) =
            AnalysisUtils.isTraitSuperAccessorOrMixinForwarder(
                callsite.callee.callee,
                callsite.callee.calleeDeclarationClass
            )

        def result(res: Option[InlinedCallsite]) =
            match res:
            case Some(r) if returnForwarderIfNoOther or not isForwarder(r.eliminatedCallsite): res
            case _: `None`

        @tailrec def impl(insn: AbstractInsnNode, res: Option[InlinedCallsite]): Option[InlinedCallsite] =
            match inlinedCalls.get(insn):
            case Some(inlinedCallsite):
                w = inlinedCallsite.filterForWarning(insn)
                if (w.isEmpty): result(res)
                else:
                    cs = inlinedCallsite.eliminatedCallsite

                    # The returned InlinedCallsite can be a forwarder if that forwarder was the initial callsite in the method
                    nextRes =
                        if (isForwarder(cs) and res.nonEmpty and not isForwarder(res.get.eliminatedCallsite)): res else: w

                    impl(cs.callsiteInstruction, nextRes)
            case _: result(res)

        impl(call, `None`)
