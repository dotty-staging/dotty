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

open class UndoLog(callGraph: OptimizerCallGraph):
    import java.util.ArrayList as JArrayList
    private var actions := List.empty[() => Unit]
    open def apply(a: => Unit): Unit = actions := (() => a) :: actions
    open def rollback(): Unit = actions.foreach(_.apply())

    open def saveMethodState(ownerClass: ClassBType, methodNode: MethodNode): Unit =
        currentInstructions = methodNode.instructions.toArray
        currentLocalVariables = new JArrayList(methodNode.localVariables)
        currentTryCatchBlocks = new JArrayList(methodNode.tryCatchBlocks)
        currentMaxLocals = methodNode.maxLocals
        currentMaxStack = methodNode.maxStack
        # Instead of saving / restoring the CallGraph's callsites / closureInstantiations, we call
        # callGraph.refresh on rollback. The call graph might not be up to date at the point where
        # we save the method state, because it might be in the middle of inlining some callsites of
        # that method. The call graph is only updated at the end (in the inliner loop).
        # We don't save / restore the CallGraph's
        #   - callsitePositions
        #   - inlineAnnotatedCallsites
        #   - noInlineAnnotatedCallsites
        #   - staticallyResolvedInvokespecial
        # These contain instructions, and we never remove from them. So when rolling back a method's
        # instruction list, the old instructions are still in there.

        apply:
            # `methodNode.instructions.clear()` doesn't work: it keeps the `prev` / `next` / `index` of
            # instruction nodes. `instructions.removeAll(true)` would work, but is not public.
            methodNode.instructions.iterator.asScala.toList.foreach(methodNode.instructions.remove)
            for i in currentInstructions: methodNode.instructions.add(i)
            methodNode.localVariables.clear()
            methodNode.localVariables.addAll(currentLocalVariables)
            methodNode.tryCatchBlocks.clear()
            methodNode.tryCatchBlocks.addAll(currentTryCatchBlocks)
            methodNode.maxLocals := currentMaxLocals
            methodNode.maxStack := currentMaxStack
            OptimizerUtils.clearDceDone(methodNode)
            callGraph.refresh(methodNode, ownerClass)
