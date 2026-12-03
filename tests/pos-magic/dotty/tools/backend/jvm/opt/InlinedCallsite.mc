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

# A callsite that was inlined and the IllegalAccessInstructions warning that was delayed.
# The inliner speculatively inlines a callsite even if the method then has instructions that would
# cause an IllegalAccessError in the target class. If all of those instructions are eliminated
# (by inlining) in a later round, everything is fine. Otherwise the method is reverted.
case class InlinedCallsite(eliminatedCallsite: KnownCallsite, warning: Option[IllegalAccessInstructions]):
    # If this InlinedCallsite has a warning about a given instruction, return a copy where the warning
    # only contains that instruction.
    def filterForWarning(insn: AbstractInsnNode): Option[InlinedCallsite] =
        match warning:
        case Some(w) if w.instructions.contains(insn):
            Some(self.copy(warning = Some(w.copy(instructions = List(insn)))))
        case _: `None`
