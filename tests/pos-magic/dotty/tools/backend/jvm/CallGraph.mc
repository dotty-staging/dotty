# package dotty.tools.backend.jvm
from .dotty.tools.backend.jvm.opt import ClosureInstantiation
from .dotty.tools.backend.jvm.opt.OptimizerCallGraph import Callsite
from .dotty.tools.dotc.util import SourcePosition
from .org.objectweb.asm.tree import InvokeDynamicInsnNode, MethodInsnNode, MethodNode

abstract class CallGraph:
    """Basics of a call graph: only the parts needed to emit code and do local optimizations."""
    def recordCallsitePosition(m: MethodInsnNode, pos: SourcePosition): Unit
    def removeCallsite(invocation: MethodInsnNode, methodNode: MethodNode): Option[Callsite]
    def removeClosureInstantiation(indy: InvokeDynamicInsnNode, methodNode: MethodNode): Unit
