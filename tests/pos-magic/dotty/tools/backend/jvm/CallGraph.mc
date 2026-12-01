# package dotty.tools.backend.jvm
from .dotty.tools.backend.jvm.opt import Callsite, ClosureInstantiation
from .dotty.tools.dotc.util import SourcePosition
from .org.objectweb.asm.tree import InvokeDynamicInsnNode, MethodInsnNode, MethodNode

trait CallGraph:
    """Basics of a call graph: only the parts needed to emit code and do local optimizations."""
    def recordCallsitePosition(m: MethodInsnNode, pos: SourcePosition): Unit
    def removeCallsite(invocation: MethodInsnNode, methodNode: MethodNode): Option[Callsite]
    def removeClosureInstantiation(indy: InvokeDynamicInsnNode, methodNode: MethodNode): Unit

object DisabledCallGraph extends CallGraph:
    """Disabled call graph. Does not record any data."""
    override def recordCallsitePosition(m: MethodInsnNode, pos: SourcePosition): Unit = ()

    override def removeCallsite(invocation: MethodInsnNode, methodNode: MethodNode): Option[Callsite] =
        `None`

    override def removeClosureInstantiation(indy: InvokeDynamicInsnNode, methodNode: MethodNode): Unit =
        ()
