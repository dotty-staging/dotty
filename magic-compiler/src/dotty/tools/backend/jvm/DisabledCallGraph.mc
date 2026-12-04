# package dotty.tools.backend.jvm
from .dotty.tools.backend.jvm.opt import ClosureInstantiation
from .dotty.tools.backend.jvm.opt.OptimizerCallGraph import Callsite
from .dotty.tools.dotc.util import SourcePosition
from .org.objectweb.asm.tree import InvokeDynamicInsnNode, MethodInsnNode, MethodNode

object DisabledCallGraph extends CallGraph:
    """Disabled call graph. Does not record any data."""
    override def recordCallsitePosition(m: MethodInsnNode, pos: SourcePosition): Unit = ()

    override def removeCallsite(invocation: MethodInsnNode, methodNode: MethodNode): Option[Callsite] =
        `None`

    override def removeClosureInstantiation(indy: InvokeDynamicInsnNode, methodNode: MethodNode): Unit =
        ()
