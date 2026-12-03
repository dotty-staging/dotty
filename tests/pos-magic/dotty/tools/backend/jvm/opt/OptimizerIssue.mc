# package dotty.tools.backend.jvm.opt
from .dotty.tools.backend.jvm.BTypes import InternalName
from .dotty.tools.dotc.reporting import Message
from .dotty.tools.dotc.util import SourcePosition, SrcPos
from .org.objectweb.asm.tree import AbstractInsnNode
class OptimizerIssue(val msg: String, val site: String, val pos: SrcPos)
