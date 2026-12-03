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

object callsiteOrdering extends Ordering[KnownCallsite]:
    """Ordering for inline requests. Required to make the inliner deterministic:
         - Always remove the same request when breaking inlining cycles
         - Perform inlinings in a consistent order
    """
    override def compare(x: KnownCallsite, y: KnownCallsite): Int =
        if (x `eq` y): return 0
        cls = x.callsiteClass.internalName.compareTo(y.callsiteClass.internalName)
        if (cls != 0): return cls
        name = x.callsiteMethod.name.compareTo(y.callsiteMethod.name)
        if (name != 0): return name
        desc = x.callsiteMethod.desc.compareTo(y.callsiteMethod.desc)
        if (desc != 0): return desc
        def pos(c: Callsite) = c.callsiteMethod.instructions.indexOf(c.callsiteInstruction)
        pos(x) - pos(y)
