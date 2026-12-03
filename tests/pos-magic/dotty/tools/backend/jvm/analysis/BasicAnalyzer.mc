# package dotty.tools
# package backend.jvm
# package analysis
from .org.objectweb.asm.tree.analysis import *
from .org.objectweb.asm.tree import AbstractInsnNode, MethodNode
from .dotty.tools.backend.jvm.BCodeUtils import frameAt
open class BasicAnalyzer(methodNode: MethodNode, classInternalName: String) extends AsmAnalyzer[BasicValue](methodNode, classInternalName, new Analyzer(new BasicInterpreter))
