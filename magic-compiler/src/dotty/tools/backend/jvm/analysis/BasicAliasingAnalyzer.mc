# package dotty.tools
# package backend.jvm
# package analysis
from scala.annotation import switch
from scala.collection import AbstractIterator
from scala.collection import mutable
from .org.objectweb.asm import Opcodes
from .org.objectweb.asm.tree import *
from .org.objectweb.asm.tree.analysis import *
from .dotty.tools.backend.jvm.BCodeUtils import peekStack, stackTop
open class BasicAliasingAnalyzer(methodNode: MethodNode, classInternalName: String) extends AsmAnalyzer[BasicValue](methodNode, classInternalName, new AliasingAnalyzer(new BasicInterpreter))
