# package dotty.tools
# package backend.jvm
# package analysis
from java import util
from scala.annotation import switch
from scala.collection import mutable
from scala.jdk.CollectionConverters import *
from .org.objectweb.asm.Opcodes import *
from .org.objectweb.asm.tree import *
from .org.objectweb.asm.tree.analysis import *
from .org.objectweb.asm import MethodVisitor, Type
from .dotty.tools.backend.jvm.BCodeUtils import getValue, peekStack, stackTop, isLoad, isStore, isLoadOrStore
case class ExceptionProducer[V <: Value](handlerLabel: LabelNode, handlerStackTop: Int) extends InitialProducer
