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

open class InitialProducerSourceInterpreter(budget: AnalysisBudget) extends SourceInterpreter(org.objectweb.asm.Opcodes.ASM7):
    override open def merge(d: SourceValue, w: SourceValue): SourceValue =
        budget.charge(d.insns.size + w.insns.size)
        super.merge(d, w)

    override open def newParameterValue(isInstanceMethod: Boolean, local: Int, tp: Type): SourceValue =
        new SourceValue(tp.getSize, ParameterProducer(local))

    override open def newEmptyValue(local: Int): SourceValue =
        new SourceValue(1, UninitializedLocalProducer(local))

    override open def newExceptionValue(tryCatchBlockNode: TryCatchBlockNode, handlerFrame: Frame[SourceValue], exceptionType: Type): SourceValue =
        # -1 to go from the number of locals to the (0-based) index of the last local
        # +1 because this value is about to be pushed onto `handlerFrame`
        handlerStackTop = handlerFrame.getLocals - 1 + 1
        new SourceValue(1, ExceptionProducer(tryCatchBlockNode.handler, handlerStackTop))
