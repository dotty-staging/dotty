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

open class ProdConsAnalyzer #[private[analysis]]# (methodNode: MethodNode, classInternalName: String, budget: AnalysisBudget) extends AsmAnalyzer(methodNode, classInternalName, new Analyzer(new InitialProducerSourceInterpreter(budget))):
    """This class provides additional queries over ASM's built-in `SourceValue` analysis.

       The analysis computes for each value in a frame a set of source instructions, which are the
       potential producers. Most instructions produce either nothing or a stack value. For example,
       a `LOAD` instruction is the producer of the value pushed onto the stack. The exception are
       `STORE` instructions, which produce a new value for a local variable slot, so they are used
       as producers for the value they stored.

       Note that pseudo-instructions are used as initial producers for parameters and local variables.
       See the documentation on class InitialProducer.

       This class implements the following queries over the data computed by the SourceValue analysis:

         - producersForValueAt(insn, slot)
         - consumersOfValueAt(insn, slot)

         - producersForInputsOf(insn)
         - consumersOfOutputsFrom(insn)

         - initialProducersForValueAt(insn, slot)
         - ultimateConsumersOfValueAt(insn, slot)

         - initialProducersForInputsOf(insn)
         - ultimateConsumersOfOutputsFrom(insn)

       The following operations are considered as copying operations:
         - xLOAD, xSTORE
         - DUP, DUP2, DUP_X1, DUP_X2, DUP2_X1, DUP2_X2
         - SWAP
         - CHECKCAST

       If ever needed, we could introduce a mode where primitive conversions (l2i) are considered as
       copying operations.

       Note on performance: the data flow analysis (SourceValue / SourceInterpreter, provided by ASM)
       is roughly 2-3x slower than a simple analysis (like BasicValue). The reason is that the merge
       function (merging producer sets) is more complex than merging simple basic values.
       See also the doc comment in the package object `analysis`.
    """
    override #[protected]# open def analysisStarting(): Unit =
        budget.analysisStarting(methodNode, classInternalName)

    open def producersForValueAt(insn: AbstractInsnNode, slot: Int): Set[AbstractInsnNode] =
        """Returns the potential producer instructions of a (local or stack) value in the frame of `insn`.
           This method simply returns the producer information computed by the SourceValue analysis.
        """
        frameAt(insn).getValue(slot).insns.asScala.toSet

    open def consumersOfValueAt(insn: AbstractInsnNode, slot: Int): Set[AbstractInsnNode] =
        """Returns the potential consumer instructions of a (local or stack) value in the frame of `insn`.
           This is the counterpart of `producersForValueAt`.
        """
        producersForValueAt(insn, slot).flatMap[AbstractInsnNode]: prod =>
            outputNumber = outputValueSlots(prod).indexOf(slot)
            _consumersOfOutputsFrom.get(prod).map(v => v(outputNumber)).getOrElse(Set.empty)

    open def producersForInputsOf(insn: AbstractInsnNode): Set[AbstractInsnNode] =
        """Returns the potential producer instructions of the values consumed by `insn`."""
        inputValues(insn).iterator.flatMap(v => v.insns.asScala).toSet

    open def consumersOfOutputsFrom(insn: AbstractInsnNode): Set[AbstractInsnNode] =
        match insn:
        case (_: UninitializedLocalProducer): Set.empty
        case ParameterProducer(local): consumersOfValueAt(methodNode.instructions.getFirst, local)
        case ExceptionProducer(handlerLabel, handlerStackTop):
            consumersOfValueAt(handlerLabel, handlerStackTop)
        case _:
            _consumersOfOutputsFrom.get(insn).map(v => Set.`from`[AbstractInsnNode](v.indices.iterator.flatMap(v.apply))).getOrElse:
                Set.empty

    open def initialProducersForValueAt(insn: AbstractInsnNode, slot: Int): Set[AbstractInsnNode] =
        """Returns the potential initial producer instructions of a value in the frame of `insn`.

           Unlike `producersForValueAt`, producers are tracked through copying instructions such as STORE
           and LOAD. If the producer of the value is a LOAD, then the producers of the stored value(s) are
           returned instead.
        """
        def initialProducers(insn: AbstractInsnNode, producedSlot: Int): Set[AbstractInsnNode] =
            if (isCopyOperation(insn)):
                key = (insn, producedSlot)
                _initialProducersCache.getOrElseUpdate(key, local:
                    # prevent infinite recursion if an instruction is its own producer or consumer
                    # see cyclicProdCons in ProdConsAnalyzerTest
                    _initialProducersCache(key) := Set.empty
                    val (sourceValue, sourceValueSlot) = copyOperationSourceValue(insn, producedSlot)
                    sourceValue.insns.iterator.asScala.flatMap(initialProducers(_, sourceValueSlot)).toSet
                )
            else: Set(insn)

        producersForValueAt(insn, slot).flatMap(initialProducers(_, slot))

    open def ultimateConsumersOfValueAt(insn: AbstractInsnNode, slot: Int): Set[AbstractInsnNode] =
        """Returns the potential ultimate consumers of a value in the frame of `insn`. Consumers are
           tracked through copying operations such as STORE and LOAD.
        """
        def ultimateConsumers(insn: AbstractInsnNode, consumedSlot: Int): Set[AbstractInsnNode] =
            if (isCopyOperation(insn)):
                key = (insn, consumedSlot)
                _ultimateConsumersCache.getOrElseUpdate(key, local:
                    # prevent infinite recursion if an instruction is its own producer or consumer
                    # see cyclicProdCons in ProdConsAnalyzerTest
                    _ultimateConsumersCache(key) := Set.empty
                    [ultimateConsumer for producedSlot in copyOperationProducedValueSlots(insn, consumedSlot) for consumer in consumersOfValueAt(insn.getNext, producedSlot) for ultimateConsumer in ultimateConsumers(consumer, producedSlot)]
                )
            else: Set(insn)

        consumersOfValueAt(insn, slot).flatMap(ultimateConsumers(_, slot))

    open def initialProducersForInputsOf(insn: AbstractInsnNode): Set[AbstractInsnNode] =
        inputValueSlots(insn).flatMap(slot => initialProducersForValueAt(insn, slot)).toSet

    open def ultimateConsumersOfOutputsFrom(insn: AbstractInsnNode): Set[AbstractInsnNode] =
        match insn:
        case (_: UninitializedLocalProducer): Set.empty
        case _:
            lazy val next =
                match insn:
                case (_: ParameterProducer): methodNode.instructions.getFirst
                case ExceptionProducer(handlerLabel, _): handlerLabel
                case _: insn.getNext

            outputValueSlots(insn).flatMap(slot => ultimateConsumersOfValueAt(next, slot)).toSet

    private def isCopyOperation(insn: AbstractInsnNode): Boolean =
        isLoadOrStore(insn) or:
            match (insn.getOpcode: @switch):
            case DUP | DUP_X1 | DUP_X2 | DUP2 | DUP2_X1 | DUP2_X2 | SWAP | CHECKCAST: True
            case _: False

    private def copyOperationSourceValue(copyOp: AbstractInsnNode, producedSlot: Int): (SourceValue, Int) =
        """Returns the value and its frame slot that `copyOp` copies into `producedSlot`.

           Example:
             - copyOp = DUP_X1, assume it produces slots 2,3,4
             - producedSlot = 3
             - the result is the value at slot 2 in the frame of `copyOp`
        """
        frame = frameAt(copyOp)

        # Index of the produced value. Example: DUP_X1 produces 3 values, so producedIndex is 0, 1 or 2,
        # where 0 corresponds to the lowest value on the stack.
        def producedIndex(numConsumed: Int) =
            numUsedSlotsBeforeCopy = frame.stackTop + 1
            producedSlot - (numUsedSlotsBeforeCopy - numConsumed)

        def stackValue(n: Int) = (frame.peekStack(n), frame.stackTop - n)

        def dupX1Case =
            match (producedIndex(2): @switch):
            case 0 | 2: stackValue(0)
            case 1: stackValue(1)

        # Form 1 of dup_x2
        def dupX2Case =
            match (producedIndex(3): @switch):
            case 0 | 3: stackValue(0)
            case 1: stackValue(2)
            case 2: stackValue(1)

        # Form 1 of dup2_x1
        def dup2X1Case =
            match (producedIndex(3): @switch):
            case 0 | 3: stackValue(1)
            case 1 | 4: stackValue(0)
            case 2: stackValue(2)

        if (isLoad(copyOp)):
            slot = copyOp.asInstanceOf[VarInsnNode].`var`
            (frame.getLocal(slot), slot)
        else if (isStore(copyOp)): stackValue(0)
        else:
            match (copyOp.getOpcode: @switch):
            case DUP: stackValue(0)  # the current stack top is the source of both produced values
            case DUP_X1: dupX1Case
            case DUP_X2: if (frame.peekStack(1).getSize == 2): dupX1Case else: dupX2Case
            case DUP2:
                if (frame.peekStack(0).getSize == 2): stackValue(0)
                else:
                    match (producedIndex(2): @switch):
                    case 0 | 2: stackValue(1)
                    case 1 | 3: stackValue(0)
            case DUP2_X1: if (frame.peekStack(0).getSize == 2): dupX1Case else: dup2X1Case
            case DUP2_X2:
                v1isSize2 = frame.peekStack(0).getSize == 2
                if (v1isSize2):
                    v2isSize2 = frame.peekStack(1).getSize == 2
                    if (v2isSize2): dupX1Case else: dupX2Case  # Form 4  # Form 2
                else:
                    v3isSize2 = frame.peekStack(2).getSize == 2
                    if (v3isSize2): dup2X1Case  # Form 3
                    else:
                        # Form 1
                        match (producedIndex(4): @switch):
                        case 0 | 4: stackValue(1)
                        case 1 | 5: stackValue(0)
                        case 2: stackValue(3)
                        case 3: stackValue(2)
            case SWAP: if (producedIndex(2) == 0): stackValue(0) else: stackValue(1)
            case CHECKCAST: stackValue(0)

    private def copyOperationProducedValueSlots(copyOp: AbstractInsnNode, consumedSlot: Int): Set[Int] =
        """Returns the value slots into which `copyOp` copies the value at `consumedSlot`.

           Example:
             - copyOp = DUP_X1, assume it consumes slots 2,3 and produces 2,3,4
             - if consumedSlot == 2, the result is Set(3)
             - if consumedSlot == 3, the result is Set(2, 4)
        """
        if (isStore(copyOp)): Set(copyOp.asInstanceOf[VarInsnNode].`var`)
        else:
            nextFrame = frameAt(copyOp.getNext)
            top = nextFrame.stackTop

            # Index of the consumed value. Example: DUP_X1 consumes two values, so consumedIndex is
            # 0 or 1, where 0 corresponds to the lower value on the stack.
            def consumedIndex(numProduced: Int) =
                numUsedSlotsAfterCopy = top + 1
                consumedSlot - (numUsedSlotsAfterCopy - numProduced)

            def dupX1Case =
                match (consumedIndex(3): @switch):
                case 0: Set(top - 1)
                case 1: Set(top - 2, top)

            def dupX2Case =
                match (consumedIndex(4): @switch):
                case 0: Set(top - 2)
                case 1: Set(top - 1)
                case 2: Set(top - 3, top)

            def dup2X1Case =
                match (consumedIndex(5): @switch):
                case 0: Set(top - 2)
                case 1: Set(top - 4, top - 1)
                case 2: Set(top - 3, top)

            if (isLoad(copyOp)): Set(top)
            else:
                match (copyOp.getOpcode: @switch):
                case DUP: Set(top - 1, top)
                case DUP_X1: dupX1Case
                case DUP_X2: if (nextFrame.peekStack(1).getSize == 2): dupX1Case else: dupX2Case
                case DUP2:
                    if (nextFrame.peekStack(0).getSize == 2): Set(top - 1, top)
                    else:
                        match (consumedIndex(4): @switch):
                        case 0: Set(top - 3, top - 1)
                        case 1: Set(top - 2, top)
                case DUP2_X1: if (nextFrame.peekStack(0).getSize == 2): dupX1Case else: dup2X1Case
                case DUP2_X2:
                    v1isSize2 = nextFrame.peekStack(0).getSize == 2
                    if (v1isSize2):
                        v2isSize2 = nextFrame.peekStack(1).getSize == 2
                        if (v2isSize2): dupX1Case else: dupX2Case  # Form 4  # Form 2
                    else:
                        v3isSize2 = nextFrame.peekStack(2).getSize == 2
                        if (v3isSize2): dup2X1Case  # Form 3
                        else:
                            # Form 1
                            match (consumedIndex(6): @switch):
                            case 0: Set(top - 3)
                            case 1: Set(top - 2)
                            case 2: Set(top - 5, top - 1)
                            case 3: Set(top - 4, top)
                case SWAP: if (consumedIndex(2) == 0): Set(top) else: Set(top - 1)
                case CHECKCAST: Set(top)

    private def inputValues(insn: AbstractInsnNode): Seq[SourceValue] =
        """ Returns the frame values consumed by executing `insn`."""
        lazy val frame = frameAt(insn)
        inputValueSlots(insn) `map` frame.getValue

    private def inputValueSlots(insn: AbstractInsnNode): Seq[Int] =
        """ Returns the frame slots holding the values consumed by executing `insn`."""
        if (insn.getOpcode == -1): return Seq.empty
        if (isLoad(insn)): Seq(insn.asInstanceOf[VarInsnNode].`var`)
        else if (insn.getOpcode == IINC): Seq(insn.asInstanceOf[IincInsnNode].`var`)
        else:
            frame = frameAt(insn)
            prodCons = InstructionStackEffect.forAsmAnalysis(insn, frame)
            stackSize = frame.getLocals + frame.getStackSize
            (stackSize - InstructionStackEffect.cons(prodCons)) `until` stackSize

    private def outputValueSlots(insn: AbstractInsnNode): Seq[Int] =
        """ Returns the frame slots holding the values produced by executing `insn`."""
        match insn:
        case ParameterProducer(local): Seq(local)
        case UninitializedLocalProducer(local): Seq(local)
        case ExceptionProducer(_, stackTop): Seq(stackTop)
        case _:
            if (insn.getOpcode == -1): return Seq.empty
            if (isStore(insn)): Seq(insn.asInstanceOf[VarInsnNode].`var`)
            else if (insn.getOpcode == IINC): Seq(insn.asInstanceOf[IincInsnNode].`var`)
            else:
                frame = frameAt(insn)
                prodCons = InstructionStackEffect.forAsmAnalysis(insn, frame)
                nextFrame = frameAt(insn.getNext)
                stackSize = nextFrame.getLocals + nextFrame.getStackSize
                (stackSize - InstructionStackEffect.prod(prodCons)) `until` stackSize

    private lazy val _consumersOfOutputsFrom: Map[AbstractInsnNode, Vector[Set[AbstractInsnNode]]] =
        """ For each instruction, a set of potential consumers of the produced values."""
        var res := Map.empty[AbstractInsnNode, Vector[Set[AbstractInsnNode]]]
        for insn in methodNode.instructions.iterator.asScala:
            val frame = frameAt(insn)
            for i in inputValueSlots(insn):
                for producer in frame.getValue(i).insns.asScala:
                    producedSlots = outputValueSlots(producer)

                    currentConsumers =
                        res.getOrElse(producer, Vector.fill(producedSlots.size)(Set.empty[AbstractInsnNode]))

                    outputIndex = producedSlots.indexOf(i)
                    res :=
                        res.updated(producer, currentConsumers.updated(outputIndex, currentConsumers(outputIndex) + insn))
        res

    private val _initialProducersCache =
        mutable.Map.empty[(AbstractInsnNode, Int), Set[AbstractInsnNode]]

    private val _ultimateConsumersCache =
        mutable.Map.empty[(AbstractInsnNode, Int), Set[AbstractInsnNode]]

object ProdConsAnalyzer:
    def apply(methodNode: MethodNode, classInternalName: String): ProdConsAnalyzer =
        """ An analyzer without a budget; see [[AnalysisBudget.prodConsAnalyzer]] for a budgeted one."""
        new ProdConsAnalyzer(methodNode, classInternalName, AnalysisBudget.unlimited)

trait InitialProducer extends AbstractInsnNode(-1):
    """A class for pseudo-instructions representing the initial producers of local values that have
       no producer instruction in the method:
         - parameters, including `this`
         - uninitialized local variables
         - exception values in handlers

       The ASM built-in SourceValue analysis yields an empty producers set for such values. This leads
       to ambiguities. Example (in Java one can re-assign parameter):

         int foo(int a) {
           if (a == 0) a = 1;
           return a;
         }

       In the first frame of the method, the SourceValue for parameter `a` gives an empty set of
       producer instructions.

       In the frame of the `IRETURN` instruction, the SourceValue for parameter `a` lists a single
       producer instruction: the `ISTORE 1`. This makes it look as if there was a single producer for
       `a`, where in fact it might still hold the parameter's initial value.
    """
    override open def getType: Int = raise new UnsupportedOperationException

    override open def clone(labels: util.Map[LabelNode, LabelNode]): AbstractInsnNode =
        raise new UnsupportedOperationException

    override open def accept(cv: MethodVisitor): Unit = raise new UnsupportedOperationException

case class ParameterProducer(local: Int) extends InitialProducer
case class UninitializedLocalProducer(local: Int) extends InitialProducer
case class ExceptionProducer[V <: Value](handlerLabel: LabelNode, handlerStackTop: Int) extends InitialProducer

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
