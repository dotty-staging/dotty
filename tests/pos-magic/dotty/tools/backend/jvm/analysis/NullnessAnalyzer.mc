#[
 * Scala (https://www.scala-lang.org)
 *
 * Copyright EPFL and Lightbend, Inc. dba Akka
 *
 * Licensed under Apache License 2.0
 * (http://www.apache.org/licenses/LICENSE-2.0).
 *
 * See the NOTICE file distributed with this work for
 * additional information regarding copyright ownership.
]#

# package dotty.tools
# package backend.jvm
# package analysis
from java import util
from scala.annotation import switch
from .org.objectweb.asm.tree.analysis import *
from .org.objectweb.asm.tree import *
from .org.objectweb.asm import Opcodes, Type
from .dotty.tools.backend.jvm.BCodeUtils import setValue, stackTop
from .NullnessAnalyzer import NullnessAnalyzerImpl
#[*
 * See the package object `analysis` for details on the ASM analysis framework.
 *
 * Some notes on nullness analysis.
 *
 * For an instance method, `this` is non-null at entry. So we have to return a NotNull value when
 * the analyzer is initializing the first frame of a method (see above). This required a change of
 * the analyzer: before it would simply call `interpreter.newValue`, where we don't have the
 * required context. See https://github.com/scala/scala-asm/commit/8133d75032.
 *
 * After some operations we know that a certain value is not null (e.g. the receiver of an instance
 * call). However, the receiver is a value on the stack and consumed while interpreting the
 * instruction - so we can only gain some knowledge if we know that the receiver was an alias of
 * some other local variable or stack slot. Therefore, we use the AliasingFrame class.
]#

# the only possible value of size two

# ASM loves giving semantics to null. The behavior here is the same as in SourceInterpreter,
# which is provided by the framework.
#
# (1) For the void type, the ASM framework expects newValue to return `null`.
#     Also, the Frame.returnValue field is `null` for methods with return type void.
#     Example callsite passing VOID_TYPE: in Analyzer, `newValue(Type.getReturnType(m.desc))`.
#
# (2) `tp` may also be `null`. When creating the initial frame, the analyzer invokes
#     `newValue(null)` for each local variable. We have to return a value of size 1.
# (1)
#[(2)]#

# For instance methods, the `this` parameter is known to be not null.

# for Opcodes.NEW, we use Unknown. The value will become NotNull after the constructor call.

# when `target` is defined, we're in the case where the branch condition is true

# get the alias set the object that is known to be not-null after this operation.
# alias sets are mutable / mutated, so after super.execute, this set contains the remaining
# aliases of the value that becomes not-null.

# override the `newFrame` methods to make sure the analyzer uses NullnessFrames.

open class NullnessAnalyzer(methodNode: MethodNode, classInternalName: String, knownNonNullInvocation: MethodInsnNode => Boolean, modulesNonNull: Boolean) extends AsmAnalyzer(methodNode, classInternalName, new NullnessAnalyzerImpl(methodNode, knownNonNullInvocation, modulesNonNull))

object NullnessAnalyzer:
    sealed abstract class NullnessValue(val isSize2: Boolean) extends Value:
        """Represents the nullness state for a local variable or stack value.

           Note that nullness of primitive values is not tracked, it will be always unknown.
        """
        def getSize: Int = if (isSize2): 2 else: 1
        """The size of the slot described by this value. Cannot be 0 because no values are allocated
           for void-typed slots, see NullnessInterpreter.newValue.
        """

        def merge(other: NullnessValue): NullnessValue =
            if (self `eq` other): self
            else if (self `eq` UnknownValue2): self
            else: UnknownValue1

        override def equals(other: Any): Boolean = self `eq` other.asInstanceOf[Object]

        def invert: NullnessValue =
            if (self == NullValue): NotNullValue
            else if (self == NotNullValue): NullValue
            else: self

    object NullValue extends NullnessValue(isSize2 = False):
        override def toString = "Null"

    object UnknownValue1 extends NullnessValue(isSize2 = False):
        override def toString = "Unknown1"

    object UnknownValue2 extends NullnessValue(isSize2 = True):
        override def toString = "Unknown2"

    object NotNullValue extends NullnessValue(isSize2 = False):
        override def toString = "NotNull"

    object NullnessValue:
        def unknown(isSize2: Boolean): NullnessValue = if (isSize2): UnknownValue2 else: UnknownValue1

        def unknown(insn: AbstractInsnNode): NullnessValue =
            if (InstructionStackEffect.instructionResultSize(insn) == 2): UnknownValue2 else: UnknownValue1

    class NullnessInterpreter(knownNonNullInvocation: MethodInsnNode => Boolean, modulesNonNull: Boolean, method: MethodNode) extends Interpreter[NullnessValue](Opcodes.ASM5):
        def newValue(tp: Type | Null): NullnessValue | Null =
            if (tp == Type.VOID_TYPE): None
            else: NullnessValue.unknown(isSize2 = tp != None and tp.getSize == 2)

        override def newParameterValue(isInstanceMethod: Boolean, local: Int, tp: Type): NullnessValue =
            isThis =
                local == 0 and:
                    isInstanceMethod or method.parameters != None and not method.parameters.isEmpty and:
                        p = method.parameters.get(0)
                        (p.access & Opcodes.ACC_SYNTHETIC) != 0 and p.name == s"$this"

            if (isThis): NotNullValue else: super.newParameterValue(isInstanceMethod, local, tp)

        def newOperation(insn: AbstractInsnNode): NullnessValue =
            match (insn.getOpcode: @switch):
            case Opcodes.ACONST_NULL: NullValue
            case Opcodes.LDC:
                match insn.asInstanceOf[LdcInsnNode].cst:
                case (_: String) | (_: Type): NotNullValue
                case _: NullnessValue.unknown(insn)
            case Opcodes.GETSTATIC:
                fi = insn.asInstanceOf[FieldInsnNode]
                if (modulesNonNull and AnalysisUtils.isModuleLoad(fi, _ == fi.owner)): NotNullValue
                else: NullnessValue.unknown(insn)
            case _: NullnessValue.unknown(insn)

        def copyOperation(insn: AbstractInsnNode, value: NullnessValue): NullnessValue = value

        def unaryOperation(insn: AbstractInsnNode, value: NullnessValue): NullnessValue =
            match (insn.getOpcode: @switch):
            case Opcodes.CHECKCAST: value
            case Opcodes.NEWARRAY | Opcodes.ANEWARRAY: NotNullValue
            case _: NullnessValue.unknown(insn)

        def binaryOperation(insn: AbstractInsnNode, value1: NullnessValue, value2: NullnessValue): NullnessValue =
            NullnessValue.unknown(insn)

        def ternaryOperation(insn: AbstractInsnNode, value1: NullnessValue, value2: NullnessValue, value3: NullnessValue): NullnessValue =
            UnknownValue1

        def naryOperation(insn: AbstractInsnNode, values: util.List[? <: NullnessValue]): NullnessValue =
            match insn:
            case (mi: MethodInsnNode) if knownNonNullInvocation(mi): NotNullValue
            case _:
                if (insn.getOpcode == Opcodes.MULTIANEWARRAY): NotNullValue else: NullnessValue.unknown(insn)

        def returnOperation(insn: AbstractInsnNode, value: NullnessValue, expected: NullnessValue): Unit =
            ()

        def merge(a: NullnessValue, b: NullnessValue): NullnessValue = a.merge(b)

    open class NullnessFrame(nLocals: Int, nStack: Int) extends AliasingFrame[NullnessValue](nLocals, nStack):
        private var ifNullAliases: AliasSet | Null := None

        private def setNullness(s: AliasSet | Null, v: NullnessValue): Unit =
            it = s.nn.iterator
            while (it.hasNext): self.setValue(it.next(), v)

        override open def initJumpTarget(opcode: Int, target: LabelNode | Null): Unit =
            conditionTrue = target != None
            if (opcode == Opcodes.IFNULL):
                setNullness(ifNullAliases, if (conditionTrue): NullValue else: NotNullValue)
            else if (opcode == Opcodes.IFNONNULL):
                setNullness(ifNullAliases, if (conditionTrue): NotNullValue else: NullValue)

        override open def execute(insn: AbstractInsnNode, interpreter: Interpreter[NullnessValue]): Unit =
            from .Opcodes import *
            ifNullAliases :=
                match insn.getOpcode:
                case IFNULL | IFNONNULL: aliasesOf(self.stackTop)
                case _: None

            val nullCheckedAliases: AliasSet | Null =
                match (insn.getOpcode: @switch):
                case IALOAD | LALOAD | FALOAD | DALOAD | AALOAD | BALOAD | CALOAD | SALOAD:
                    aliasesOf(self.stackTop - 1)
                case IASTORE | FASTORE | AASTORE | BASTORE | CASTORE | SASTORE | LASTORE | DASTORE:
                    aliasesOf(self.stackTop - 2)
                case GETFIELD: aliasesOf(self.stackTop)
                case PUTFIELD: aliasesOf(self.stackTop - 1)
                case INVOKEVIRTUAL | INVOKESPECIAL | INVOKEINTERFACE:
                    desc = insn.asInstanceOf[MethodInsnNode].desc
                    numArgs = Type.getArgumentTypes(desc).length
                    aliasesOf(self.stackTop - numArgs)
                case INVOKESTATIC:
                    var nullChecked := AnalysisUtils.argumentsNullCheckedByCallee(insn.asInstanceOf[MethodInsnNode])
                    var i := 0
                    var res: AliasSet | Null := None
                    while (nullChecked > 0):
                        if ((nullChecked & (1: Long)) != 0):
                            a = aliasesOf(self.stackTop - i)
                            if (res == None): res := a else: a.iterator.foreach(res.+=)
                        i += 1
                        nullChecked >>= 1
                    res
                case ARRAYLENGTH | MONITORENTER | MONITOREXIT: aliasesOf(self.stackTop)
                case _: None

            super.execute(insn, interpreter)
            if (nullCheckedAliases != None): setNullness(nullCheckedAliases, NotNullValue)

    object NullnessFrame:
        def apply(src: Frame[? <: NullnessValue]): NullnessFrame =
            """ A copy of `src`, required for implementing `NullnessAnalyzer.newFrame`"""
            frame = new NullnessFrame(src.getLocals, src.getMaxStackSize)
            frame.init(src)
            frame

    open class NullnessAnalyzerImpl(methodNode: MethodNode, knownNonNullInvocation: MethodInsnNode => Boolean, modulesNonNull: Boolean) extends Analyzer[NullnessValue](new NullnessInterpreter(knownNonNullInvocation, modulesNonNull, methodNode)):
        override open def newFrame(nLocals: Int, nStack: Int): NullnessFrame =
            new NullnessFrame(nLocals, nStack)

        override open def newFrame(src: Frame[? <: NullnessValue]): NullnessFrame = NullnessFrame(src)
