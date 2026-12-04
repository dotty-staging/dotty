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
from .BTypes import ClassBType
from scala.annotation import tailrec
from .org.objectweb.asm import Opcodes, Type
from .org.objectweb.asm.tree import AbstractInsnNode, InsnNode, MethodNode
from .org.objectweb.asm.tree.analysis import Analyzer, BasicInterpreter, BasicValue
from .dotty.tools.backend.jvm.BCodeUtils import getValue, stackTop

abstract class TypeFlowInterpreter extends BasicInterpreter(org.objectweb.asm.Opcodes.ASM7):
    from .TypeFlowInterpreter import *

    override open def newParameterValue(isInstanceMethod: Boolean, local: Int, tpe: Type): BasicValue =
        new ParamValue(local, tpe)

    override open def newValue(tp: Type | Null): BasicValue =
        if (tp == None): UninitializedValue
        else if (isRef(tp)): new SpecialAwareBasicValue(tp)
        else: super.newValue(tp)

    open def isRef(tp: Type | Null): Boolean =
        tp != None and:
            match tp.getSort:
            case Type.OBJECT | Type.ARRAY: True
            case _: False

    override open def binaryOperation(insn: AbstractInsnNode, value1: BasicValue, value2: BasicValue): BasicValue =
        match insn.getOpcode:
        case Opcodes.AALOAD: new AaloadValue(insn.asInstanceOf[InsnNode])  # see [[AaloadValue]]
        case _: super.binaryOperation(insn, value1, value2)

    override open def naryOperation(insn: AbstractInsnNode, values: java.util.List[? <: BasicValue]): BasicValue =
        v = super.naryOperation(insn, values)
        match insn.getOpcode:
        case Opcodes.INVOKEDYNAMIC:
            match insn:
            case AnalysisUtils.LambdaMetaFactoryCall(_, _, _, _, _): new LMFValue(v.getType)
            case _: v
        case _: v

    def refLub(a: BasicValue, b: BasicValue): BasicValue

    @tailrec override def merge(a: BasicValue, b: BasicValue): BasicValue =
        if (a == b): a
        else if (a.isInstanceOf[SpecialValue] or b.isInstanceOf[SpecialValue]):
            merge(new SpecialAwareBasicValue(a.getType), new SpecialAwareBasicValue(b.getType))
        else if (isRef(a.getType) and isRef(b.getType)): refLub(a, b)
        else: UninitializedValue

object TypeFlowInterpreter:
    # Marker trait for BasicValue subclasses that add a special meaning on top of the value's `getType`.
    trait SpecialValue
    private val obj = Type.getObjectType(ClassBType.javaLangObjectInternalName)

    # A BasicValue with equality that knows about special versions
    open class SpecialAwareBasicValue(tpe: Type | Null) extends BasicValue(tpe):
        override open def equals(other: Any): Boolean =
            match self:
            case (tav: AaloadValue):
                match other:
                case (oav: AaloadValue): tav.aaload == oav.aaload
                case _: False
            case (_: LMFValue): other.isInstanceOf[LMFValue] and super.equals(other)
            case (pv: ParamValue):
                other.isInstanceOf[ParamValue] and pv.local == other.asInstanceOf[ParamValue].local
                and super.equals(other)
            case _: not other.isInstanceOf[SpecialValue] and super.equals(other)  # A non-special value cannot equal a special value

        override open def hashCode: Int =
            match self:
            case (av: AaloadValue): av.aaload.hashCode
            case (pv: ParamValue): pv.local + super.hashCode
            case _: super.hashCode

    val ObjectValue = new SpecialAwareBasicValue(BasicValue.REFERENCE_VALUE.getType)
    private val UninitializedValue = new SpecialAwareBasicValue(None)
    # In the interpreter, visiting an AALOAD, we don't know the type of the array
    # just by looking at the instruction. By using an AaloadValue for the value produced
    # by the AALOAD, we can go back to the AALOAD instruction and get the type of its input
    # (once the analysis is done). See preciseAaloadTypeDesc.
    # Note that the merge / refLub function discards AaloadValue instances (unless the merged values
    # denote the same AALOAD instruction), so if a value may have other producers than the AALOAD,
    # we just get Object.
    open class AaloadValue(open val aaload: InsnNode) extends SpecialAwareBasicValue(obj), SpecialValue
    # Note: merging two LMFValue with the same underlying type gives a LMFValue, but if the
    # underlying types differ, the merge is just a BasicValue
    open class LMFValue(tpe: Type) extends SpecialAwareBasicValue(tpe), SpecialValue
    # Note: merging two ParamValue with the same underlying type gives a ParamValue, but if the
    # underlying types differ, the merge is just a BasicValue
    open class ParamValue(open val local: Int, tpe: Type) extends SpecialAwareBasicValue(tpe), SpecialValue

open class NonLubbingTypeFlowInterpreter extends TypeFlowInterpreter:
    """A [[TypeFlowInterpreter]] which collapses LUBs of non-equal reference types to Object.
       This could be made more precise by looking up ClassBTypes for the two reference types and using
       the `jvmWiseLUB` method.
    """
    open def refLub(a: BasicValue, b: BasicValue): BasicValue = TypeFlowInterpreter.ObjectValue

open class NonLubbingTypeFlowAnalyzer(methodNode: MethodNode, classInternalName: String) extends AsmAnalyzer(methodNode, classInternalName, new Analyzer(new NonLubbingTypeFlowInterpreter)):
    # see [[AaloadValue]]
    open def preciseAaloadTypeDesc(value: BasicValue): String =
        match value:
        case (aaloadValue: TypeFlowInterpreter.AaloadValue):
            f = frameAt(aaloadValue.aaload)
            arrDesc = f.getValue(f.stackTop - 1).getType.getDescriptor
            if arrDesc.startsWith("["): arrDesc.substring(1) else: #[ shouldn't happen but does ]# arrDesc  # drop `[`
        case _: value.getType.getDescriptor
