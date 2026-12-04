# package dotty.tools.backend.jvm.opt
from .dotty.tools.backend.jvm.BTypes import InternalName
from .dotty.tools.backend.jvm import *
from .dotty.tools.backend.jvm.BTypes import BOOL, BYTE, CHAR, ClassBType, DOUBLE, FLOAT, INT, LONG, PrimitiveBType, SHORT
from .dotty.tools.backend.jvm.analysis import AnalysisUtils
from .dotty.tools.dotc.core import Definitions
from java.util.concurrent import ConcurrentHashMap
from scala.annotation import switch
from scala.collection import BitSet, mutable
from scala.jdk.CollectionConverters import *
from .org.objectweb import asm
from .org.objectweb.asm.tree import *
from .org.objectweb.asm import Handle, Opcodes, Type

object OptimizerUtils:
    """This component hosts tools and utilities used in the optimizer that require access to an `OptimizerKnownBTypes` instance."""
    # Contains methods that get instances of various standard library modules, such as `Either$`, `Range$`, etc.
    private val ScalaPackageObject = "scala/package$"
    private val PredefModule = "scala/Predef$"

    extension (ts: OptimizerKnownBTypes):
        def isScalaBox(insn: MethodInsnNode): Boolean =
            insn.owner == ClassBType.scalaRuntimeBoxesRunTimeInternalName and:
                args = asm.Type.getArgumentTypes(insn.desc)
                args.length == 1 and:
                    match primitiveAsmTypeSortToBType.get(args(0).getSort):
                    case Some(prim):
                        val MethodNameAndType(name, tp) = ts.srBoxesRuntimeBoxToMethods(prim)
                        name == insn.name and tp.descriptor == insn.desc
                    case `None`: False

        def getScalaBox(primitiveType: asm.Type): MethodInsnNode =
            bType = primitiveAsmTypeSortToBType(primitiveType.getSort)
            val MethodNameAndType(name, methodBType) = ts.srBoxesRuntimeBoxToMethods(bType)
            new MethodInsnNode(
                Opcodes.INVOKESTATIC,
                ClassBType.scalaRuntimeBoxesRunTimeInternalName,
                name,
                methodBType.descriptor,
                #[itf =]# False
            )

        def getScalaUnbox(primitiveType: asm.Type): MethodInsnNode =
            bType = primitiveAsmTypeSortToBType(primitiveType.getSort)
            val MethodNameAndType(name, methodBType) = ts.srBoxesRuntimeUnboxToMethods(bType)
            new MethodInsnNode(
                Opcodes.INVOKESTATIC,
                ClassBType.scalaRuntimeBoxesRunTimeInternalName,
                name,
                methodBType.descriptor,
                #[itf =]# False
            )

        def isScalaUnbox(insn: MethodInsnNode): Boolean =
            insn.owner == ClassBType.scalaRuntimeBoxesRunTimeInternalName and:
                match primitiveAsmTypeSortToBType.get(asm.Type.getReturnType(insn.desc).getSort):
                case Some(prim):
                    val MethodNameAndType(name, tp) = ts.srBoxesRuntimeUnboxToMethods(prim)
                    name == insn.name and tp.descriptor == insn.desc
                case _: False

        private def calleeInMap(insn: MethodInsnNode, map: Map[InternalName, MethodNameAndType]): Boolean =
            match map.get(insn.owner):
            case Some(MethodNameAndType(name, tp)): insn.name == name and insn.desc == tp.descriptor
            case _: False

        def isJavaBox(insn: MethodInsnNode): Boolean = calleeInMap(insn, ts.javaBoxMethods)
        def isJavaUnbox(insn: MethodInsnNode): Boolean = calleeInMap(insn, ts.javaUnboxMethods)

        def isPredefAutoBox(insn: MethodInsnNode): Boolean =
            insn.owner == PredefModule and:
                match ts.predefAutoBoxMethods.get(insn.name):
                case Some(tp): insn.desc == tp.descriptor
                case _: False

        def isPredefAutoUnbox(insn: MethodInsnNode): Boolean =
            insn.owner == PredefModule and:
                match ts.predefAutoUnboxMethods.get(insn.name):
                case Some(tp): insn.desc == tp.descriptor
                case _: False

        def getBoxedUnit: FieldInsnNode =
            new FieldInsnNode(
                Opcodes.GETSTATIC,
                ts.srBoxedUnitRef.internalName,
                "UNIT",
                ts.srBoxedUnitRef.descriptor
            )

        def isBoxedUnit(insn: AbstractInsnNode): Boolean =
            insn.getOpcode == Opcodes.GETSTATIC and:
                fi = insn.asInstanceOf[FieldInsnNode]
                fi.owner == ts.srBoxedUnitRef.internalName and fi.name == "UNIT"
                and fi.desc == ts.srBoxedUnitRef.descriptor

        def isRefCreate(insn: MethodInsnNode): Boolean = calleeInMap(insn, ts.srRefCreateMethods)
        def isRefZero(insn: MethodInsnNode): Boolean = calleeInMap(insn, ts.srRefZeroMethods)

        def isPrimitiveBoxConstructor(insn: MethodInsnNode): Boolean =
            calleeInMap(insn, ts.primitiveBoxConstructors)

        def isRuntimeRefConstructor(insn: MethodInsnNode): Boolean = calleeInMap(insn, ts.srRefConstructors)
        def isTupleConstructor(insn: MethodInsnNode): Boolean = calleeInMap(insn, ts.tupleClassConstructors)

        def isTupleApply(insn: MethodInsnNode): Boolean =
            insn.owner.startsWith("scala/Tuple") and insn.owner.endsWith("$") and insn.name == "apply"

        def runtimeRefClassBoxedType(refClass: InternalName): asm.Type =
            asm.Type.getArgumentTypes(ts.srRefCreateMethods(refClass).methodType.descriptor)(0)

        def isSideEffectFreeConstructorCall(insn: MethodInsnNode): Boolean =
            insn.name == BCodeUtils.INSTANCE_CONSTRUCTOR_NAME
            and ts.sideEffectFreeConstructors((insn.owner, insn.desc))

        def isNewForSideEffectFreeConstructor(insn: AbstractInsnNode): Boolean =
            insn.getOpcode == Opcodes.NEW and:
                ti = insn.asInstanceOf[TypeInsnNode]
                ts.classesOfSideEffectFreeConstructors(ti.desc)

        def isSideEffectFreeCall(mi: MethodInsnNode): Boolean =
            isScalaBox(mi) or #[ not Scala unbox, it may CCE ]# isJavaBox(mi) or #[ not Java unbox, it may NPE ]# isSideEffectFreeConstructorCall(mi) or AnalysisUtils.isClassTagApply(mi)
            or isStdLibModuleAlias(mi)

        # methods that are known to return a non-null result
        def isNonNullMethodInvocation(mi: MethodInsnNode): Boolean =
            isJavaBox(mi) or isScalaBox(mi) or isPredefAutoBox(mi) or isRefCreate(mi) or isRefZero(mi) or AnalysisUtils.isClassTagApply(mi) or isTupleApply(mi)
            or isStdLibModuleAlias(mi)

        def looksLikeForwarderOrFactoryOrTrivial(method: MethodNode, owner: InternalName, allowPrivateCalls: Boolean): Int =
            "Identify forwarders, aliases, anonfun\\$adapted methods, bridges, trivial methods (x + y), etc\nReturns\n-1 : no match\n1 : trivial (no method calls), but not field getters\n2 : factory\n3 : forwarder with boxing adaptation\n4 : generic forwarder / alias\n\nTODO: should delay some checks to `canInline` (during inlining)\nproblem is: here we don't have access to the callee / accessed field, so we can't check accessibility\n  - INVOKESPECIAL is not the only way to call private methods, INVOKESTATIC is also possible\n  - the body of the callee can change between here (we're in inliner heuristics) and the point\n    when we actually inline it (code may have been inlined into the callee)\n  - methods accessing a public field could be inlined. on the other hand, methods accessing a private\n    static field should not be inlined."
            paramTypes = Type.getArgumentTypes(method.desc)

            numPrimitives =
                paramTypes.count(_.getSort < Type.ARRAY) + (if (Type.getReturnType(method.desc).getSort < Type.ARRAY): 1 else: 0)

            maxSize = 3 + #[ forwardee call, return ]# paramTypes.length + #[ param load ]# numPrimitives * 2 + #[ box / unbox call, for example Predef.int2Integer ]# paramTypes.length + 2  # some slack: +1 for each parameter, receiver, return value. allow things like casts.
            if (method.instructions.iterator.asScala.count(_.getOpcode > 0) > maxSize): return -1
            var numBoxConv := 0
            var numCallsOrNew := 0
            var callMi: MethodInsnNode | Null := None
            it = method.instructions.iterator
            while (it.hasNext and numCallsOrNew < 2):
                i = it.next()
                t = i.getType
                if (t == AbstractInsnNode.METHOD_INSN):
                    mi = i.asInstanceOf[MethodInsnNode]
                    # invokespecial has, well, special semantics that depend on the class it's being invoked in, see, e.g., https://stackoverflow.com/a/8950564
                    # allow method calls that return well-known modules, they are removed in `eliminatePushPop`
                    if (isStdLibModuleAlias(mi)): ()  # stop here: don't inline forwarders with a private or super call
                    else if (not allowPrivateCalls and i.getOpcode == Opcodes.INVOKESPECIAL and mi.name != BCodeUtils.INSTANCE_CONSTRUCTOR_NAME):
                        numCallsOrNew := 2
                    else if (isScalaBox(mi) or isScalaUnbox(mi) or isPredefAutoBox(mi) or isPredefAutoUnbox(mi) or isJavaBox(mi) or isJavaUnbox(mi)):
                        numBoxConv += 1
                    else:
                        numCallsOrNew += 1
                        callMi := mi
                else if (nonForwarderInstructionTypes(t)):
                    if (i.getOpcode == Opcodes.GETSTATIC):
                        if (not allowPrivateCalls and owner == i.asInstanceOf[FieldInsnNode].owner): numCallsOrNew := 2
                    else: numCallsOrNew := 2
                # stop here: not forwarder or trivial

                # stop here: not forwarder or trivial
            if (numCallsOrNew > 1 or numBoxConv > paramTypes.length + 1): -1  # if numCallsOrNew > 0 then callMi is nonnull
            else if (numCallsOrNew == 0): if (numBoxConv == 0): 1 else: 3
            else if (callMi.nn.name == BCodeUtils.INSTANCE_CONSTRUCTOR_NAME): 2
            else if (numBoxConv > 0): 3
            else: 4

    def isPredefLoad(insn: AbstractInsnNode): Boolean =
        AnalysisUtils.isModuleLoad(insn, _ == PredefModule)

    val primitiveAsmTypeSortToBType: Map[Int, PrimitiveBType] =
        Map(
            (asm.Type.BOOLEAN, BOOL),
            (asm.Type.BYTE, BYTE),
            (asm.Type.CHAR, CHAR),
            (asm.Type.SHORT, SHORT),
            (asm.Type.INT, INT),
            (asm.Type.LONG, LONG),
            (asm.Type.FLOAT, FLOAT),
            (asm.Type.DOUBLE, DOUBLE)
        )

    private val ACC_DCE_DONE = 0x2000000
    """A pseudo-flag indicating if a MethodNode's unreachable code has been eliminated.

       The ASM Analyzer class does not compute any frame information for unreachable instructions.
       Transformations that use an analyzer (including inlining) therefore require unreachable code
       to be eliminated.

       This flag allows running dead code elimination whenever an analyzer is used. If the method
       is already optimized, DCE can return early.
    """

    def isDceDone(method: MethodNode): Boolean = (method.access & ACC_DCE_DONE) != 0
    def setDceDone(method: MethodNode): Unit = method.access |= ACC_DCE_DONE
    def clearDceDone(method: MethodNode): Unit = method.access &= ~ACC_DCE_DONE
    private val LABEL_REACHABLE_STATUS = 0x1000000
    private def isLabelFlagSet(l: LabelNode1, f: Int): Boolean = (l.flags & f) != 0
    private def setLabelFlag(l: LabelNode1, f: Int): Unit = l.flags |= f
    private def clearLabelFlag(l: LabelNode1, f: Int): Unit = l.flags &= ~f

    def isLabelReachable(label: LabelNode): Boolean =
        isLabelFlagSet(label.asInstanceOf[LabelNode1], LABEL_REACHABLE_STATUS)

    def setLabelReachable(label: LabelNode): Unit =
        setLabelFlag(label.asInstanceOf[LabelNode1], LABEL_REACHABLE_STATUS)

    def clearLabelReachable(label: LabelNode): Unit =
        clearLabelFlag(label.asInstanceOf[LabelNode1], LABEL_REACHABLE_STATUS)

    # ===

    # Please keep sorted
    lazy val modulesAllowSkipInitialization: Set[InternalName] =
        Set(ScalaPackageObject, "scala/Array$", "scala/Predef$", "scala/TupleXXL$", "scala/collection/ArrayOps$", "scala/collection/Iterable$", "scala/collection/Iterator$", "scala/collection/StringOps$", "scala/collection/immutable/IndexedSeq$", "scala/collection/immutable/LazyList$", "scala/collection/immutable/List$", "scala/collection/immutable/Nil$", "scala/collection/immutable/Range$", "scala/collection/immutable/Seq$", "scala/collection/immutable/Stream$", "scala/collection/immutable/Vector$", "scala/collection/mutable/StringBuilder$", "scala/math/BigDecimal$", "scala/math/BigInt$", "scala/math/Equiv$", "scala/math/Fractional$", "scala/math/Integral$", "scala/math/Numeric$", "scala/math/Ordered$", "scala/math/Ordering$", "scala/runtime/Arrays$", "scala/runtime/ScalaRunTime$", "scala/runtime/Scala3RunTime$", "scala/reflect/ClassTag$", "scala/reflect/ManifestFactory$", "scala/util/Either$", "scala/util/Left$", "scala/util/Right$") ++ (1 `to` Definitions.MaxTupleArity).map(n => s"scala/Tuple{n}$") ++ AnalysisUtils.primitiveTypes.keysIterator.map(n => s"scala/{n}$")

    # e.g., `val Range = collection.immutable.Range` in `scala` package object
    def isStdLibModuleAlias(mi: MethodInsnNode) =
        (mi.owner == ScalaPackageObject or mi.owner == PredefModule)
        and modulesAllowSkipInitialization(mi.desc.stripPrefix("()L").stripSuffix(";"))

    private val nonForwarderInstructionTypes: BitSet =
        from .AbstractInsnNode import *
        BitSet(FIELD_INSN, INVOKE_DYNAMIC_INSN, JUMP_INSN, IINC_INSN, TABLESWITCH_INSN, LOOKUPSWITCH_INSN)

    # ===

    def methodSignature(classInternalName: InternalName, name: String, desc: String): String =
        classInternalName + "::" + name + desc

    def methodSignature(classInternalName: InternalName, method: MethodNode): String =
        methodSignature(classInternalName, method.name, method.desc)

    def siteString(owner: String, method: String): String =
        c = owner.replace(c'/', c'.').replaceAll("\\$+", ".").replaceAll("\\.$", "")
        if (method.isEmpty): c else: s"{c}.{method}"

    # No point in trying to load SCoverage runtime counters, we shouldn't and can't inline them,
    # and warning about it is also not productive.
    def isSCoverage(classInternalName: InternalName): Boolean =
        classInternalName.startsWith("scala/runtime/coverage/")
