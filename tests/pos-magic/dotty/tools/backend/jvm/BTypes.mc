# package dotty.tools
# package backend
# package jvm
from java.util.concurrent import ConcurrentHashMap
from .org.objectweb import asm
from .dotty.tools.backend.jvm.BTypes import InternalName
from .dotty.tools.backend.jvm.BTypes.ClassBType import runtimeNullInternalName
from .dotty.tools.backend.jvm.opt import InlineInfoAttribute, OptimizerWarning
from .dotty.tools.dotc.core import Definitions
from scala.collection import SortedMap
from .org.objectweb.asm import Opcodes

#[*
 * The BTypes component defines The BType class hierarchy. BTypes encapsulates all type information
 * that is required after building the ASM nodes. This includes optimizations, generation of
 * InnerClass attributes and generation of stack map frames.
 *
 * This representation is immutable and independent of the compiler data structures, hence it can
 * be queried by concurrent threads.
]#

#[
 * Subtype check `this <:< other` on BTypes that takes into account the JVM built-in numeric
 * promotions (e.g. BYTE to INT). Its operation can be visualized more easily in terms of the
 * Java bytecode type hierarchy.
]#

# Array[Short]().isInstanceOf[Array[Int]] is false
# but Array[String]().isInstanceOf[Array[Object]] is true

# Quick test for Object to make a common case fast

# there are no bool/byte/short/char primitives at runtime, they are represented as ints.
# instructions like i2s are used to truncate, the result is again an int. conformsTo
# returns true for conversions that don't need a truncating instruction. see also emitT2T.
# note that for primitive arrays, Array[Short]().isInstanceOf[Array[Int]] is false.

# Approximate `lub`. The common type of two references is always ObjectReference.

# see (*) above

# we assert some properties. however, some of the linked ClassBType (members, superClass,
# interfaces) may not yet have an `_info` (initialization of cyclic structures). so we do a
# best-effort verification.

# See Definitions; we cannot depend on a Context here

# the static flag in the InnerClass table has a special meaning, see InnerClass comment

# interfaces conform to Object
# this is an interface, the other is some class other than object. interfaces cannot extend classes, so the result is false.
# else: this and other are both interfaces. continue to (*)

# the superclass of this class conforms to other
# this and other are both classes, and the superclass of this does not conform
# else: this is a class, the other is an interface. continue to (*)

# (*) check if some interface of this class conforms to other.

# exercised by test/files/run/t4761.scala

# Primitive classes have no super class. A ClassBType for those is only created when
# they are actually being compiled (e.g., when compiling scala/Boolean.scala).

# java.lang.Object and scala.AnyKind have no super either

# Concurrent map because stack map frames are computed when in the class writer, which
# might run on multiple classes concurrently.

# synchronized is required to ensure proper initialization of info.
# see comment on def info

# We first create and add the ClassBType to the hash map before computing its info. This
# allows initializing cyclic dependencies, see the comment on variable ClassBType._info.

object BTypes:
    sealed trait BType:
        """A BType is either a primitive type, a ClassBType, an ArrayBType of one of these, or a MethodType
           referring to BTypes.
        """
        override def toString: String =
            match self:
            case UNIT: "V"
            case BOOL: "Z"
            case CHAR: "C"
            case BYTE: "B"
            case SHORT: "S"
            case INT: "I"
            case FLOAT: "F"
            case LONG: "J"
            case DOUBLE: "D"
            case (c: ClassBType): "L" + c.internalName + ";"
            case ArrayBType(component): "[" + component
            case MethodBType(args, res): BTypes.methodDescriptor(args, res)

        def descriptor: String = toString
        """@return The Java descriptor of this type. Examples:
            - int: I
            - java.lang.String: Ljava/lang/String;
            - int[]: [I
            - Object m(String s, double d): (Ljava/lang/String;D)Ljava/lang/Object;
        """

        def size: Int =
            """@return 0 for void, 2 for long and double, 1 otherwise"""
            match self:
            case UNIT: 0
            case LONG | DOUBLE: 2
            case _: 1

        def isPrimitive: Boolean = self.isInstanceOf[PrimitiveBType]
        def isRef: Boolean = self.isInstanceOf[RefBType]
        def isArray: Boolean = self.isInstanceOf[ArrayBType]
        def isClass: Boolean = self.isInstanceOf[ClassBType]
        def isMethod: Boolean = self.isInstanceOf[MethodBType]
        def isNothing: Boolean
        def isNull: Boolean
        def isNonVoidPrimitiveType: Boolean = isPrimitive and self != UNIT

        def isIntSizedType: Boolean =
            self == BOOL or self == CHAR or self == BYTE or self == SHORT or self == INT

        def isIntegralType: Boolean =
            self == INT or self == BYTE or self == LONG or self == CHAR or self == SHORT

        def isNumericType: Boolean = isIntegralType or self == FLOAT or self == DOUBLE
        def isWideType: Boolean = size == 2

        def conformsTo(other: BType): Boolean =
            assert(isRef or isPrimitive, s"conformsTo cannot handle {self}")
            assert(other.isRef or other.isPrimitive, s"conformsTo cannot handle {other}")
            match self:
            case ArrayBType(component):
                match other:
                case ClassBType(name):
                    name == ClassBType.javaLangObjectInternalName or name == "java/lang/Cloneable"
                    or name == "java/io/Serializable"
                case ArrayBType(otherComponent):
                    if (component.isPrimitive or otherComponent.isPrimitive): component == otherComponent
                    else: component.conformsTo(otherComponent)
                case _: False
            case (classType: ClassBType):
                match other:
                case ClassBType(ClassBType.javaLangObjectInternalName): True
                case (otherClassType: ClassBType): classType.isSubtypeOf(otherClassType)
                case _: False
            case _:
                self == other or:
                    match (self, other):
                    case (BOOL, BYTE | SHORT | INT): True
                    case (BYTE, SHORT | INT): True
                    case (SHORT, INT): True
                    case (CHAR, INT): True
                    case _: False

        def maxType(other: BType, objectRef: BType): BType =
            """Compute the upper bound of two types.
               Takes promotions of numeric primitives into account.
            """
            match self:
            case (pt: PrimitiveBType): pt.maxValueType(other)
            case (_: ArrayBType) | (_: ClassBType):
                if self.isNothing: return other
                if other.isNothing: return self
                if self == other: return self
                assert(other.isRef, s"Cannot compute maxType: {self}, {other}")
                objectRef
            case (_: MethodBType): raise new IllegalArgumentException("Cannot take the max of a method type")

        private def loadStoreOpcodeOffset: Int =
            """See documentation of [[typedOpcode]].
               The numbers are taken from asm.Type.VOID_TYPE ff., the values are those shifted by << 8.
            """
            match self:
            case UNIT | INT: 0
            case BOOL | BYTE: 5
            case CHAR: 6
            case SHORT: 7
            case FLOAT: 2
            case LONG: 1
            case DOUBLE: 3
            case _: 4

        private def typedOpcodeOffset: Int =
            """See documentation of [[typedOpcode]].
               The numbers are taken from asm.Type.VOID_TYPE ff., the values are those shifted by << 16.
            """
            match self:
            case UNIT: 5
            case BOOL | CHAR | BYTE | SHORT | INT: 0
            case FLOAT: 2
            case LONG: 1
            case DOUBLE: 3
            case _: 4

        def typedOpcode(opcode: Int): Int =
            """Some JVM opcodes have typed variants. This method returns the correct opcode according to
               the type.

               @param opcode A JVM instruction opcode. This opcode must be one of ILOAD, ISTORE, IALOAD,
                             IASTORE, IADD, ISUB, IMUL, IDIV, IREM, INEG, ISHL, ISHR, IUSHR, IAND, IOR
                             IXOR and IRETURN.
               @return The opcode adapted to this java type. For example, if this type is `float` and
                       `opcode` is `IRETURN`, this method returns `FRETURN`.
            """
            if (opcode == asm.Opcodes.IALOAD or opcode == asm.Opcodes.IASTORE): opcode + loadStoreOpcodeOffset
            else: opcode + typedOpcodeOffset

        def toASMType: asm.Type =
            """The asm.Type corresponding to this BType.

               Note about asm.Type.getObjectType (*): For class types, the method expects the internal
               name, i.e. without the surrounding 'L' and ';'. For array types on the other hand, the
               method expects a full descriptor, for example "[Ljava/lang/String;".

               See method asm.Type.getType that creates an asm.Type from a type descriptor
                - for an OBJECT type, the 'L' and ';' are not part of the range of the created Type
                - for an ARRAY type, the full descriptor is part of the range
            """
            match self:
            case UNIT: asm.Type.VOID_TYPE
            case BOOL: asm.Type.BOOLEAN_TYPE
            case CHAR: asm.Type.CHAR_TYPE
            case BYTE: asm.Type.BYTE_TYPE
            case SHORT: asm.Type.SHORT_TYPE
            case INT: asm.Type.INT_TYPE
            case FLOAT: asm.Type.FLOAT_TYPE
            case LONG: asm.Type.LONG_TYPE
            case DOUBLE: asm.Type.DOUBLE_TYPE
            case (c: ClassBType): asm.Type.getObjectType(c.internalName)
            case (a: ArrayBType): asm.Type.getObjectType(a.descriptor)
            case (m: MethodBType): asm.Type.getMethodType(m.descriptor)

        def asRefBType: RefBType = self.asInstanceOf[RefBType]
        def asArrayBType: ArrayBType = self.asInstanceOf[ArrayBType]
        def asClassBType: ClassBType = self.asInstanceOf[ClassBType]
        def asPrimitiveBType: PrimitiveBType = self.asInstanceOf[PrimitiveBType]

    sealed trait PrimitiveBType(val name: String, val boxedClass: Class[?]) extends BType:
        def isNothing: Boolean = False
        def isNull: Boolean = False

        def maxValueType(other: BType): BType =
            """The upper bound of two primitive types. The `other` type has to be either a primitive
               type or Nothing.

               The maxValueType of (Char, Byte) and of (Char, Short) is Int, to encompass the negative
               values of Byte and Short. See ticket #2087.
            """
            def uncomparable: Nothing =
                raise new AssertionError(s"Cannot compute maxValueType: {self}, {other}")

            match other:
            case ClassBType("scala/runtime/Nothing$"): return self
            case _: ()
            if not other.isPrimitive: uncomparable
            if self == other: return self
            match self:
            case BYTE:
                if (other == CHAR): INT
                else if (other.isNumericType): other
                else: uncomparable
            case SHORT:
                match other:
                case BYTE: SHORT
                case CHAR: INT
                case INT | LONG | FLOAT | DOUBLE: other
                case _: uncomparable
            case CHAR:
                match other:
                case BYTE | SHORT: INT
                case INT | LONG | FLOAT | DOUBLE: other
                case _: uncomparable
            case INT:
                match other:
                case BYTE | SHORT | CHAR: INT
                case LONG | FLOAT | DOUBLE: other
                case _: uncomparable
            case LONG:
                match other:
                case INT | BYTE | LONG | CHAR | SHORT: LONG
                case DOUBLE: DOUBLE
                case FLOAT: FLOAT
                case _: uncomparable
            case FLOAT:
                if (other == DOUBLE): DOUBLE
                else if (other.isNumericType): FLOAT
                else: uncomparable
            case DOUBLE: if (other.isNumericType): DOUBLE else: uncomparable
            case UNIT | BOOL: uncomparable

    case object UNIT extends PrimitiveBType("Unit", classOf[java.lang.Void])
    case object BOOL extends PrimitiveBType("Boolean", classOf[java.lang.Boolean])
    case object CHAR extends PrimitiveBType("Char", classOf[java.lang.Character])
    case object BYTE extends PrimitiveBType("Byte", classOf[java.lang.Byte])
    case object SHORT extends PrimitiveBType("Short", classOf[java.lang.Short])
    case object INT extends PrimitiveBType("Int", classOf[java.lang.Integer])
    case object FLOAT extends PrimitiveBType("Float", classOf[java.lang.Float])
    case object LONG extends PrimitiveBType("Long", classOf[java.lang.Long])
    case object DOUBLE extends PrimitiveBType("Double", classOf[java.lang.Double])

    sealed trait RefBType extends BType:
        def classOrArrayType: String =
            """The class or array type of this reference type. Used for ANEWARRAY, MULTIANEWARRAY,
               INSTANCEOF and CHECKCAST instructions. Also used for emitting invokevirtual calls to
               (a: Array[T]).clone() for any T, see genApply.

               In contrast to the descriptor, this string does not contain the surrounding 'L' and ';' for
               class types, for example "java/lang/String".
               However, for array types, the full descriptor is used, for example "[Ljava/lang/String;".

               This can be verified for example using javap or ASMifier.
            """
            match self:
            case (c: ClassBType): c.internalName
            case (a: ArrayBType): a.descriptor

    case class ClassBType #[private]# (internalName: String) extends RefBType:
        """A ClassBType represents a class or interface type.
           Because created ClassBTypes need to be cached to ensure we have access to them by name while emitting bytecode (for LUBs),
           a ClassBType can only be created through ClassBType.Cache.
        """
        private var _info: ClassInfo | Null := None
        """Write-once variable allows initializing a cyclic graph of infos. This is required for
           nested classes. Example: for the definition `class A { class B }` we have

             B.info.nestedInfo.outerClass == A
             A.info.memberClasses contains B
        """

        def info: ClassInfo =
            assert(_info != None, s"ClassBType.info not yet assigned: {self}")
            _info.nn

        def info_=(i: ClassInfo): Unit =
            assert(_info == None, s"Cannot set ClassBType.info multiple times: {self}")
            _info := i
            checkInfoConsistency()

        private def checkInfoConsistency(): Unit =
            def ifInit(c: ClassBType)(p: ClassBType => Boolean): Boolean = c._info == None or p(c)
            def isJLO(t: ClassBType) = t.internalName == ClassBType.javaLangObjectInternalName
            assert(
                not ClassBType.isInternalPhantomType(internalName),
                s"Cannot create ClassBType for phantom type {self}"
            )
            assert(local:
                if (info.superClass.isEmpty): ClassBType.hasNoSuper(internalName)
                else if (isInterface): isJLO(info.superClass.get)
                else: not isJLO(self) and ifInit(info.superClass.get)(not _.isInterface)
            , s"Invalid superClass in {self}: {info.superClass}")
            assert(
                info.interfaces.forall(c => ifInit(c)(_.isInterface)),
                s"Invalid interfaces in {self}: {info.interfaces}"
            )
            assert(info.nestedClasses.forall(c => ifInit(c)(_.isNestedClass)), info.nestedClasses)

        def isNothing: Boolean = internalName == ClassBType.runtimeNothingInternalName
        def isNull: Boolean = internalName == ClassBType.runtimeNullInternalName

        def simpleName: String = internalName.split("/").last
        """@return The class name without the package prefix"""

        def isInterface: Boolean = (info.flags & asm.Opcodes.ACC_INTERFACE) != 0

        def superClassesChain: List[ClassBType] =
            """ The super class chain of this type, starting with Object, ending with `this`."""
            var res := List(self)
            var sc := info.superClass
            while (sc.nonEmpty):
                res ::= sc.get
                sc := sc.get.info.superClass
            res

        def packageInternalName: String =
            """The prefix of the internal name until the last '/', or the empty string."""
            name = internalName
            match name.lastIndexOf(c'/'):
            case -1: ""
            case i: name.substring(0, i)

        def isPublic: Boolean = (info.flags & asm.Opcodes.ACC_PUBLIC) != 0
        def isNestedClass: Boolean = info.nestedInfo.isDefined

        def enclosingNestedClassesChain: List[ClassBType] =
            match info.nestedInfo:
            case Some(ni): self :: ni.enclosingClass.enclosingNestedClassesChain
            case `None`: Nil

        def innerClassAttributeEntry: Option[InnerClassEntry] =
            info.nestedInfo.map:
                case NestedInfo(_, outerName, innerName, isStaticNestedClass):
                    def adjustStatic(flags: Int): Int =
                        (flags & ~Opcodes.ACC_STATIC | (if (isStaticNestedClass): Opcodes.ACC_STATIC else: 0)) & BCodeHelpers.INNER_CLASSES_FLAGS

                    InnerClassEntry(internalName, outerName.orNull, innerName.orNull, flags = adjustStatic(info.flags))

        def inlineInfoAttribute: InlineInfoAttribute = InlineInfoAttribute(info.inlineInfo)

        def isSubtypeOf(other: ClassBType): Boolean =
            if (self == other): return True
            if (isInterface):
                if (other.internalName == ClassBType.javaLangObjectInternalName): return True
                if (not other.isInterface): return False
            else:
                sc = info.superClass
                if (sc.isDefined and sc.get.isSubtypeOf(other)): return True
                if (not other.isInterface): return False
            info.interfaces.exists(_.isSubtypeOf(other))

        def jvmWiseLUB(other: ClassBType, objectRef: ClassBType): ClassBType =
            """Finding the least upper bound in agreement with the bytecode verifier
               Background:
                 http://gallium.inria.fr/~xleroy/publi/bytecode-verification-JAR.pdf
                 the jvm-languages thread gmane.comp.java.vm.languages/2293 (no longer online)
                 https://issues.scala-lang.org/browse/SI-3872
            """
            def isNotNullOrNothing(c: ClassBType) = not c.isNull and not c.isNothing
            assert(
                isNotNullOrNothing(self) and isNotNullOrNothing(other),
                s"jvmWiseLUB for null or nothing: {self} - {other}"
            )

            val res: ClassBType =
                match (self.isInterface, other.isInterface):
                case (True, True):
                    if (other.isSubtypeOf(self)): self
                    else if (self.isSubtypeOf(other)): other
                    else: objectRef
                case (True, False): if (other.isSubtypeOf(self)): self else: objectRef
                case (False, True): if (self.isSubtypeOf(other)): other else: objectRef
                case _: firstCommonSuffix(superClassesChain, other.superClassesChain, objectRef)

            assert(isNotNullOrNothing(res), s"jvmWiseLUB computed: {res}")
            res

        private def firstCommonSuffix(`as`: List[ClassBType], bs: List[ClassBType], objectRef: ClassBType): ClassBType =
            var chainA := `as`.tail
            var chainB := bs.tail
            var fcs := objectRef
            while (chainA.nonEmpty and chainB.nonEmpty and chainA.head == chainB.head):
                fcs := chainA.head
                chainA := chainA.tail
                chainB := chainB.tail
            fcs

    object ClassBType:
        private val runtimeNothingInternalName: String = Definitions.RuntimeNothingName.replace(c'.', c'/')
        private val runtimeNullInternalName: String = Definitions.RuntimeNullName.replace(c'.', c'/')
        val javaLangObjectInternalName: String = "java/lang/Object"
        val scalaRuntimeBoxesRunTimeInternalName: String = "scala/runtime/BoxesRunTime"

        private val hasNoSuper =
            Set(
                "scala/Unit",
                "scala/Boolean",
                "scala/Char",
                "scala/Byte",
                "scala/Short",
                "scala/Int",
                "scala/Float",
                "scala/Long",
                "scala/Double",
                javaLangObjectInternalName,
                "scala/AnyKind"
            )

        private val isInternalPhantomType = Set("scala/Null", "scala/Nothing")

        class Cache:
            private val cache = new ConcurrentHashMap[InternalName, ClassBType]

            def apply[T](internalName: InternalName)(init: ClassBType => Either[T, ClassInfo]): Either[T, ClassBType] =
                """Retrieve the `ClassBType` for the class with the given internal name, creating the entry if it doesn't
                   already exist in the cache

                   @param internalName The name of the class
                   @param init         Function to initialize the info of this `BType`. During execution of this function,
                                       code _may_ reenter into `apply(internalName, ...)` and retrieve the initializing
                                       `ClassBType`.

                   @tparam T           The type of the error result.
                   @return The `ClassBType`
                """
                cached = cache.get(internalName)
                if cached `ne` None: Right(cached)
                else:
                    newRes = new ClassBType(internalName)
                    newRes.synchronized:
                        match cache.putIfAbsent(internalName, newRes):
                        case None:
                            init(newRes).map: ci =>
                                newRes.info := ci
                                newRes
                        case old: Right(old)

            def apply(internalName: InternalName)(init: ClassBType => ClassInfo): ClassBType =
                """ Version of apply that cannot fail."""
                apply(internalName)(ct => Right(init(ct))).fold(_ => assert(False), identity)

            def previouslyConstructedClassBType(internalName: InternalName): Option[ClassBType] =
                """ Obtain a previously constructed ClassBType for a given internal name, or None if no such ClassBType was constructed."""
                Option(cache.get(internalName))

    case class ArrayBType(componentType: BType) extends RefBType:
        def isNothing: Boolean = False
        def isNull: Boolean = False

        def dimension: Int =
            match componentType:
            case (a: ArrayBType): 1 + a.dimension
            case _: 1

        def elementType: BType =
            match componentType:
            case (a: ArrayBType): a.elementType
            case t: t

    case class MethodBType(argumentTypes: List[BType], returnType: BType) extends BType:
        def isNothing: Boolean = False
        def isNull: Boolean = False

    type InternalName = String
    """A marker for strings that represent class internal names.
       Ideally the type would be incompatible with String, for example by making it a value class.
       But that would create overhead in a Collection[InternalName].
    """

    def methodDescriptor(argumentType: BType, returnType: BType): String =
        s"({argumentType}){returnType}"

    def methodDescriptor(argumentTypes: List[BType], returnType: BType): String =
        argumentTypes.mkString("(", "", ")" + returnType)
