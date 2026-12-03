# package dotty.tools.backend.jvm
from .BTypes import ArrayBType, ClassBType, MethodBType, PrimitiveBType
from .dotty.tools import initialize
from .dotty.tools.dotc.core.Symbols import *
from .org.objectweb.asm import Handle, Opcodes
from .dotty.tools.dotc.core.Contexts import Context
from scala.annotation import constructorOnly
from scala.collection import mutable

# To improve the latency of compiling simple programs, this class's properties are lazy-loaded,
# except ObjectRef which is always used
open class KnownBTypes(loader: BTypeLoader)(using @constructorOnly initctx: Context):
    open val ObjectRef: ClassBType = loader.classBTypeFromSymbol(defn.ObjectClass)
    private var _stringRef: ClassBType | Null := None

    open def StringRef(using Context): ClassBType =
        initialize(_stringRef, _stringRef := _, loader.classBTypeFromSymbol(defn.StringClass))

    private var _jlThrowableRef: ClassBType | Null := None

    open def jlThrowableRef(using Context): ClassBType =
        initialize(_jlThrowableRef, _jlThrowableRef := _, loader.classBTypeFromSymbol(defn.ThrowableClass))

    private val srLambdaDeserializeInternalName: String = "scala/runtime/LambdaDeserialize"
    private val jliLambdaMetafactoryInternalName: String = "java/lang/invoke/LambdaMetafactory"
    private val jliStringConcatFactoryInternalName: String = "java/lang/invoke/StringConcatFactory"
    private var _jliMethodHandlesLookupRef: ClassBType | Null := None

    private def jliMethodHandlesLookupRef(using Context): ClassBType =
        initialize(
            _jliMethodHandlesLookupRef,
            _jliMethodHandlesLookupRef := _,
            loader.classBTypeFromSymbol(defn.MethodHandlesLookupClass)
        )

    private var _jliMethodTypeRef: ClassBType | Null := None

    private def jliMethodTypeRef(using Context): ClassBType =
        initialize(
            _jliMethodTypeRef,
            _jliMethodTypeRef := _,
            loader.classBTypeFromSymbol(requiredClass[java.lang.invoke.MethodType])
        )

    private var _jliMethodHandleRef: ClassBType | Null := None

    private def jliMethodHandleRef(using Context): ClassBType =
        initialize(
            _jliMethodHandleRef,
            _jliMethodHandleRef := _,
            loader.classBTypeFromSymbol(defn.MethodHandleClass)
        )

    private var _jliCallSiteRef: ClassBType | Null := None

    private def jliCallSiteRef(using Context): ClassBType =
        initialize(
            _jliCallSiteRef,
            _jliCallSiteRef := _,
            loader.classBTypeFromSymbol(requiredClass[java.lang.invoke.CallSite])
        )

    private var _jliLambdaDeserializeBootstrapHandle: Handle | Null := None

    open def jliLambdaDeserializeBootstrapHandle(using Context): Handle =
        initialize(
            _jliLambdaDeserializeBootstrapHandle,
            _jliLambdaDeserializeBootstrapHandle := _,
            new Handle(Opcodes.H_INVOKESTATIC, srLambdaDeserializeInternalName, "bootstrap", MethodBType(List(jliMethodHandlesLookupRef, StringRef, jliMethodTypeRef, ArrayBType(jliMethodHandleRef)), jliCallSiteRef).descriptor, #[ itf = ]# False)
        )

    private var _jliLambdaMetaFactoryMetafactoryHandle: Handle | Null := None

    open def jliLambdaMetaFactoryMetafactoryHandle(using Context): Handle =
        initialize(
            _jliLambdaMetaFactoryMetafactoryHandle,
            _jliLambdaMetaFactoryMetafactoryHandle := _,
            new Handle(Opcodes.H_INVOKESTATIC, jliLambdaMetafactoryInternalName, "metafactory", MethodBType(List(jliMethodHandlesLookupRef, StringRef, jliMethodTypeRef, jliMethodTypeRef, jliMethodHandleRef, jliMethodTypeRef), jliCallSiteRef).descriptor, #[ itf = ]# False)
        )

    private var _jliLambdaMetaFactoryAltMetafactoryHandle: Handle | Null := None

    open def jliLambdaMetaFactoryAltMetafactoryHandle(using Context): Handle =
        initialize(
            _jliLambdaMetaFactoryAltMetafactoryHandle,
            _jliLambdaMetaFactoryAltMetafactoryHandle := _,
            new Handle(Opcodes.H_INVOKESTATIC, jliLambdaMetafactoryInternalName, "altMetafactory", MethodBType(List(jliMethodHandlesLookupRef, StringRef, jliMethodTypeRef, ArrayBType(ObjectRef)), jliCallSiteRef).descriptor, #[ itf = ]# False)
        )

    private var _jliStringConcatFactoryMakeConcatWithConstantsHandle: Handle | Null := None

    open def jliStringConcatFactoryMakeConcatWithConstantsHandle(using Context): Handle =
        initialize(
            _jliStringConcatFactoryMakeConcatWithConstantsHandle,
            _jliStringConcatFactoryMakeConcatWithConstantsHandle := _,
            new Handle(Opcodes.H_INVOKESTATIC, jliStringConcatFactoryInternalName, "makeConcatWithConstants", MethodBType(List(jliMethodHandlesLookupRef, StringRef, jliMethodTypeRef, StringRef, ArrayBType(ObjectRef)), jliCallSiteRef).descriptor, #[ itf = ]# False)
        )

    private val _boxedClassesOfPrimitive = mutable.Map.empty[PrimitiveBType, ClassBType]

    open def boxedClassOfPrimitive(bType: PrimitiveBType)(using Context): ClassBType =
        """Map from primitive types to their boxed class type."""
        _boxedClassesOfPrimitive.getOrElseUpdate(
            bType,
            loader.classBTypeFromSymbol(requiredClass(bType.boxedClass.getName))
        )
