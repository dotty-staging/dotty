# package dotty.tools
# package dotc
# package core
import scala.annotation.threadUnsafe as tu
from .Types import *
from .Contexts import *
from .Symbols import *
from .SymDenotations import *
from .StdNames import *
from .Names import *
from .Phases import *
from .Flags import *
from .Scopes import *
from .Decorators import *
from .NameOps import *
from .Periods import *
from .NullOpsDecorator import *
from .unpickleScala2.Scala2Unpickler import ensureConstructor
from scala.collection import mutable
from .collection import mutable
from .Denotations import SingleDenotation, staticRef
from .util import SimpleIdentityMap, SourceFile, NoSource
from .typer.ImportInfo import RootRef
from .Comments import Comment, docCtx
from .util.Spans import NoSpan
from .config import Feature
from .Symbols import requiredModuleRef
from .cc import CaptureSet, RetainingAnnotation, SafeRefs
from .ast.tpd import ref
from scala.annotation import tailrec
from scala.compiletime import uninitialized

object Definitions:
    val MaxTupleArity: Int = 22
    """ The maximum number of elements in a tuple or product.
        This should be removed once we go to hlists.
    """

    val MaxImplementedFunctionArity: Int = MaxTupleArity
    """ The maximum arity N of a function type that's implemented
        as a trait `scala.FunctionN`. Functions of higher arity are possible,
        but are mapped in erasure to functions taking a single parameter of type
        Object[].
        The limit 22 is chosen for Scala2x interop. It could be something
        else without affecting the set of programs that can be compiled.
    """

    #[
     * RuntimeNothingClass and RuntimeNullClass exist at run-time only.
     * They are the run-time manifestation (in method signatures only)
     * of what shows up as NothingClass (scala.Nothing) resp. NullClass (scala.Null) in Scala ASTs.
     * Therefore, when NothingClass or NullClass are to be emitted, a mapping is needed.
    ]#
    val RuntimeNothingName: String = "scala.runtime.Nothing$"
    val RuntimeNullName: String = "scala.runtime.Null$"

open class Definitions:
    """ A class defining symbols and types of standard definitions"""
    from .Definitions import *
    private var initCtx: Context := uninitialized
    private witness def currentContext[Dummy_so_its_a_def]: Context = initCtx

    private def newPermanentSymbol[N <: Name](owner: Symbol, name: N, flags: FlagSet, info: Type) =
        newSymbol(owner, name, flags | Permanent, info)

    private def newPermanentClassSymbol(owner: Symbol, name: TypeName, flags: FlagSet, infoFn: ClassSymbol => Type) =
        newClassSymbol(owner, name, flags | Permanent | NoInits | Open, infoFn)

    private def enterCompleteClassSymbol(owner: Symbol, name: TypeName, flags: FlagSet, parents: List[TypeRef]): ClassSymbol =
        enterCompleteClassSymbol(owner, name, flags, parents, newScope(owner.nestingLevel + 1))

    private def enterCompleteClassSymbol(owner: Symbol, name: TypeName, flags: FlagSet, parents: List[TypeRef], decls: Scope) =
        newCompleteClassSymbol(owner, name, flags | Permanent | NoInits | Open, parents, decls).entered

    private def enterTypeField(cls: ClassSymbol, name: TypeName, flags: FlagSet, scope: MutableScope): TypeSymbol =
        scope.enter(newPermanentSymbol(cls, name, flags, TypeBounds.empty))

    private def enterTypeParam(cls: ClassSymbol, name: TypeName, flags: FlagSet, scope: MutableScope): TypeSymbol =
        enterTypeField(cls, name, flags | ClassTypeParamCreationFlags, scope)

    private def enterSyntheticTypeParam(cls: ClassSymbol, paramFlags: FlagSet, scope: MutableScope, suffix: String = "T0") =
        enterTypeParam(cls, suffix.toTypeName, paramFlags, scope)

    # NOTE: Ideally we would write `parentConstrs: => Type*` but SIP-24 is only
    # implemented in Dotty and not in Scala 2.
    # See <http://docs.scala-lang.org/sips/pending/repeated-byname.html>.
    private def enterSpecialPolyClass(name: TypeName, paramFlags: FlagSet, parentConstrs: => Seq[Type]): ClassSymbol =
        completer =
            new LazyType:
                def complete(denot: SymDenotation)(using Context): Unit =
                    cls = denot.asClass.classSymbol
                    paramDecls = newScope
                    typeParam = enterSyntheticTypeParam(cls, paramFlags, paramDecls)

                    def instantiate(tpe: Type) =
                        if (tpe.typeParams.nonEmpty): tpe.appliedTo(typeParam.typeRef) else: tpe

                    parents = parentConstrs.toList `map` instantiate
                    denot.info := ClassInfo(ScalaPackageClass.thisType, cls, parents, paramDecls)

        newPermanentClassSymbol(ScalaPackageClass, name, Artifact, completer).entered

    private def newFunctionNType(name: TypeName): Symbol =
        """ The trait FunctionN and ContextFunctionN for some N
            @param  name   The name of the trait to be created

            FunctionN traits follow this template:

                trait FunctionN[-T0,...-T{N-1}, +R] extends Object {
                  def apply($x0: T0, ..., $x{N_1}: T{N-1}): R
                }

            That is, they follow the template given for Function2..Function22 in the
            standard library, but without `tupled` and `curried` methods and without
            a `toString`.

            ContextFunctionN traits follow this template:

                trait ContextFunctionN[-T0,...,-T{N-1}, +R] extends Object {
                  def apply(using $x0: T0, ..., $x{N_1}: T{N-1}): R
                }
            ImpureXYZFunctionN follow this template:

                type ImpureXYZFunctionN[-T0,...,-T{N-1}, +R] = XYZFunctionN[T0,...,T{N-1}, R]^{any}
        """
        impure = name.startsWith("Impure")

        completer =
            new LazyType:
                def complete(denot: SymDenotation)(using Context): Unit =
                    arity = name.functionArity
                    if impure:
                        argParamNames = List.tabulate(arity)(tpnme.syntheticTypeParamName)
                        argVariances = List.fill(arity)(Contravariant)
                        underlyingName = name.asSimpleName.drop(6)
                        underlyingClass = ScalaPackageVal.requiredClass(underlyingName)
                        denot.info :=
                            TypeAlias:
                                HKTypeLambda(argParamNames :+ "R".toTypeName, argVariances :+ Covariant)(
                                    tl => List.fill(arity + 1)(TypeBounds.empty),
                                    tl => AnnotatedType(
                                        underlyingClass.typeRef.appliedTo(tl.paramRefs),
                                        RetainingAnnotation(defn.RetainsCapAnnot)
                                    )
                                )
                    else:
                        cls = denot.asClass.classSymbol
                        decls = newScope
                        paramNamePrefix = tpnme.scala ++ str.NAME_JOIN ++ name ++ str.EXPAND_SEPARATOR

                        argParamRefs =
                            List.tabulate(arity): i =>
                                enterTypeParam(cls, paramNamePrefix ++ "T" ++ (i + 1).toString, Contravariant, decls).typeRef

                        resParamRef = enterTypeParam(cls, paramNamePrefix ++ "R", Covariant, decls).typeRef
                        methodType = MethodType.companion(isContextual = name.isContextFunction, isImplicit = False)
                        decls.enter(newMethod(cls, nme.apply, methodType(argParamRefs, resParamRef), Deferred))
                        denot.info := ClassInfo(ScalaPackageClass.thisType, cls, ObjectType :: Nil, decls)

        if impure: newPermanentSymbol(ScalaPackageClass, name, EmptyFlags, completer)
        else: newPermanentClassSymbol(ScalaPackageClass, name, Trait | NoInits, completer)

    private def newMethod(cls: ClassSymbol, name: TermName, info: Type, flags: FlagSet = EmptyFlags): TermSymbol =
        newPermanentSymbol(cls, name, flags | Method, info).asTerm

    private def enterMethod(cls: ClassSymbol, name: TermName, info: Type, flags: FlagSet = EmptyFlags): TermSymbol =
        newMethod(cls, name, info, flags).entered

    private def enterPermanentSymbol(name: Name, info: Type, flags: FlagSet = EmptyFlags): Symbol =
        sym = newPermanentSymbol(ScalaPackageClass, name, flags, info)
        ScalaPackageClass.currentPackageDecls.enter(sym)
        sym

    private def enterAliasType(name: TypeName, tpe: Type, flags: FlagSet = EmptyFlags): TypeSymbol =
        enterPermanentSymbol(name, TypeAlias(tpe), flags).asType

    private def enterBinaryAlias(name: TypeName, op: (Type, Type) => Type): TypeSymbol =
        enterAliasType(
            name,
            HKTypeLambda(TypeBounds.empty :: TypeBounds.empty :: Nil)(tl => op(tl.paramRefs(0), tl.paramRefs(1)))
        )

    private def enterPolyMethod(cls: ClassSymbol, name: TermName, typeParamCount: Int, resultTypeFn: PolyType => Type, flags: FlagSet = EmptyFlags, bounds: TypeBounds = TypeBounds.empty, useCompleter: Boolean = False) =
        tparamNames = PolyType.syntheticParamNames(typeParamCount)
        tparamInfos = tparamNames `map` (_ => bounds)
        def ptype = PolyType(tparamNames)(_ => tparamInfos, resultTypeFn)

        info =
            if (useCompleter):
                new LazyType:
                    def complete(denot: SymDenotation)(using Context): Unit = denot.info := ptype
            else: ptype

        enterMethod(cls, name, info, flags)

    private def enterT1ParameterlessMethod(cls: ClassSymbol, name: TermName, resultTypeFn: PolyType => Type, flags: FlagSet) =
        enterPolyMethod(cls, name, 1, resultTypeFn, flags)

    private def mkArityArray(name: String, arity: Int, countFrom: Int): Array[TypeRef | Null] =
        arr = new Array[TypeRef | Null](arity + 1)
        for i in countFrom `to` arity: arr(i) := requiredClassRef(name + i)
        arr

    private def completeClass(cls: ClassSymbol, ensureCtor: Boolean = True): ClassSymbol =
        if (ensureCtor): ensureConstructor(cls, cls.denot.asClass, EmptyScope)
        if (cls.linkedClass.exists): cls.linkedClass.markAbsent()
        cls

    @tu open lazy val RootClass: ClassSymbol =
        newPackageSymbol(NoSymbol, nme.ROOT, (root, rootcls) => ctx.base.rootLoader(root)).moduleClass.asClass

    @tu open lazy val RootPackage: TermSymbol =
        newSymbol(NoSymbol, nme.ROOTPKG, PackageCreationFlags, TypeRef(NoPrefix, RootClass))

    @tu open lazy val EmptyPackageVal: TermSymbol =
        newPackageSymbol(RootClass, nme.EMPTY_PACKAGE, (emptypkg, emptycls) => ctx.base.rootLoader(emptypkg)).entered

    @tu open lazy val EmptyPackageClass: ClassSymbol = EmptyPackageVal.moduleClass.asClass

    @tu open lazy val OpsPackageVal: TermSymbol =
        newCompletePackageSymbol(RootClass, nme.OPS_PACKAGE).entered
    """ A package in which we can place all methods and types that are interpreted specially by the compiler"""

    @tu open lazy val OpsPackageClass: ClassSymbol = OpsPackageVal.moduleClass.asClass
    @tu open lazy val ScalaPackageVal: TermSymbol = requiredPackage(nme.scala)

    @tu open lazy val ScalaPackageClass: ClassSymbol =
        cls = ScalaPackageVal.moduleClass.asClass
        cls.info.decls.openForMutations.useSynthesizer: name =>
            if (name.isTypeName and name.isSyntheticFunction): newFunctionNType(name.asTypeName)
            else if (name == tpnme.Null): synthesizeNullClass()
            else: NoSymbol
        cls

    @tu open lazy val ScalaPackageObject: Symbol = requiredModule("scala.package")
    @tu open lazy val ScalaRuntimePackageVal: TermSymbol = requiredPackage("scala.runtime")
    @tu open lazy val ScalaRuntimePackageClass: ClassSymbol = ScalaRuntimePackageVal.moduleClass.asClass
    @tu open lazy val JavaPackageVal: TermSymbol = requiredPackage(nme.java)
    @tu open lazy val JavaPackageClass: ClassSymbol = JavaPackageVal.moduleClass.asClass
    @tu open lazy val JavaLangPackageVal: TermSymbol = requiredPackage(jnme.JavaLang)
    @tu open lazy val JavaLangPackageClass: ClassSymbol = JavaLangPackageVal.moduleClass.asClass

    @tu open lazy val JavaMathPackageClass: ClassSymbol =
        requiredPackage("java.math").moduleClass.asClass

    @tu open lazy val JavaTimePackageClass: ClassSymbol =
        requiredPackage("java.time").moduleClass.asClass

    @tu open lazy val ScalaCollectionPackageClass: ClassSymbol =
        requiredPackage("scala.collection").moduleClass.asClass

    @tu open lazy val ScalaCollectionImmutablePackageClass: ClassSymbol =
        requiredPackage("scala.collection.immutable").moduleClass.asClass

    @tu open lazy val ScalaMathPackageClass: ClassSymbol =
        requiredPackage("scala.math").moduleClass.asClass

    @tu open lazy val ScalaUtilPackageClass: ClassSymbol =
        requiredPackage("scala.util").moduleClass.asClass

    @tu open lazy val ScalaSpecializePackageVal: TermSymbol = requiredPackage("scala.specialize")
    # fundamental modules
    @tu open lazy val SysPackage: Symbol = requiredModule("scala.sys.package")
    @tu open lazy val Sys_error: Symbol = SysPackage.moduleClass.requiredMethod(nme.error)
    @tu open lazy val ScalaXmlPackageClass: Symbol = getPackageClassIfDefined("scala.xml")
    @tu open lazy val CompiletimePackageClass: Symbol = requiredPackage("scala.compiletime").moduleClass
    @tu open lazy val Compiletime_codeOf: Symbol = CompiletimePackageClass.requiredMethod("codeOf")

    @tu open lazy val Compiletime_erasedValue: Symbol =
        CompiletimePackageClass.requiredMethod("erasedValue")

    @tu open lazy val Compiletime_uninitialized: Symbol =
        CompiletimePackageClass.requiredMethod("uninitialized")

    @tu open lazy val Compiletime_deferred: Symbol = CompiletimePackageClass.requiredMethod("deferred")
    @tu open lazy val Compiletime_error: Symbol = CompiletimePackageClass.requiredMethod(nme.error)

    @tu open lazy val Compiletime_requireConst: Symbol =
        CompiletimePackageClass.requiredMethod("requireConst")

    @tu open lazy val Compiletime_constValue: Symbol =
        CompiletimePackageClass.requiredMethod("constValue")

    @tu open lazy val Compiletime_constValueOpt: Symbol =
        CompiletimePackageClass.requiredMethod("constValueOpt")

    @tu open lazy val Compiletime_constValueTuple: Symbol =
        CompiletimePackageClass.requiredMethod("constValueTuple")

    @tu open lazy val Compiletime_summonFrom: Symbol =
        CompiletimePackageClass.requiredMethod("summonFrom")

    @tu open lazy val Compiletime_summonInline: Symbol =
        CompiletimePackageClass.requiredMethod("summonInline")

    @tu open lazy val Compiletime_summonAll: Symbol =
        CompiletimePackageClass.requiredMethod("summonAll")

    @tu open lazy val Compiletime_spec: Symbol = CompiletimePackageClass.requiredMethod("$spec")

    @tu open lazy val Compiletime_wrappedType: Symbol =
        CompiletimePackageClass.requiredMethod("$wrappedType")

    @tu open lazy val CompiletimeTestingPackage: Symbol = requiredPackage("scala.compiletime.testing")

    @tu open lazy val CompiletimeTesting_typeChecks: Symbol =
        CompiletimeTestingPackage.requiredMethod("typeChecks")

    @tu open lazy val CompiletimeTesting_typeCheckErrors: Symbol =
        CompiletimeTestingPackage.requiredMethod("typeCheckErrors")

    @tu open lazy val CompiletimeTesting_ErrorClass: ClassSymbol =
        requiredClass("scala.compiletime.testing.Error")

    @tu open lazy val CompiletimeTesting_Error: Symbol =
        requiredModule("scala.compiletime.testing.Error")

    @tu open lazy val CompiletimeTesting_Error_apply =
        CompiletimeTesting_Error.requiredMethod(nme.apply)

    @tu open lazy val CompiletimeTesting_ErrorKind: Symbol =
        requiredModule("scala.compiletime.testing.ErrorKind")

    @tu open lazy val CompiletimeTesting_ErrorKind_Parser: Symbol =
        CompiletimeTesting_ErrorKind.requiredMethod("Parser")

    @tu open lazy val CompiletimeTesting_ErrorKind_Typer: Symbol =
        CompiletimeTesting_ErrorKind.requiredMethod("Typer")

    @tu open lazy val CompiletimeOpsPackage: Symbol = requiredPackage("scala.compiletime.ops")

    @tu open lazy val CompiletimeOpsAnyModuleClass: Symbol =
        requiredModule("scala.compiletime.ops.any").moduleClass

    @tu open lazy val CompiletimeOpsIntModuleClass: Symbol =
        requiredModule("scala.compiletime.ops.int").moduleClass

    @tu open lazy val CompiletimeOpsLongModuleClass: Symbol =
        requiredModule("scala.compiletime.ops.long").moduleClass

    @tu open lazy val CompiletimeOpsFloatModuleClass: Symbol =
        requiredModule("scala.compiletime.ops.float").moduleClass

    @tu open lazy val CompiletimeOpsDoubleModuleClass: Symbol =
        requiredModule("scala.compiletime.ops.double").moduleClass

    @tu open lazy val CompiletimeOpsStringModuleClass: Symbol =
        requiredModule("scala.compiletime.ops.string").moduleClass

    @tu open lazy val CompiletimeOpsBooleanModuleClass: Symbol =
        requiredModule("scala.compiletime.ops.boolean").moduleClass

    @tu open lazy val ErasedClass: ClassSymbol = requiredClass("scala.compiletime.Erased")
    @tu open lazy val MagicPackage: Symbol = requiredPackage("magic")
    @tu open lazy val Magic_c: Symbol = MagicPackage.requiredMethod("c")
    @tu open lazy val Magic_local: Symbol = MagicPackage.requiredMethod("local")
    @tu open lazy val MagicComptimePackage: Symbol = requiredPackage("magic.comptime")

    @tu open lazy val MagicInternalModuleClass: Symbol =
        requiredModule("magic.comptime.internal").moduleClass

    @tu open lazy val Magic_not: Symbol = MagicInternalModuleClass.requiredMethod("not")
    @tu open lazy val Magic_and: Symbol = MagicInternalModuleClass.requiredMethod("and")
    @tu open lazy val Magic_or: Symbol = MagicInternalModuleClass.requiredMethod("or")
    @tu open lazy val Magic_is: Symbol = MagicInternalModuleClass.requiredMethod("is")

    @tu open lazy val AnyClass: ClassSymbol =
        completeClass(
            enterCompleteClassSymbol(ScalaPackageClass, tpnme.Any, Abstract | TransparentType, Nil),
            ensureCtor = False
        )
    """ Note: We cannot have same named methods defined in Object and Any (and AnyVal, for that matter)
        because after erasure the Any and AnyVal references get remapped to the Object methods
        which would result in a double binding assertion failure.
       Instead we do the following:

        - Have some methods exist only in Any, and remap them with the Erasure denotation
          transformer to be owned by Object.
        - Have other methods exist only in Object.
       To achieve this, we synthesize all Any and Object methods; Object methods no longer get
       loaded from a classfile.
    """

    open def AnyType: TypeRef = AnyClass.typeRef

    @tu open lazy val MatchableClass: ClassSymbol =
        completeClass(
            enterCompleteClassSymbol(ScalaPackageClass, tpnme.Matchable, Trait | TransparentType, AnyType :: Nil),
            ensureCtor = False
        )

    open def MatchableType: TypeRef = MatchableClass.typeRef
    @tu open lazy val AnyValClass: ClassSymbol = requiredClass("scala.AnyVal")

    extension (sym: TermSymbol):
        private def deprecatedUniversalMethod(replacement: String): TermSymbol =
            if ctx.explicitNulls:
                from .dotty.tools.dotc.ast import tpd
                from .Constants import Constant
                from .Annotations import Annotation

                message =
                    s"Any.{sym.name} does not handle `null` nor equality of primitive numbers; use {replacement} instead"

                sym.addAnnotation:
                    Annotation.deferredSymAndTree(DeprecatedAnnot):
                        tpd.New(
                            DeprecatedAnnot.typeRef,
                            tpd.Literal(Constant(message)) :: tpd.Literal(Constant("3.10.0")) :: Nil
                        )
            sym

    open def AnyValType: TypeRef = AnyValClass.typeRef
    @tu open lazy val Any_== : TermSymbol = enterMethod(AnyClass, nme.EQ, methOfAny(BooleanType), Final)
    @tu open lazy val Any_!= : TermSymbol = enterMethod(AnyClass, nme.NE, methOfAny(BooleanType), Final)

    @tu open lazy val Any_equals: TermSymbol =
        enterMethod(AnyClass, nme.equals_, methOfAny(BooleanType)).deprecatedUniversalMethod("==")

    @tu open lazy val Any_hashCode: TermSymbol =
        enterMethod(AnyClass, nme.hashCode_, MethodType(Nil, IntType)).deprecatedUniversalMethod("##")

    @tu open lazy val Any_toString: TermSymbol =
        enterMethod(AnyClass, nme.toString_, MethodType(Nil, StringType))

    @tu open lazy val `Any_##`: TermSymbol =
        enterMethod(AnyClass, nme.HASHHASH, ExprType(IntType), Final)

    @tu open lazy val Any_isInstanceOf: TermSymbol =
        enterT1ParameterlessMethod(AnyClass, nme.isInstanceOf_, _ => BooleanType, Final)

    @tu open lazy val Any_asInstanceOf: TermSymbol =
        enterT1ParameterlessMethod(AnyClass, nme.asInstanceOf_, _.paramRefs(0), Final)

    @tu open lazy val Any_typeTest: TermSymbol =
        enterT1ParameterlessMethod(
            AnyClass,
            nme.isInstanceOfPM,
            _ => BooleanType,
            Final | SyntheticArtifact
        )

    @tu open lazy val Any_typeCast: TermSymbol =
        enterT1ParameterlessMethod(
            AnyClass,
            nme.asInstanceOfPM,
            _.paramRefs(0),
            Final | SyntheticArtifact | StableRealizable
        )

    # generated by pattern matcher and explicit nulls, eliminated by erasure

    @tu open lazy val Any_getClass: TermSymbol =
        """ def getClass[A >: this.type](): Class[? <: A]"""
        enterPolyMethod(
            AnyClass,
            nme.getClass_,
            1,
            pt => MethodType(Nil, ClassClass.typeRef.appliedTo(TypeBounds.upper(pt.paramRefs(0)))),
            Final,
            bounds = TypeBounds.lower(AnyClass.thisType)
        )

    open def AnyMethods: List[TermSymbol] =
        List(
            Any_==,
            Any_!=,
            Any_equals,
            Any_hashCode,
            Any_toString,
            `Any_##`,
            Any_getClass,
            Any_isInstanceOf,
            Any_asInstanceOf,
            Any_typeTest,
            Any_typeCast
        )

    @tu open lazy val ObjectClass: ClassSymbol =
        cls = requiredClass("java.lang.Object")
        assert(not cls.isCompleted, "race for completing java.lang.Object")
        cls.info := ClassInfo(cls.owner.thisType, cls, List(AnyType, MatchableType), newScope)
        cls.setFlag(NoInits | JavaDefined | TransparentType)
        ensureConstructor(cls, cls.denot.asClass, EmptyScope)
        companion = JavaLangPackageVal.info.decl(nme.Object).symbol.asTerm
        NamerOps.makeConstructorCompanion(companion, cls)
        cls

    open def ObjectType: TypeRef = ObjectClass.typeRef

    @tu open lazy val FromJavaObjectSymbol: TypeSymbol =
        """ A type alias of Object used to represent any reference to Object in a Java
            signature, the secret sauce is that subtype checking treats it specially:

              tp <:< FromJavaObject

            is equivalent to:

              tp <:< Any

            This is useful to avoid usability problems when interacting with Java
            code where Object is the top type. This is safe because this type will
            only appear in signatures of Java definitions in positions where `Object`
            might appear, let's enumerate all possible cases this gives us:

            1. At the top level:

                 ```
                 // A.java
                 void meth1(Object arg) {}
                 <T> void meth2(T arg) {} // T implicitly extends Object

                 // B.scala
                 meth1(1) // OK
                 meth2(1) // OK
                 ```

               This is safe even though Int is not a subtype of Object, because Erasure
               will detect the mismatch and box the value type.

            2. In a class type parameter:

                 ```
                 // A.java
                 void meth3(scala.List<Object> arg) {}
                 <T> void meth4(scala.List<T> arg) {}

                 // B.scala
                 meth3(List[Int](1)) // OK
                 meth4(List[Int](1)) // OK
                 ```

               At erasure, type parameters are removed and value types are boxed.

            3. As the type parameter of an array:

                 ```
                 // A.java
                 void meth5(Object[] arg) {}
                 <T> void meth6(T[] arg) {}

                 // B.scala
                 meth5(Array[Int](1)) // error: Array[Int] is not a subtype of Array[Object]
                 meth6(Array[Int](1)) // error: Array[Int] is not a subtype of Array[T & Object]
                 ```


               This is a bit more subtle: at erasure, Arrays keep their type parameter,
               and primitive Arrays are not subtypes of reference Arrays on the JVM,
               so we can't pass an Array of Int where a reference Array is expected.
               Array is invariant in Scala, so `meth5` is safe even if we use `FromJavaObject`,
               but generic Arrays are treated specially: we always add `& Object` (and here
               we mean the normal java.lang.Object type) to these types when they come from
               Java signatures (see `translateJavaArrayElementType`), this ensure that `meth6`
               is safe to use.

            4. As the repeated argument of a varargs method:

                 ```
                 // A.java
                 void meth7(Object... args) {}
                 <T> void meth8(T... args) {}

                 // B.scala
                 meth7(1) // OK (creates a reference array)
                 meth8(1) // OK (creates a primitive array and copies it into a reference array at Erasure)
                 val ai = Array[Int](1)
                 meth7(ai: _*) // OK (will copy the array at Erasure)
                 meth8(ai*) // OK (will copy the array at Erasure)
                 ```

               Java repeated arguments are erased to arrays, so it would be safe to treat
               them in the same way: add an `& Object` to the parameter type to disallow
               passing primitives, but that would be very inconvenient as it is common to
               want to pass a primitive to an Object repeated argument (e.g.
               `String.format("foo: %d", 1)`). So instead we type them _without_ adding the
               `& Object` and let `ElimRepeated` and `Erasure` take care of doing any necessary adaptation
               (note that adapting a primitive array to a reference array requires
               copying the whole array, so this transformation only preserves semantics
               if the callee does not try to mutate the varargs array which is a reasonable
               assumption to make).


            This mechanism is similar to `ObjectTpeJavaRef` in Scala 2, except that we
            create a new symbol with its own name, this is needed because this type
            can show up in inferred types and therefore needs to be preserved when
            pickling so that unpickled trees pass `-Ycheck`.

            Note that by default we pretty-print `FromJavaObject` as `Object` or simply omit it
            if it's the sole upper-bound of a type parameter, use `-Yprint-debug` to explicitly
            display it.
        """
        newPermanentSymbol(OpsPackageClass, tpnme.FromJavaObject, JavaDefined, TypeAlias(ObjectType)).entered

    open def FromJavaObjectType: TypeRef = FromJavaObjectSymbol.typeRef

    @tu open lazy val FlexibleTypeSymbol: TypeSymbol =
        newPermanentSymbol(ScalaPackageClass, tpnme.FlexibleType, EmptyFlags, TypeBounds(HKTypeLambda(TypeBounds.empty :: Nil)(tl => OrNull(tl.paramRefs(0))), HKTypeLambda(TypeBounds.empty :: Nil)(tl => tl.paramRefs(0)))).entered

    open def FlexibleTypeType: TypeRef = FlexibleTypeSymbol.typeRef
    @tu open lazy val AnyRefAlias: TypeSymbol = enterAliasType(tpnme.AnyRef, ObjectType)
    open def AnyRefType: TypeRef = AnyRefAlias.typeRef

    @tu open lazy val Object_eq: TermSymbol =
        enterMethod(ObjectClass, nme.eq, methOfAnyRef(BooleanType), Final | Infix)

    @tu open lazy val Object_ne: TermSymbol =
        enterMethod(ObjectClass, nme.ne, methOfAnyRef(BooleanType), Final | Infix)

    @tu open lazy val Object_synchronized: TermSymbol =
        enterPolyMethod(
            ObjectClass,
            nme.synchronized_,
            1,
            pt => MethodType(List(pt.paramRefs(0)), pt.paramRefs(0)),
            Final
        )

    @tu open lazy val Object_clone: TermSymbol =
        enterMethod(ObjectClass, nme.clone_, MethodType(Nil, ObjectType), Protected)

    @tu open lazy val Object_finalize: TermSymbol =
        enterMethod(ObjectClass, nme.finalize_, MethodType(Nil, UnitType), Protected)

    @tu open lazy val Object_notify: TermSymbol =
        enterMethod(ObjectClass, nme.notify_, MethodType(Nil, UnitType), Final)

    @tu open lazy val Object_notifyAll: TermSymbol =
        enterMethod(ObjectClass, nme.notifyAll_, MethodType(Nil, UnitType), Final)

    @tu open lazy val Object_wait: TermSymbol =
        enterMethod(ObjectClass, nme.wait_, MethodType(Nil, UnitType), Final)

    @tu open lazy val Object_waitL: TermSymbol =
        enterMethod(ObjectClass, nme.wait_, MethodType(LongType :: Nil, UnitType), Final)

    @tu open lazy val Object_waitLI: TermSymbol =
        enterMethod(ObjectClass, nme.wait_, MethodType(LongType :: IntType :: Nil, UnitType), Final)

    # Non-deprecated overrides from Any
    @tu open lazy val Object_equals: TermSymbol =
        enterMethod(ObjectClass, nme.equals_, methOfAny(BooleanType), Override)

    @tu open lazy val Object_hashCode: TermSymbol =
        enterMethod(ObjectClass, nme.hashCode_, MethodType(Nil, IntType), Override)

    open def ObjectMethods: List[TermSymbol] =
        List(
            Object_eq,
            Object_ne,
            Object_synchronized,
            Object_clone,
            Object_finalize,
            Object_notify,
            Object_notifyAll,
            Object_wait,
            Object_waitL,
            Object_waitLI,
            Object_equals,
            Object_hashCode
        )

    @tu open lazy val pureMethods: List[TermSymbol] =
        """ Methods in Object and Any that do not have a side effect"""
        List(
            Any_==,
            Any_!=,
            Any_equals,
            Any_hashCode,
            Any_toString,
            `Any_##`,
            Any_getClass,
            Any_isInstanceOf,
            Any_typeTest,
            Object_eq,
            Object_ne
        )

    @tu open lazy val AnyKindClass: ClassSymbol =
        cls =
            newCompleteClassSymbol(
                ScalaPackageClass,
                tpnme.AnyKind,
                AbstractFinal | Permanent,
                Nil,
                newScope(0)
            )

        cls.entered

    open def AnyKindType: TypeRef = AnyKindClass.typeRef
    @tu open lazy val andType: TypeSymbol = enterBinaryAlias(tpnme.AND, AndType(_, _))
    @tu open lazy val orType: TypeSymbol = enterBinaryAlias(tpnme.OR, OrType(_, _, soft = False))

    @tu open lazy val CBCompanion: TypeSymbol =
        #[ type `<context-bound-companion>`[-Refs] ]# enterPermanentSymbol(tpnme.CBCompanion, TypeBounds(NothingType, HKTypeLambda(tpnme.syntheticTypeParamName(0) :: Nil)(tl => TypeBounds.empty :: Nil, tl => AnyType))).asType

    @tu open lazy val throwMethod: TermSymbol =
        """ Method representing a throw"""
        enterMethod(OpsPackageClass, nme.THROWkw, MethodType(List(ThrowableType), NothingType))

    @tu open lazy val spreadMethod =
        enterMethod(
            OpsPackageClass,
            nme.spread,
            PolyType(TypeBounds.empty :: Nil)(tl => MethodType(AnyType :: Nil, tl.paramRefs(0)))
        )

    @tu open lazy val magicBreak = enterMethod(OpsPackageClass, nme.`break`, MethodType(Nil, UnitType))

    @tu open lazy val magicContinue =
        enterMethod(OpsPackageClass, nme.`continue`, MethodType(Nil, UnitType))

    @tu open lazy val NothingClass: ClassSymbol =
        enterCompleteClassSymbol(ScalaPackageClass, tpnme.Nothing, AbstractFinal, List(AnyType))

    open def NothingType: TypeRef = NothingClass.typeRef
    @tu open lazy val NullClass: ClassSymbol = requiredClass("scala.Null")
    open def NullType: TypeRef = NullClass.typeRef

    private def synthesizeNullClass(): ClassSymbol =
        # When explicit-nulls is enabled, Null becomes a direct subtype of AnyVal
        completer =
            new LazyType:
                def complete(denot: SymDenotation)(using Context): Unit =
                    cls = denot.asClass.classSymbol
                    parents = if ctx.explicitNulls: AnyValType :: Nil else: ObjectType :: Nil
                    decls = newScope
                    denot.info := ClassInfo(ScalaPackageClass.thisType, cls, parents, decls)

        newPermanentClassSymbol(ScalaPackageClass, tpnme.Null, AbstractFinal, completer)

    @tu open lazy val RuntimeNothingClass: Symbol = requiredClass(RuntimeNothingName)
    @tu open lazy val RuntimeNullClass: Symbol = requiredClass(RuntimeNullName)
    @tu open lazy val InvokerModule = requiredModule("scala.runtime.coverage.Invoker")
    @tu open lazy val InvokedMethodRef = InvokerModule.requiredMethodRef("invoked")

    @tu open lazy val ImplicitScrutineeTypeSym =
        newPermanentSymbol(ScalaPackageClass, tpnme.IMPLICITkw, EmptyFlags, TypeBounds.empty).entered

    open def ImplicitScrutineeTypeRef: TypeRef = ImplicitScrutineeTypeSym.typeRef
    @tu open lazy val ScalaPredefModule: Symbol = requiredModule("scala.Predef")
    @tu open lazy val Predef_conforms: Symbol = ScalaPredefModule.requiredMethod(nme.conforms_)
    @tu open lazy val Predef_classOf: Symbol = ScalaPredefModule.requiredMethod(nme.classOf)
    @tu open lazy val Predef_identity: Symbol = ScalaPredefModule.requiredMethod(nme.identity)
    @tu open lazy val Predef_undefined: Symbol = ScalaPredefModule.requiredMethod(nme.???)
    @tu open lazy val ScalaPredefModuleClass: ClassSymbol = ScalaPredefModule.moduleClass.asClass
    @tu open lazy val MagicModule: Symbol = requiredPackage("magic")
    @tu open lazy val MagicModuleClass: ClassSymbol = MagicModule.moduleClass.asClass
    @tu open lazy val SameTypeClass: ClassSymbol = requiredClass("scala.=:=")
    @tu open lazy val SameType_refl: Symbol = SameTypeClass.companionModule.requiredMethod(nme.refl)
    @tu open lazy val SubTypeClass: ClassSymbol = requiredClass("scala.<:<")
    @tu open lazy val SubType_refl: Symbol = SubTypeClass.companionModule.requiredMethod(nme.refl)
    @tu open lazy val DummyImplicitClass: ClassSymbol = requiredClass("scala.DummyImplicit")
    @tu open lazy val ScalaRuntimeModule: Symbol = requiredModule("scala.runtime.ScalaRunTime")
    open def runtimeMethodRef(name: PreName): TermRef = ScalaRuntimeModule.requiredMethodRef(name)
    open def ScalaRuntime_drop: Symbol = runtimeMethodRef(nme.drop).symbol
    @tu open lazy val ScalaRuntime__hashCode: Symbol = ScalaRuntimeModule.requiredMethod(nme._hashCode_)
    @tu open lazy val ScalaRuntime_toArray: Symbol = ScalaRuntimeModule.requiredMethod(nme.toArray)

    @tu open lazy val ScalaRuntime_toObjectArray: Symbol =
        ScalaRuntimeModule.requiredMethod(nme.toObjectArray)

    @tu open lazy val ScalaRuntime_anyClass: Symbol = ScalaRuntimeModule.requiredMethod(nme.anyClass)
    @tu open lazy val MurmurHash3Module: Symbol = requiredModule("scala.util.hashing.MurmurHash3")

    @tu open lazy val MurmurHash3_productHash =
        MurmurHash3Module.info.member(termName("productHash")).suchThat(_.info.firstParamTypes.size == 3).symbol

    @tu open lazy val BoxesRunTimeModule: Symbol = requiredModule("scala.runtime.BoxesRunTime")

    @tu open lazy val BoxesRunTimeModule_externalEquals: Symbol =
        BoxesRunTimeModule.info.decl(nme.equals_).suchThat(toDenot(_).info.firstParamTypes.size == 2).symbol

    @tu open lazy val ScalaStaticsModule: Symbol = requiredModule("scala.runtime.Statics")
    open def staticsMethodRef(name: PreName): TermRef = ScalaStaticsModule.requiredMethodRef(name)
    open def staticsMethod(name: PreName): TermSymbol = ScalaStaticsModule.requiredMethod(name)
    @tu open lazy val DottyArraysModule: Symbol = requiredModule("scala.runtime.Arrays")

    @tu open lazy val newGenericArrayMethod: TermSymbol =
        DottyArraysModule.requiredMethod("newGenericArray")

    @tu open lazy val newArrayMethod: TermSymbol = DottyArraysModule.requiredMethod("newArray")
    @tu open lazy val VarArgsBuilderModule: Symbol = requiredModule("scala.runtime.VarArgsBuilder")
    open def getWrapVarargsArrayModule: Symbol = ScalaRuntimeModule

    # The set of all wrap{X, Ref}Array methods, where X is a value type
    open val WrapArrayMethods: PerRun[collection.Set[Symbol]] =
        new PerRun(local:
            methodNames = ScalaValueTypes.map(ast.tpd.wrapArrayMethodName) `union` Set(nme.wrapRefArray)
            methodNames.map(getWrapVarargsArrayModule.requiredMethod(_))
        )

    @tu open lazy val ListClass: Symbol = requiredClass("scala.collection.immutable.List")
    open def ListType: TypeRef = ListClass.typeRef
    @tu open lazy val ListModule: Symbol = requiredModule("scala.collection.immutable.List")
    @tu open lazy val ListModule_apply: Symbol = ListModule.requiredMethod(nme.apply)
    open def ListModuleAlias: Symbol = ScalaPackageClass.requiredMethod(nme.List)
    @tu open lazy val NilModule: Symbol = requiredModule("scala.collection.immutable.Nil")
    open def NilType: TermRef = NilModule.termRef
    @tu open lazy val ConsClass: Symbol = requiredClass("scala.collection.immutable.::")
    open def ConsType: TypeRef = ConsClass.typeRef
    @tu open lazy val SeqFactoryClass: Symbol = requiredClass("scala.collection.SeqFactory")
    @tu open lazy val PreciseClass: ClassSymbol = requiredClass("scala.Precise")

    @tu open lazy val SingletonClass: ClassSymbol =
        # needed as a synthetic class because Scala 2.x refers to it in classfiles
        # but does not define it as an explicit class.
        cls =
            enterCompleteClassSymbol(
                ScalaPackageClass,
                tpnme.Singleton,
                PureInterfaceCreationFlags | Final,
                List(AnyType)
            )

        enterTypeField(cls, tpnme.Self, Deferred, cls.info.decls.openForMutations)
        cls

    @tu open lazy val SingletonType: TypeRef = SingletonClass.typeRef

    @tu open lazy val MaybeCapabilityAnnot: ClassSymbol =
        completeClass:
            enterCompleteClassSymbol(
                ScalaPackageClass,
                tpnme.maybeCapability,
                Final,
                List(ObjectType, StaticAnnotationClass.typeRef)
            )

    @tu open lazy val CollectionSeqType: TypeRef = requiredClassRef("scala.collection.Seq")
    @tu open lazy val SeqType: TypeRef = requiredClassRef("scala.collection.immutable.Seq")
    @tu open lazy val SeqModule: Symbol = requiredModule("scala.collection.immutable.Seq")
    @tu open lazy val SeqModule_apply: Symbol = SeqModule.requiredMethod(nme.apply)
    open def SeqModuleAlias: Symbol = ScalaPackageClass.requiredMethod(nme.Seq)
    open def SeqClass(using Context): ClassSymbol = SeqType.symbol.asClass
    @tu open lazy val Seq_apply: Symbol = SeqClass.requiredMethod(nme.apply)
    @tu open lazy val Seq_head: Symbol = SeqClass.requiredMethod(nme.head)
    @tu open lazy val Seq_drop: Symbol = SeqClass.requiredMethod(nme.drop)
    @tu open lazy val Seq_dropRight: Symbol = SeqClass.requiredMethod(nme.dropRight)
    @tu open lazy val Seq_takeRight: Symbol = SeqClass.requiredMethod(nme.takeRight)

    @tu open lazy val Seq_lengthCompare: Symbol =
        SeqClass.requiredMethod(nme.lengthCompare, List(IntType))

    @tu open lazy val Seq_length: Symbol = SeqClass.requiredMethod(nme.length)
    @tu open lazy val Seq_toSeq: Symbol = SeqClass.requiredMethod(nme.toSeq)
    @tu open lazy val SetClass = requiredClass("scala.collection.immutable.Set")
    @tu open lazy val MapClass = requiredClass("scala.collection.immutable.Map")
    @tu open lazy val StringOps: Symbol = requiredClass("scala.collection.StringOps")
    @tu open lazy val StringOps_format: Symbol = StringOps.requiredMethod(nme.format)
    @tu open lazy val ArrayType: TypeRef = requiredClassRef("scala.Array")
    open def ArrayClass(using Context): ClassSymbol = ArrayType.symbol.asClass
    @tu open lazy val Array_apply: Symbol = ArrayClass.requiredMethod(nme.apply)
    @tu open lazy val Array_update: Symbol = ArrayClass.requiredMethod(nme.update)
    @tu open lazy val Array_length: Symbol = ArrayClass.requiredMethod(nme.length)
    @tu open lazy val Array_clone: Symbol = ArrayClass.requiredMethod(nme.clone_)
    @tu open lazy val ArrayConstructor: Symbol = ArrayClass.requiredMethod(nme.CONSTRUCTOR)
    @tu open lazy val ArrayModule: Symbol = requiredModule("scala.Array")
    open def ArrayModuleClass: Symbol = ArrayModule.moduleClass

    @tu open lazy val Array_UnapplySeqWrapper: Symbol =
        ArrayModuleClass.requiredType("UnapplySeqWrapper")

    @tu open lazy val IArrayModule: Symbol = requiredModule("scala.IArray")
    open def IArrayModuleClass: Symbol = IArrayModule.moduleClass

    @tu open lazy val UnitType: TypeRef =
        valueTypeRef("scala.Unit", java.lang.Void.TYPE, UnitEnc, nme.specializedTypeNames.Void)

    open def UnitClass(using Context): ClassSymbol = UnitType.symbol.asClass
    open def UnitModuleClass(using Context): Symbol = UnitType.symbol.asClass.linkedClass

    @tu open lazy val BooleanType: TypeRef =
        valueTypeRef("scala.Boolean", java.lang.Boolean.TYPE, BooleanEnc, nme.specializedTypeNames.Boolean)

    open def BooleanClass(using Context): ClassSymbol = BooleanType.symbol.asClass
    @tu open lazy val Boolean_! : Symbol = BooleanClass.requiredMethod(nme.UNARY_!)
    @tu open lazy val Boolean_&& : Symbol = BooleanClass.requiredMethod(nme.ZAND)  # ### harmonize required... calls
    @tu open lazy val Boolean_|| : Symbol = BooleanClass.requiredMethod(nme.ZOR)

    @tu open lazy val Boolean_== : Symbol =
        BooleanClass.info.member(nme.EQ).suchThat:
            _.info.firstParamTypes.matchWith:
                case List(pt): pt.isRef(BooleanClass)
                case _: False
        .symbol

    @tu open lazy val Boolean_!= : Symbol =
        BooleanClass.info.member(nme.NE).suchThat:
            _.info.firstParamTypes.matchWith:
                case List(pt): pt.isRef(BooleanClass)
                case _: False
        .symbol

    @tu open lazy val ByteType: TypeRef =
        valueTypeRef("scala.Byte", java.lang.Byte.TYPE, ByteEnc, nme.specializedTypeNames.Byte)

    open def ByteClass(using Context): ClassSymbol = ByteType.symbol.asClass

    @tu open lazy val ShortType: TypeRef =
        valueTypeRef("scala.Short", java.lang.Short.TYPE, ShortEnc, nme.specializedTypeNames.Short)

    open def ShortClass(using Context): ClassSymbol = ShortType.symbol.asClass

    @tu open lazy val CharType: TypeRef =
        valueTypeRef("scala.Char", java.lang.Character.TYPE, CharEnc, nme.specializedTypeNames.Char)

    open def CharClass(using Context): ClassSymbol = CharType.symbol.asClass

    @tu open lazy val IntType: TypeRef =
        valueTypeRef("scala.Int", java.lang.Integer.TYPE, IntEnc, nme.specializedTypeNames.Int)

    open def IntClass(using Context): ClassSymbol = IntType.symbol.asClass
    @tu open lazy val Int_- : Symbol = IntClass.requiredMethod(nme.MINUS, List(IntType))
    @tu open lazy val Int_+ : Symbol = IntClass.requiredMethod(nme.PLUS, List(IntType))
    @tu open lazy val Int_/ : Symbol = IntClass.requiredMethod(nme.DIV, List(IntType))
    @tu open lazy val Int_* : Symbol = IntClass.requiredMethod(nme.MUL, List(IntType))
    @tu open lazy val Int_== : Symbol = IntClass.requiredMethod(nme.EQ, List(IntType))
    @tu open lazy val Int_>= : Symbol = IntClass.requiredMethod(nme.GE, List(IntType))
    @tu open lazy val Int_<= : Symbol = IntClass.requiredMethod(nme.LE, List(IntType))
    @tu open lazy val Int_> : Symbol = IntClass.requiredMethod(nme.GT, List(IntType))

    @tu open lazy val LongType: TypeRef =
        valueTypeRef("scala.Long", java.lang.Long.TYPE, LongEnc, nme.specializedTypeNames.Long)

    open def LongClass(using Context): ClassSymbol = LongType.symbol.asClass
    @tu open lazy val Long_+ : Symbol = LongClass.requiredMethod(nme.PLUS, List(LongType))
    @tu open lazy val Long_* : Symbol = LongClass.requiredMethod(nme.MUL, List(LongType))
    @tu open lazy val Long_/ : Symbol = LongClass.requiredMethod(nme.DIV, List(LongType))

    @tu open lazy val FloatType: TypeRef =
        valueTypeRef("scala.Float", java.lang.Float.TYPE, FloatEnc, nme.specializedTypeNames.Float)

    open def FloatClass(using Context): ClassSymbol = FloatType.symbol.asClass

    @tu open lazy val DoubleType: TypeRef =
        valueTypeRef("scala.Double", java.lang.Double.TYPE, DoubleEnc, nme.specializedTypeNames.Double)

    open def DoubleClass(using Context): ClassSymbol = DoubleType.symbol.asClass
    @tu open lazy val BoxedUnitClass: ClassSymbol = requiredClass("scala.runtime.BoxedUnit")

    open def BoxedUnit_UNIT(using Context): TermSymbol =
        BoxedUnitClass.linkedClass.requiredValue("UNIT")

    open def BoxedUnit_TYPE(using Context): TermSymbol =
        BoxedUnitClass.linkedClass.requiredValue("TYPE")

    @tu open lazy val BoxedBooleanClass: ClassSymbol = requiredClass("java.lang.Boolean")
    @tu open lazy val BoxedByteClass: ClassSymbol = requiredClass("java.lang.Byte")
    @tu open lazy val BoxedShortClass: ClassSymbol = requiredClass("java.lang.Short")
    @tu open lazy val BoxedCharClass: ClassSymbol = requiredClass("java.lang.Character")
    @tu open lazy val BoxedIntClass: ClassSymbol = requiredClass("java.lang.Integer")
    @tu open lazy val BoxedLongClass: ClassSymbol = requiredClass("java.lang.Long")
    @tu open lazy val BoxedFloatClass: ClassSymbol = requiredClass("java.lang.Float")
    @tu open lazy val BoxedDoubleClass: ClassSymbol = requiredClass("java.lang.Double")
    @tu open lazy val BoxedBooleanModule: TermSymbol = requiredModule("java.lang.Boolean")
    @tu open lazy val BoxedByteModule: TermSymbol = requiredModule("java.lang.Byte")
    @tu open lazy val BoxedShortModule: TermSymbol = requiredModule("java.lang.Short")
    @tu open lazy val BoxedCharModule: TermSymbol = requiredModule("java.lang.Character")
    @tu open lazy val BoxedIntModule: TermSymbol = requiredModule("java.lang.Integer")
    @tu open lazy val BoxedLongModule: TermSymbol = requiredModule("java.lang.Long")
    @tu open lazy val BoxedFloatModule: TermSymbol = requiredModule("java.lang.Float")
    @tu open lazy val BoxedDoubleModule: TermSymbol = requiredModule("java.lang.Double")
    @tu open lazy val BoxedUnitModule: TermSymbol = requiredModule("java.lang.Void")

    @tu open lazy val ByNameParamClass2x: ClassSymbol =
        enterSpecialPolyClass(tpnme.BYNAME_PARAM_CLASS, Covariant, Seq(AnyType))

    @tu open lazy val RepeatedParamClass: ClassSymbol =
        enterSpecialPolyClass(tpnme.REPEATED_PARAM_CLASS, Covariant, Seq(ObjectType, SeqType))

    # fundamental classes
    @tu open lazy val StringClass: ClassSymbol = requiredClass("java.lang.String")
    open def StringType: Type = StringClass.typeRef
    @tu open lazy val StringModule: Symbol = StringClass.linkedClass

    @tu open lazy val String_+ : TermSymbol =
        enterMethod(StringClass, nme.raw.PLUS, methOfAny(StringType), Final)

    @tu open lazy val String_valueOf_Object: Symbol =
        StringModule.info.member(nme.valueOf).suchThat:
            _.info.firstParamTypes.matchWith:
                case List(pt): pt.isAny or pt.stripNull().isAnyRef
                case _: False
        .symbol

    @tu open lazy val JavaCloneableClass: ClassSymbol = requiredClass("java.lang.Cloneable")

    @tu open lazy val NullPointerExceptionClass: ClassSymbol =
        requiredClass("java.lang.NullPointerException")

    @tu open lazy val IndexOutOfBoundsException: ClassSymbol =
        requiredClass("java.lang.IndexOutOfBoundsException")

    @tu open lazy val IndexOutOfBoundsExceptionType: Type = IndexOutOfBoundsException.typeRef

    @tu open lazy val IndexOutOfBoundsException_IntConstructor: TermSymbol =
        IndexOutOfBoundsException.info.member(nme.CONSTRUCTOR).suchThat:
            _.info.firstParamTypes.matchWith:
                case List(pt): pt.isRef(IntClass)
                case _: False
        .symbol.asTerm

    @tu open lazy val ClassClass: ClassSymbol = requiredClass("java.lang.Class")
    @tu open lazy val BoxedNumberClass: ClassSymbol = requiredClass("java.lang.Number")

    @tu open lazy val ClassCastExceptionClass: ClassSymbol =
        requiredClass("java.lang.ClassCastException")

    @tu open lazy val ClassCastExceptionClass_stringConstructor: TermSymbol =
        ClassCastExceptionClass.info.member(nme.CONSTRUCTOR).suchThat:
            _.info.firstParamTypes.matchWith:
                case List(pt): pt.stripNull().isRef(StringClass)
                case _: False
        .symbol.asTerm

    @tu open lazy val ArithmeticExceptionClass: ClassSymbol =
        requiredClass("java.lang.ArithmeticException")

    @tu open lazy val ArithmeticExceptionClass_stringConstructor: TermSymbol =
        ArithmeticExceptionClass.info.member(nme.CONSTRUCTOR).suchThat:
            _.info.firstParamTypes.matchWith:
                case List(pt): pt.stripNull().isRef(StringClass)
                case _: False
        .symbol.asTerm

    @tu open lazy val JavaSerializableClass: ClassSymbol = requiredClass("java.io.Serializable")
    @tu open lazy val ComparableClass: ClassSymbol = requiredClass("java.lang.Comparable")
    @tu open lazy val SystemClass: ClassSymbol = requiredClass("java.lang.System")
    @tu open lazy val SystemModule: Symbol = SystemClass.linkedClass
    @tu open lazy val NoSuchElementExceptionClass = requiredClass("java.util.NoSuchElementException")
    open def NoSuchElementExceptionType = NoSuchElementExceptionClass.typeRef

    @tu open lazy val IllegalArgumentExceptionClass =
        requiredClass("java.lang.IllegalArgumentException")

    open def IllegalArgumentExceptionType = IllegalArgumentExceptionClass.typeRef
    # in scalac modified to have Any as parent

    @tu open lazy val ThrowableType: TypeRef = requiredClassRef("java.lang.Throwable")
    open def ThrowableClass(using Context): ClassSymbol = ThrowableType.symbol.asClass
    @tu open lazy val ExceptionClass: ClassSymbol = requiredClass("java.lang.Exception")
    @tu open lazy val RuntimeExceptionClass: ClassSymbol = requiredClass("java.lang.RuntimeException")
    @tu open lazy val ErrorType: TypeRef = requiredClassRef("java.lang.Error")
    @tu open lazy val SerializableType: TypeRef = JavaSerializableClass.typeRef
    open def SerializableClass(using Context): ClassSymbol = SerializableType.symbol.asClass
    @tu open lazy val BigIntClass: ClassSymbol = requiredClass("scala.math.BigInt")
    @tu open lazy val BigDecimalClass: ClassSymbol = requiredClass("scala.math.BigDecimal")
    @tu open lazy val JavaBigIntegerClass: ClassSymbol = requiredClass("java.math.BigInteger")
    @tu open lazy val JavaBigDecimalClass: ClassSymbol = requiredClass("java.math.BigDecimal")
    @tu open lazy val JavaCalendarClass: ClassSymbol = requiredClass("java.util.Calendar")
    @tu open lazy val JavaDateClass: ClassSymbol = requiredClass("java.util.Date")
    @tu open lazy val JavaFormattableClass: ClassSymbol = requiredClass("java.util.Formattable")
    @tu open lazy val JavaRecordClass: Symbol = getClassIfDefined("java.lang.Record")

    @tu open lazy val JavaUtilObjectsClass: ClassSymbol =
        requiredModule("java.util.Objects").moduleClass.asClass

    open def Objects_hashCode(using Context): Symbol =
        JavaUtilObjectsClass.info.member(nme.hashCode_).suchThat(_.info.firstParamTypes.length == 1).symbol

    open def Objects_equals(using Context): Symbol =
        JavaUtilObjectsClass.info.member(nme.equals_).suchThat(_.info.firstParamTypes.length == 2).symbol

    open def Objects_toString(using Context): Symbol =
        JavaUtilObjectsClass.info.member(nme.toString_).suchThat(_.info.firstParamTypes.length == 1).symbol

    @tu open lazy val JavaEnumClass: ClassSymbol =
        cls = requiredClass("java.lang.Enum")
        # jl.Enum has a single constructor protected(name: String, ordinal: Int).
        # We remove the arguments from the primary constructor, and enter
        # a new constructor symbol with 2 arguments, so that both
        # `X extends jl.Enum[X]` and `X extends jl.Enum[X](name, ordinal)`
        # pass typer and go through jl.Enum-specific checks in RefChecks.
        match cls.infoOrCompleter:
        case (completer: ClassfileLoader):
            cls.info :=
                new ClassfileLoader(completer.classfile):
                    override def complete(root: SymDenotation)(using Context): Unit =
                        super.complete(root)
                        constr = cls.primaryConstructor

                        noArgInfo =
                            match constr.info:
                            case (info: PolyType):
                                match info.resType:
                                case (meth: MethodType):
                                    info.derivedLambdaType(resType = meth.derivedLambdaType(paramNames = Nil, paramInfos = Nil))

                        argConstr = constr.copy().entered
                        constr.info := noArgInfo
                        constr.termRef.recomputeDenot()
            cls

    open def JavaEnumType = JavaEnumClass.typeRef
    @tu open lazy val MethodHandleClass: ClassSymbol = requiredClass("java.lang.invoke.MethodHandle")
    @tu open lazy val MethodHandlesClass: TermSymbol = requiredModule("java.lang.invoke.MethodHandles")
    @tu open lazy val MethodHandles_lookup: Symbol = MethodHandlesClass.requiredMethod("lookup")

    @tu open lazy val MethodHandlesLookupClass: ClassSymbol =
        requiredClass("java.lang.invoke.MethodHandles.Lookup")

    @tu open lazy val MethodHandlesLookup_FindVarHandle: Symbol =
        MethodHandlesLookupClass.requiredMethod("findVarHandle")

    @tu open lazy val VarHandleClass: ClassSymbol = requiredClass("java.lang.invoke.VarHandle")

    @tu open lazy val StringBuilderClass: ClassSymbol =
        requiredClass("scala.collection.mutable.StringBuilder")

    @tu open lazy val MatchErrorClass: ClassSymbol = requiredClass("scala.MatchError")

    @tu open lazy val ConversionClass: ClassSymbol =
        requiredClass("scala.Conversion").typeRef.symbol.asClass

    @tu open lazy val ImplicitConversionClass: ClassSymbol = requiredClass("magic.ImplicitConversion")
    @tu open lazy val ConversionModule: Symbol = ConversionClass.companionModule
    @tu open lazy val ConversionModuleClass: ClassSymbol = ConversionModule.moduleClass.asClass
    @tu open lazy val Conversion_into: Symbol = ConversionModuleClass.requiredType("into")
    @tu open lazy val StringAddClass: ClassSymbol = requiredClass("scala.runtime.StringAdd")
    @tu open lazy val StringAdd_+ : Symbol = StringAddClass.requiredMethod(nme.raw.PLUS)
    @tu open lazy val SpecializedClass: ClassSymbol = requiredClass("scala.specialize.Specialized")
    @tu open lazy val SpecializedModule: Symbol = SpecializedClass.companionModule
    @tu open lazy val SpecializedModule_apply: Symbol = SpecializedModule.requiredMethod(nme.apply)
    @tu open lazy val StringContextClass: ClassSymbol = requiredClass("scala.StringContext")
    @tu open lazy val StringContext_s: Symbol = StringContextClass.requiredMethod(nme.s)
    @tu open lazy val StringContext_raw: Symbol = StringContextClass.requiredMethod(nme.raw_)
    @tu open lazy val StringContext_f: Symbol = StringContextClass.requiredMethod(nme.f)
    @tu open lazy val StringContext_parts: Symbol = StringContextClass.requiredMethod(nme.parts)
    @tu open lazy val StringContextModule: Symbol = StringContextClass.companionModule
    @tu open lazy val StringContextModule_apply: Symbol = StringContextModule.requiredMethod(nme.apply)

    @tu open lazy val StringContextModule_standardInterpolator: Symbol =
        StringContextModule.requiredMethod(nme.standardInterpolator)

    @tu open lazy val StringContextModule_processEscapes: Symbol =
        StringContextModule.requiredMethod(nme.processEscapes)

    @tu open lazy val PartialFunctionClass: ClassSymbol = requiredClass("scala.PartialFunction")
    @tu open lazy val PartialFunction_apply: Symbol = PartialFunctionClass.requiredMethod(nme.apply)

    @tu open lazy val PartialFunction_isDefinedAt: Symbol =
        PartialFunctionClass.requiredMethod(nme.isDefinedAt)

    @tu open lazy val PartialFunction_applyOrElse: Symbol =
        PartialFunctionClass.requiredMethod(nme.applyOrElse)

    @tu open lazy val AbstractPartialFunctionClass: ClassSymbol =
        requiredClass("scala.runtime.AbstractPartialFunction")

    @tu open lazy val FunctionXXLClass: ClassSymbol = requiredClass("scala.runtime.FunctionXXL")
    @tu open lazy val ScalaSymbolClass: ClassSymbol = requiredClass("scala.Symbol")
    @tu open lazy val DynamicClass: ClassSymbol = requiredClass("scala.Dynamic")
    @tu open lazy val OptionClass: ClassSymbol = requiredClass("scala.Option")
    @tu open lazy val SomeClass: ClassSymbol = requiredClass("scala.Some")
    @tu open lazy val NoneModule: Symbol = requiredModule("scala.None")
    @tu open lazy val EnumClass: ClassSymbol = requiredClass("scala.reflect.Enum")
    @tu open lazy val Enum_ordinal: Symbol = EnumClass.requiredMethod(nme.ordinal)

    @tu open lazy val EnumValueSerializationProxyClass: ClassSymbol =
        requiredClass("scala.runtime.EnumValueSerializationProxy")

    @tu open lazy val EnumValueSerializationProxyConstructor: TermSymbol =
        EnumValueSerializationProxyClass.requiredMethod(
            nme.CONSTRUCTOR,
            List(ClassType(TypeBounds.empty), IntType)
        )

    @tu open lazy val AppClass: ClassSymbol = requiredClass("scala.App")
    @tu open lazy val DelayedInitClass: ClassSymbol = requiredClass("scala.DelayedInit")
    @tu open lazy val ProductClass: ClassSymbol = requiredClass("scala.Product")
    @tu open lazy val Product_canEqual: Symbol = ProductClass.requiredMethod(nme.canEqual_)
    @tu open lazy val Product_productArity: Symbol = ProductClass.requiredMethod(nme.productArity)
    @tu open lazy val Product_productElement: Symbol = ProductClass.requiredMethod(nme.productElement)

    @tu open lazy val Product_productElementName: Symbol =
        ProductClass.requiredMethod(nme.productElementName)

    @tu open lazy val Product_productPrefix: Symbol = ProductClass.requiredMethod(nme.productPrefix)
    @tu open lazy val IteratorClass: ClassSymbol = requiredClass("scala.collection.Iterator")
    open def IteratorModule(using Context): Symbol = IteratorClass.companionModule

    @tu open lazy val ModuleSerializationProxyClass: ClassSymbol =
        requiredClass("scala.runtime.ModuleSerializationProxy")

    @tu open lazy val ModuleSerializationProxyConstructor: TermSymbol =
        ModuleSerializationProxyClass.requiredMethod(nme.CONSTRUCTOR, List(ClassType(TypeBounds.empty)))

    @tu open lazy val MirrorClass: ClassSymbol = requiredClass("scala.deriving.Mirror")
    @tu open lazy val Mirror_ProductClass: ClassSymbol = requiredClass("scala.deriving.Mirror.Product")

    @tu open lazy val Mirror_Product_fromProduct: Symbol =
        Mirror_ProductClass.requiredMethod(nme.fromProduct)

    @tu open lazy val Mirror_SumClass: ClassSymbol = requiredClass("scala.deriving.Mirror.Sum")

    @tu open lazy val Mirror_SingletonClass: ClassSymbol =
        requiredClass("scala.deriving.Mirror.Singleton")

    @tu open lazy val Mirror_SingletonProxyClass: ClassSymbol =
        requiredClass("scala.deriving.Mirror.SingletonProxy")

    @tu open lazy val LanguageModule: Symbol = requiredModule("scala.language")
    @tu open lazy val LanguageModuleClass: Symbol = LanguageModule.moduleClass.asClass
    @tu open lazy val LanguageExperimentalModule: Symbol = requiredModule("scala.language.experimental")
    @tu open lazy val LanguageDeprecatedModule: Symbol = requiredModule("scala.language.deprecated")

    @tu open lazy val NonLocalReturnControlClass: ClassSymbol =
        requiredClass("scala.runtime.NonLocalReturnControl")

    @tu open lazy val SelectableClass: ClassSymbol = requiredClass("scala.Selectable")

    @tu open lazy val WithoutPreciseParameterTypesClass: Symbol =
        requiredClass("scala.Selectable.WithoutPreciseParameterTypes")

    @tu open lazy val ManifestClass: ClassSymbol = requiredClass("scala.reflect.Manifest")
    @tu open lazy val ManifestFactoryModule: Symbol = requiredModule("scala.reflect.ManifestFactory")

    @tu open lazy val ClassManifestFactoryModule: Symbol =
        requiredModule("scala.reflect.ClassManifestFactory")

    @tu open lazy val OptManifestClass: ClassSymbol = requiredClass("scala.reflect.OptManifest")
    @tu open lazy val NoManifestModule: Symbol = requiredModule("scala.reflect.NoManifest")
    @tu open lazy val ReflectPackageClass: Symbol = requiredPackage("scala.reflect.package").moduleClass
    @tu open lazy val ClassTagClass: ClassSymbol = requiredClass("scala.reflect.ClassTag")
    @tu open lazy val ClassTagClass_unapply: Symbol = ClassTagClass.requiredMethod("unapply")
    @tu open lazy val ClassTagModule: Symbol = ClassTagClass.companionModule
    @tu open lazy val ClassTagModule_apply: Symbol = ClassTagModule.requiredMethod(nme.apply)
    @tu open lazy val ReflectSelectableTypeRef: TypeRef = requiredClassRef("scala.reflect.Selectable")

    @tu open lazy val TypeableType: TypeSymbol =
        requiredPackage("scala.reflect.Typeable$package").moduleClass.requiredType("Typeable")

    @tu open lazy val TypeTestClass: ClassSymbol = requiredClass("scala.reflect.TypeTest")
    @tu open lazy val TypeTest_unapply: Symbol = TypeTestClass.requiredMethod(nme.unapply)

    @tu open lazy val TypeTestModule_identity: Symbol =
        TypeTestClass.companionModule.requiredMethod(nme.identity)

    @tu open lazy val QuotedExprClass: ClassSymbol = requiredClass("scala.quoted.Expr")
    @tu open lazy val QuotesClass: ClassSymbol = requiredClass("scala.quoted.Quotes")
    @tu open lazy val Quotes_reflectModule: Symbol = QuotesClass.requiredClass("reflectModule")
    @tu open lazy val Quotes_reflect: Symbol = QuotesClass.requiredValue("reflect")
    @tu open lazy val Quotes_reflect_asTerm: Symbol = Quotes_reflect.requiredMethod("asTerm")
    @tu open lazy val Quotes_reflect_Apply: Symbol = Quotes_reflect.requiredValue("Apply")

    @tu open lazy val Quotes_reflect_Apply_apply: Symbol =
        Quotes_reflect_Apply.requiredMethod(nme.apply)

    @tu open lazy val Quotes_reflect_TypeApply: Symbol = Quotes_reflect.requiredValue("TypeApply")

    @tu open lazy val Quotes_reflect_TypeApply_apply: Symbol =
        Quotes_reflect_TypeApply.requiredMethod(nme.apply)

    @tu open lazy val Quotes_reflect_Assign: Symbol = Quotes_reflect.requiredValue("Assign")

    @tu open lazy val Quotes_reflect_Assign_apply: Symbol =
        Quotes_reflect_Assign.requiredMethod(nme.apply)

    @tu open lazy val Quotes_reflect_Inferred: Symbol = Quotes_reflect.requiredValue("Inferred")

    @tu open lazy val Quotes_reflect_Inferred_apply: Symbol =
        Quotes_reflect_Inferred.requiredMethod(nme.apply)

    @tu open lazy val Quotes_reflect_Literal: Symbol = Quotes_reflect.requiredValue("Literal")

    @tu open lazy val Quotes_reflect_Literal_apply: Symbol =
        Quotes_reflect_Literal.requiredMethod(nme.apply)

    @tu open lazy val Quotes_reflect_TreeMethods: Symbol = Quotes_reflect.requiredMethod("TreeMethods")

    @tu open lazy val Quotes_reflect_TreeMethods_asExpr: Symbol =
        Quotes_reflect_TreeMethods.requiredMethod("asExpr")

    @tu open lazy val Quotes_reflect_TypeRepr: Symbol = Quotes_reflect.requiredValue("TypeRepr")
    @tu open lazy val Quotes_reflect_TypeRepr_of: Symbol = Quotes_reflect_TypeRepr.requiredMethod("of")

    @tu open lazy val Quotes_reflect_TypeRepr_typeConstructorOf: Symbol =
        Quotes_reflect_TypeRepr.requiredMethod("typeConstructorOf")

    @tu open lazy val Quotes_reflect_TypeReprMethods: Symbol =
        Quotes_reflect.requiredValue("TypeReprMethods")

    @tu open lazy val Quotes_reflect_TypeReprMethods_asType: Symbol =
        Quotes_reflect_TypeReprMethods.requiredMethod("asType")

    @tu open lazy val Quotes_reflect_TypeTreeType: Symbol = Quotes_reflect.requiredType("TypeTree")
    @tu open lazy val Quotes_reflect_TermType: Symbol = Quotes_reflect.requiredType("Term")

    @tu open lazy val Quotes_reflect_BooleanConstant: Symbol =
        Quotes_reflect.requiredValue("BooleanConstant")

    @tu open lazy val Quotes_reflect_ByteConstant: Symbol = Quotes_reflect.requiredValue("ByteConstant")

    @tu open lazy val Quotes_reflect_ShortConstant: Symbol =
        Quotes_reflect.requiredValue("ShortConstant")

    @tu open lazy val Quotes_reflect_IntConstant: Symbol = Quotes_reflect.requiredValue("IntConstant")
    @tu open lazy val Quotes_reflect_LongConstant: Symbol = Quotes_reflect.requiredValue("LongConstant")

    @tu open lazy val Quotes_reflect_FloatConstant: Symbol =
        Quotes_reflect.requiredValue("FloatConstant")

    @tu open lazy val Quotes_reflect_DoubleConstant: Symbol =
        Quotes_reflect.requiredValue("DoubleConstant")

    @tu open lazy val Quotes_reflect_CharConstant: Symbol = Quotes_reflect.requiredValue("CharConstant")

    @tu open lazy val Quotes_reflect_StringConstant: Symbol =
        Quotes_reflect.requiredValue("StringConstant")

    @tu open lazy val Quotes_reflect_UnitConstant: Symbol = Quotes_reflect.requiredValue("UnitConstant")
    @tu open lazy val Quotes_reflect_NullConstant: Symbol = Quotes_reflect.requiredValue("NullConstant")

    @tu open lazy val Quotes_reflect_ClassOfConstant: Symbol =
        Quotes_reflect.requiredValue("ClassOfConstant")

    @tu open lazy val QuoteUnpicklerClass: ClassSymbol =
        requiredClass("scala.quoted.runtime.QuoteUnpickler")

    @tu open lazy val QuoteUnpickler_unpickleExprV2: Symbol =
        QuoteUnpicklerClass.requiredMethod("unpickleExprV2")

    @tu open lazy val QuoteUnpickler_unpickleTypeV2: Symbol =
        QuoteUnpicklerClass.requiredMethod("unpickleTypeV2")

    @tu open lazy val QuoteMatchingClass: ClassSymbol =
        requiredClass("scala.quoted.runtime.QuoteMatching")

    @tu open lazy val QuoteMatching_ExprMatch: Symbol = QuoteMatchingClass.requiredMethod("ExprMatch")

    @tu open lazy val QuoteMatching_ExprMatch_unapply: Symbol =
        QuoteMatchingClass.requiredClass("ExprMatchModule").requiredMethod(nme.unapply)

    @tu open lazy val QuoteMatching_TypeMatch: Symbol = QuoteMatchingClass.requiredMethod("TypeMatch")

    @tu open lazy val QuoteMatching_TypeMatch_unapply: Symbol =
        QuoteMatchingClass.requiredClass("TypeMatchModule").requiredMethod(nme.unapply)

    @tu open lazy val QuoteMatchingModule: Symbol = requiredModule("scala.quoted.runtime.QuoteMatching")
    @tu open lazy val QuoteMatching_KNil: Symbol = QuoteMatchingModule.requiredType("KNil")
    @tu open lazy val QuoteMatching_KCons: Symbol = QuoteMatchingModule.requiredType("KCons")
    @tu open lazy val ToExprModule: Symbol = requiredModule("scala.quoted.ToExpr")
    @tu open lazy val ToExprModule_BooleanToExpr: Symbol = ToExprModule.requiredMethod("BooleanToExpr")
    @tu open lazy val ToExprModule_ByteToExpr: Symbol = ToExprModule.requiredMethod("ByteToExpr")
    @tu open lazy val ToExprModule_ShortToExpr: Symbol = ToExprModule.requiredMethod("ShortToExpr")
    @tu open lazy val ToExprModule_IntToExpr: Symbol = ToExprModule.requiredMethod("IntToExpr")
    @tu open lazy val ToExprModule_LongToExpr: Symbol = ToExprModule.requiredMethod("LongToExpr")
    @tu open lazy val ToExprModule_FloatToExpr: Symbol = ToExprModule.requiredMethod("FloatToExpr")
    @tu open lazy val ToExprModule_DoubleToExpr: Symbol = ToExprModule.requiredMethod("DoubleToExpr")
    @tu open lazy val ToExprModule_CharToExpr: Symbol = ToExprModule.requiredMethod("CharToExpr")
    @tu open lazy val ToExprModule_StringToExpr: Symbol = ToExprModule.requiredMethod("StringToExpr")
    @tu open lazy val QuotedRuntimeModule: Symbol = requiredModule("scala.quoted.runtime.Expr")
    @tu open lazy val QuotedRuntime_exprQuote: Symbol = QuotedRuntimeModule.requiredMethod("quote")
    @tu open lazy val QuotedRuntime_exprSplice: Symbol = QuotedRuntimeModule.requiredMethod("splice")

    @tu open lazy val QuotedRuntime_exprNestedSplice: Symbol =
        QuotedRuntimeModule.requiredMethod("nestedSplice")

    @tu open lazy val QuotedRuntime_SplicedTypeAnnot: ClassSymbol =
        requiredClass("scala.quoted.runtime.SplicedType")

    @tu open lazy val QuotedRuntimePatterns: Symbol = requiredModule("scala.quoted.runtime.Patterns")

    @tu open lazy val QuotedRuntimePatterns_patternHole: Symbol =
        QuotedRuntimePatterns.requiredMethod("patternHole")

    @tu open lazy val QuotedRuntimePatterns_higherOrderHole: Symbol =
        QuotedRuntimePatterns.requiredMethod("higherOrderHole")

    @tu open lazy val QuotedRuntimePatterns_higherOrderHoleWithTypes: Symbol =
        QuotedRuntimePatterns.requiredMethod("higherOrderHoleWithTypes")

    @tu open lazy val QuotedRuntimePatterns_patternTypeAnnot: ClassSymbol =
        QuotedRuntimePatterns.requiredClass("patternType")

    @tu open lazy val QuotedRuntimePatterns_fromAboveAnnot: ClassSymbol =
        QuotedRuntimePatterns.requiredClass("fromAbove")

    @tu open lazy val QuotedTypeClass: ClassSymbol = requiredClass("scala.quoted.Type")
    @tu open lazy val QuotedType_splice: Symbol = QuotedTypeClass.requiredType(tpnme.Underlying)
    @tu open lazy val QuotedTypeModule: Symbol = QuotedTypeClass.companionModule
    @tu open lazy val QuotedTypeModule_of: Symbol = QuotedTypeModule.requiredMethod("of")

    @tu open lazy val MacroAnnotationClass: ClassSymbol =
        requiredClass("scala.annotation.MacroAnnotation")

    @tu open lazy val CanEqualClass: ClassSymbol =
        getClassIfDefined("scala.Eql").orElse(requiredClass("scala.CanEqual")).asClass

    open def CanEqual_canEqualAny(using Context): TermSymbol =
        methodName = if CanEqualClass.name == tpnme.Eql: nme.eqlAny else: nme.canEqualAny
        CanEqualClass.companionModule.requiredMethod(methodName)

    @tu open lazy val CanThrowClass: ClassSymbol = requiredClass("scala.CanThrow")
    @tu open lazy val throwsAlias: Symbol = ScalaRuntimePackageVal.requiredType(tpnme.THROWS)
    @tu open lazy val TypeBoxClass: ClassSymbol = requiredClass("scala.runtime.TypeBox")
    @tu open lazy val TypeBox_CAP: TypeSymbol = TypeBoxClass.requiredType(tpnme.CAP)
    @tu open lazy val MatchCaseClass: ClassSymbol = requiredClass("scala.runtime.MatchCase")
    @tu open lazy val NotGivenClass: ClassSymbol = requiredClass("scala.util.NotGiven")
    @tu open lazy val NotGiven_value: Symbol = NotGivenClass.companionModule.requiredMethod(nme.value)
    @tu open lazy val ValueOfClass: ClassSymbol = requiredClass("scala.ValueOf")
    @tu open lazy val FromDigitsClass: ClassSymbol = requiredClass("scala.util.FromDigits")

    @tu open lazy val FromDigits_WithRadixClass: ClassSymbol =
        requiredClass("scala.util.FromDigits.WithRadix")

    @tu open lazy val FromDigits_DecimalClass: ClassSymbol =
        requiredClass("scala.util.FromDigits.Decimal")

    @tu open lazy val FromDigits_FloatingClass: ClassSymbol =
        requiredClass("scala.util.FromDigits.Floating")

    @tu open lazy val XMLTopScopeModule: Symbol = requiredModule("scala.xml.TopScope")
    @tu open lazy val CommandLineParserModule: Symbol = requiredModule("scala.util.CommandLineParser")

    @tu open lazy val CLP_ParseError: ClassSymbol =
        CommandLineParserModule.requiredClass("ParseError").typeRef.symbol.asClass

    @tu open lazy val CLP_parseArgument: Symbol =
        CommandLineParserModule.requiredMethod("parseArgument")

    @tu open lazy val CLP_parseRemainingArguments: Symbol =
        CommandLineParserModule.requiredMethod("parseRemainingArguments")

    @tu open lazy val CLP_showError: Symbol = CommandLineParserModule.requiredMethod("showError")
    @tu open lazy val TupleTypeRef: TypeRef = requiredClassRef("scala.Tuple")
    open def TupleClass(using Context): ClassSymbol = TupleTypeRef.symbol.asClass
    @tu open lazy val Tuple_cons: Symbol = TupleClass.requiredMethod("*:")
    @tu open lazy val TupleModule: Symbol = requiredModule("scala.Tuple")
    @tu open lazy val EmptyTupleClass: Symbol = requiredClass("scala.EmptyTuple")
    @tu open lazy val EmptyTupleModule: Symbol = requiredModule("scala.EmptyTuple")
    @tu open lazy val NonEmptyTupleTypeRef: TypeRef = requiredClassRef("scala.NonEmptyTuple")
    open def NonEmptyTupleClass(using Context): ClassSymbol = NonEmptyTupleTypeRef.symbol.asClass
    open lazy val NonEmptyTuple_tail: Symbol = NonEmptyTupleClass.requiredMethod("tail")
    @tu open lazy val PairClass: ClassSymbol = requiredClass("scala.*:")
    @tu open lazy val PairClass_unapply: Symbol = PairClass.companionModule.requiredMethod("unapply")
    @tu open lazy val TupleXXLClass: ClassSymbol = requiredClass("scala.runtime.TupleXXL")
    open def TupleXXLModule(using Context): Symbol = TupleXXLClass.companionModule

    open def TupleXXL_fromIterator(using Context): Symbol =
        TupleXXLModule.requiredMethod("fromIterator")

    open def TupleXXL_unapplySeq(using Context): Symbol = TupleXXLModule.requiredMethod(nme.unapplySeq)
    @tu open lazy val NamedTupleModule = requiredModule("scala.NamedTuple")

    @tu open lazy val NamedTupleTypeRef: TypeRef =
        NamedTupleModule.termRef.select(tpnme.NamedTuple).asInstanceOf

    @tu open lazy val RuntimeTupleMirrorTypeRef: TypeRef = requiredClassRef("scala.runtime.TupleMirror")
    @tu open lazy val RuntimeTuplesModule: Symbol = requiredModule("scala.runtime.Tuples")
    @tu open lazy val RuntimeTuplesModuleClass: Symbol = RuntimeTuplesModule.moduleClass

    @tu open lazy val RuntimeTuples_consIterator: Symbol =
        RuntimeTuplesModule.requiredMethod("consIterator")

    @tu open lazy val RuntimeTuples_concatIterator: Symbol =
        RuntimeTuplesModule.requiredMethod("concatIterator")

    @tu open lazy val RuntimeTuples_apply: Symbol = RuntimeTuplesModule.requiredMethod("apply")
    @tu open lazy val RuntimeTuples_cons: Symbol = RuntimeTuplesModule.requiredMethod("cons")
    @tu open lazy val RuntimeTuples_size: Symbol = RuntimeTuplesModule.requiredMethod("size")
    @tu open lazy val RuntimeTuples_tail: Symbol = RuntimeTuplesModule.requiredMethod("tail")
    @tu open lazy val RuntimeTuples_concat: Symbol = RuntimeTuplesModule.requiredMethod("concat")
    @tu open lazy val RuntimeTuples_toArray: Symbol = RuntimeTuplesModule.requiredMethod("toArray")

    @tu open lazy val RuntimeTuples_productToArray: Symbol =
        RuntimeTuplesModule.requiredMethod("productToArray")

    @tu open lazy val RuntimeTuples_isInstanceOfTuple: Symbol =
        RuntimeTuplesModule.requiredMethod("isInstanceOfTuple")

    @tu open lazy val RuntimeTuples_isInstanceOfEmptyTuple: Symbol =
        RuntimeTuplesModule.requiredMethod("isInstanceOfEmptyTuple")

    @tu open lazy val RuntimeTuples_isInstanceOfNonEmptyTuple: Symbol =
        RuntimeTuplesModule.requiredMethod("isInstanceOfNonEmptyTuple")

    @tu open lazy val TupledFunctionTypeRef: TypeRef = requiredClassRef("scala.util.TupledFunction")
    open def TupledFunctionClass(using Context): ClassSymbol = TupledFunctionTypeRef.symbol.asClass

    open def RuntimeTupleFunctionsModule(using Context): Symbol =
        requiredModule("scala.runtime.TupledFunctions")

    @tu open lazy val boundaryModule: Symbol = requiredModule("scala.util.boundary")
    @tu open lazy val LabelClass: Symbol = requiredClass("scala.util.boundary.Label")
    @tu open lazy val BreakClass: Symbol = requiredClass("scala.util.boundary.Break")
    @tu open lazy val CapsModule: Symbol = requiredPackage("scala.caps")
    @tu open lazy val Caps_any: TermSymbol = CapsModule.requiredValue("any")
    @tu open lazy val Caps_fresh: TermSymbol = CapsModule.requiredValue("fresh")
    @tu open lazy val Caps_Capability: ClassSymbol = requiredClass("scala.caps.Capability")
    @tu open lazy val Caps_Classifier: ClassSymbol = requiredClass("scala.caps.Classifier")
    @tu open lazy val Caps_SharedCapability: ClassSymbol = requiredClass("scala.caps.SharedCapability")

    @tu open lazy val Caps_ExclusiveCapability: ClassSymbol =
        requiredClass("scala.caps.ExclusiveCapability")

    @tu open lazy val Caps_Control: ClassSymbol = requiredClass("scala.caps.Control")
    @tu open lazy val Caps_Stateful: ClassSymbol = requiredClass("scala.caps.Stateful")
    @tu open lazy val Caps_Unscoped: ClassSymbol = requiredClass("scala.caps.Unscoped")
    @tu open lazy val Caps_Mutable: ClassSymbol = requiredClass("scala.caps.Mutable")
    @tu open lazy val Caps_CapSet: ClassSymbol = requiredClass("scala.caps.CapSet")
    @tu open lazy val CapsInternalModule: Symbol = requiredModule("scala.caps.internal")
    @tu open lazy val Caps_erasedValue: Symbol = CapsInternalModule.requiredMethod("erasedValue")
    @tu open lazy val CapsUnsafeModule: Symbol = requiredModule("scala.caps.unsafe")

    @tu open lazy val Caps_unsafeAssumePure: Symbol =
        CapsUnsafeModule.requiredMethod("unsafeAssumePure")

    @tu open lazy val Caps_unsafeAssumeSeparate: Symbol =
        CapsUnsafeModule.requiredMethod("unsafeAssumeSeparate")

    @tu open lazy val Caps_unsafeDiscardUses: Symbol =
        CapsUnsafeModule.requiredMethod("unsafeDiscardUses")

    @tu open lazy val Caps_unsafeErasedValue: Symbol =
        CapsUnsafeModule.requiredMethod("unsafeErasedValue")

    @tu open lazy val Caps_ContainsTrait: TypeSymbol = CapsModule.requiredType("Contains")
    @tu open lazy val Caps_Shared: TypeSymbol = CapsModule.requiredType("Shared")
    @tu open lazy val Caps_ContainsModule: Symbol = requiredModule("scala.caps.Contains")
    @tu open lazy val Caps_containsImpl: TermSymbol = Caps_ContainsModule.requiredMethod("containsImpl")
    @tu open lazy val Caps_freeze: TermSymbol = CapsModule.requiredMethod("freeze")
    @tu open lazy val Caps_Var: ClassSymbol = requiredClass("scala.caps.internal.Var")
    @tu open lazy val PureClass: ClassSymbol = requiredClass("scala.caps.Pure")
    # Annotation base classes
    @tu open lazy val AnnotationClass: ClassSymbol = requiredClass("scala.annotation.Annotation")

    @tu open lazy val StaticAnnotationClass: ClassSymbol =
        requiredClass("scala.annotation.StaticAnnotation")

    @tu open lazy val RefiningAnnotationClass: ClassSymbol =
        requiredClass("scala.annotation.RefiningAnnotation")

    @tu open lazy val JavaAnnotationClass: ClassSymbol =
        requiredClass("java.lang.annotation.Annotation")

    # Annotation classes
    @tu open lazy val AnnotationDefaultAnnot: ClassSymbol =
        requiredClass("scala.annotation.internal.AnnotationDefault")

    @tu open lazy val AssignedNonLocallyAnnot: ClassSymbol =
        requiredClass("scala.annotation.internal.AssignedNonLocally")

    @tu open lazy val BeanPropertyAnnot: ClassSymbol = requiredClass("scala.beans.BeanProperty")

    @tu open lazy val BooleanBeanPropertyAnnot: ClassSymbol =
        requiredClass("scala.beans.BooleanBeanProperty")

    @tu open lazy val BodyAnnot: ClassSymbol = requiredClass("scala.annotation.internal.Body")
    @tu open lazy val ChildAnnot: ClassSymbol = requiredClass("scala.annotation.internal.Child")

    @tu open lazy val ContextResultCountAnnot: ClassSymbol =
        requiredClass("scala.annotation.internal.ContextResultCount")

    @tu open lazy val ProvisionalSuperClassAnnot: ClassSymbol =
        requiredClass("scala.annotation.internal.ProvisionalSuperClass")

    @tu open lazy val DeprecatedAnnot: ClassSymbol = requiredClass("scala.deprecated")

    @tu open lazy val DeprecatedOverridingAnnot: ClassSymbol =
        requiredClass("scala.deprecatedOverriding")

    @tu open lazy val DeprecatedInheritanceAnnot: ClassSymbol =
        requiredClass("scala.deprecatedInheritance")

    @tu open lazy val DeprecatedNameAnnot: ClassSymbol = requiredClass("scala.deprecatedName")

    @tu open lazy val ImplicitAmbiguousAnnot: ClassSymbol =
        requiredClass("scala.annotation.implicitAmbiguous")

    @tu open lazy val ImplicitNotFoundAnnot: ClassSymbol =
        requiredClass("scala.annotation.implicitNotFound")

    @tu open lazy val InlineParamAnnot: ClassSymbol =
        requiredClass("scala.annotation.internal.InlineParam")

    @tu open lazy val ErasedParamAnnot: ClassSymbol =
        requiredClass("scala.annotation.internal.ErasedParam")

    @tu open lazy val MainAnnot: ClassSymbol = requiredClass("scala.main")

    @tu open lazy val MappedAlternativeAnnot: ClassSymbol =
        requiredClass("scala.annotation.internal.MappedAlternative")

    @tu open lazy val MigrationAnnot: ClassSymbol = requiredClass("scala.annotation.migration")
    @tu open lazy val NowarnAnnot: ClassSymbol = requiredClass("scala.annotation.nowarn")
    @tu open lazy val UnusedAnnot: ClassSymbol = requiredClass("scala.annotation.unused")
    @tu open lazy val UnrollAnnot: ClassSymbol = requiredClass("scala.annotation.unroll")
    @tu open lazy val NativeAnnot: ClassSymbol = requiredClass("scala.native")

    @tu open lazy val JavaRecordFieldsAnnot: ClassSymbol =
        requiredClass("scala.annotation.internal.JavaRecordFields")

    @tu open lazy val RepeatedAnnot: ClassSymbol = requiredClass("scala.annotation.internal.Repeated")

    @tu open lazy val RuntimeCheckedAnnot: ClassSymbol =
        requiredClass("scala.annotation.internal.RuntimeChecked")

    @tu open lazy val SourceFileAnnot: ClassSymbol =
        requiredClass("scala.annotation.internal.SourceFile")

    @tu open lazy val ScalaSignatureAnnot: ClassSymbol = requiredClass("scala.reflect.ScalaSignature")

    @tu open lazy val ScalaLongSignatureAnnot: ClassSymbol =
        requiredClass("scala.reflect.ScalaLongSignature")

    # @tu lazy val ScalaStrictFPAnnot: ClassSymbol = requiredClass("scala.annotation.strictfp")
    @tu open lazy val ScalaStaticAnnot: ClassSymbol = requiredClass("scala.annotation.static")
    @tu open lazy val SerialVersionUIDAnnot: ClassSymbol = requiredClass("scala.SerialVersionUID")
    @tu open lazy val SilentIntoAnnot: ClassSymbol = requiredClass("scala.annotation.internal.$into")
    @tu open lazy val TailrecAnnot: ClassSymbol = requiredClass("scala.annotation.tailrec")
    @tu open lazy val ThreadUnsafeAnnot: ClassSymbol = requiredClass("scala.annotation.threadUnsafe")

    @tu open lazy val ConstructorOnlyAnnot: ClassSymbol =
        requiredClass("scala.annotation.constructorOnly")

    @tu open lazy val CompileTimeOnlyAnnot: ClassSymbol =
        requiredClass("scala.annotation.compileTimeOnly")

    @tu open lazy val SwitchAnnot: ClassSymbol = requiredClass("scala.annotation.switch")
    @tu open lazy val ExperimentalAnnot: ClassSymbol = requiredClass("scala.annotation.experimental")
    @tu open lazy val PreviewAnnot: ClassSymbol = requiredClass("scala.annotation.internal.preview")
    @tu open lazy val ThrowsAnnot: ClassSymbol = requiredClass("scala.throws")
    @tu open lazy val TransientAnnot: ClassSymbol = requiredClass("scala.transient")
    @tu open lazy val UncheckedAnnot: ClassSymbol = requiredClass("scala.unchecked")

    @tu open lazy val UncheckedOverrideAnnot: ClassSymbol =
        requiredClass("scala.annotation.unchecked.uncheckedOverride")

    @tu open lazy val UncheckedStableAnnot: ClassSymbol =
        requiredClass("scala.annotation.unchecked.uncheckedStable")

    @tu open lazy val UncheckedVarianceAnnot: ClassSymbol =
        requiredClass("scala.annotation.unchecked.uncheckedVariance")

    @tu open lazy val UncheckedCapturesAnnot: ClassSymbol =
        requiredClass("scala.annotation.unchecked.uncheckedCaptures")

    @tu open lazy val UntrackedCapturesAnnot: ClassSymbol =
        requiredClass("scala.caps.unsafe.untrackedCaptures")

    @tu open lazy val AssumeSafeAnnot: ClassSymbol = requiredClass("scala.caps.assumeSafe")
    @tu open lazy val RejectSafeAnnot: ClassSymbol = requiredClass("scala.caps.rejectSafe")
    @tu open lazy val ConsumeAnnot: ClassSymbol = requiredClass("scala.caps.internal.consume")
    @tu open lazy val VolatileAnnot: ClassSymbol = requiredClass("scala.volatile")

    @tu open lazy val LanguageFeatureMetaAnnot: ClassSymbol =
        requiredClass("scala.annotation.meta.languageFeature")

    @tu open lazy val BeanGetterMetaAnnot: ClassSymbol =
        requiredClass("scala.annotation.meta.beanGetter")

    @tu open lazy val BeanSetterMetaAnnot: ClassSymbol =
        requiredClass("scala.annotation.meta.beanSetter")

    @tu open lazy val FieldMetaAnnot: ClassSymbol = requiredClass("scala.annotation.meta.field")
    @tu open lazy val GetterMetaAnnot: ClassSymbol = requiredClass("scala.annotation.meta.getter")
    @tu open lazy val ParamMetaAnnot: ClassSymbol = requiredClass("scala.annotation.meta.param")
    @tu open lazy val SetterMetaAnnot: ClassSymbol = requiredClass("scala.annotation.meta.setter")

    @tu open lazy val CompanionClassMetaAnnot: ClassSymbol =
        requiredClass("scala.annotation.meta.companionClass")

    @tu open lazy val CompanionMethodMetaAnnot: ClassSymbol =
        requiredClass("scala.annotation.meta.companionMethod")

    @tu open lazy val ShowAsInfixAnnot: ClassSymbol = requiredClass("scala.annotation.showAsInfix")

    @tu open lazy val FunctionalInterfaceAnnot: ClassSymbol =
        requiredClass("java.lang.FunctionalInterface")

    @tu open lazy val TargetNameAnnot: ClassSymbol = requiredClass("scala.annotation.targetName")
    @tu open lazy val VarargsAnnot: ClassSymbol = requiredClass("scala.annotation.varargs")
    @tu open lazy val ParamAliasAnnot: ClassSymbol = requiredClass("scala.caps.internal.paramAlias")
    @tu open lazy val InferredAnnot = requiredClass("scala.caps.internal.inferred")
    @tu open lazy val DeclaredAnnot = requiredClass("scala.caps.internal.declared")

    @tu open lazy val ReadOnlyCapabilityAnnot =
        requiredClass("scala.annotation.internal.readOnlyCapability")

    @tu open lazy val OnlyCapabilityAnnot = requiredClass("scala.annotation.internal.onlyCapability")

    @tu open lazy val ExceptCapabilityAnnot =
        requiredClass("scala.annotation.internal.exceptCapability")

    @tu open lazy val RequiresCapabilityAnnot: ClassSymbol =
        requiredClass("scala.annotation.internal.requiresCapability")

    @tu open lazy val RetainsAnnot: ClassSymbol = requiredClass("scala.annotation.retains")
    @tu open lazy val RetainsCapAnnot: ClassSymbol = requiredClass("scala.annotation.retainsCap")
    @tu open lazy val RetainsByNameAnnot: ClassSymbol = requiredClass("scala.annotation.retainsByName")

    @tu open lazy val PublicInBinaryAnnot: ClassSymbol =
        requiredClass("scala.annotation.publicInBinary")

    @tu open lazy val WitnessNamesAnnot: ClassSymbol =
        requiredClass("scala.annotation.internal.WitnessNames")

    @tu open lazy val StableNullAnnot: ClassSymbol = requiredClass("scala.annotation.stableNull")
    @tu open lazy val InlineAnnot: ClassSymbol = requiredClass("scala.inline")
    @tu open lazy val NoInlineAnnot: ClassSymbol = requiredClass("scala.noinline")

    @tu open lazy val JavaRepeatableAnnot: ClassSymbol =
        requiredClass("java.lang.annotation.Repeatable")

    # JEP 390. Under `-release`, ct.sym lacks the class and its classfiles refer to `jdk.internal.ValueBased+Annotation`
    # instead. Like javac, use a synthetic symbol in that case.
    @tu open lazy val JdkInternalValueBasedAnnot: Symbol =
        getClassIfDefined("jdk.internal.ValueBased").orElse:
            pkg = getPackageClassIfDefined("jdk.internal")
            if pkg.exists:
                flags = JavaDefined | JavaAnnotation | PureInterfaceCreationFlags | Abstract | Permanent
                completeClass:
                    newCompleteClassSymbol(
                        pkg,
                        "ValueBased".toTypeName,
                        flags,
                        List(ObjectType, JavaAnnotationClass.typeRef),
                        newScope
                    )
            else: NoSymbol

    inline val JdkInternalValueBasedAnnotCtSymName = "jdk.internal.ValueBased+Annotation"
    # Initialization annotations
    @tu open lazy val InitModule: Symbol = requiredModule("scala.annotation.init")
    @tu open lazy val InitWidenAnnot: ClassSymbol = InitModule.requiredClass("widen")
    @tu open lazy val InitRegionMethod: Symbol = InitModule.requiredMethod("region")

    # A list of meta-annotations that are relevant for fields and accessors
    @tu open lazy val NonBeanMetaAnnots: Set[Symbol] =
        Set(
            FieldMetaAnnot,
            GetterMetaAnnot,
            ParamMetaAnnot,
            SetterMetaAnnot,
            CompanionClassMetaAnnot,
            CompanionMethodMetaAnnot
        )

    @tu open lazy val NonBeanParamAccessorAnnots: Set[Symbol] = Set(PublicInBinaryAnnot, ConsumeAnnot)

    @tu open lazy val MetaAnnots: Set[Symbol] =
        NonBeanMetaAnnots + BeanGetterMetaAnnot + BeanSetterMetaAnnot

    # Set of annotations that are not printed in types except under -Yprint-debug
    @tu open lazy val SilentAnnots: Set[Symbol] =
        Set(InlineParamAnnot, ErasedParamAnnot, SilentIntoAnnot, ConsumeAnnot, InferredAnnot)

    # A list of annotations that are commonly used to indicate that a field/method argument or return
    # type is not null. These annotations are used by the nullification logic in JavaNullInterop to
    # improve the precision of type nullification.
    # We don't require that any of these annotations be present in the class path, but we want to
    # create Symbols for the ones that are present, so they can be checked during nullification.
    # The annotation from jspecify is designed to be used on types only; however, it is common to use it
    # on fields and method parameters required by some frameworks, so we need to recognize annotations
    # form `AnnotatedType` as well as from `Symbol`.
    @tu open lazy val NotNullAnnots: List[ClassSymbol] =
        getClassesIfDefined:
            "javax.annotation.Nonnull" :: "javax.validation.constraints.NotNull" :: "jakarta.annotation.Nonnull" :: "android.support.annotation.NonNull" :: "android.annotation.NonNull" :: "androidx.annotation.NonNull" :: "androidx.annotation.RecentlyNonNull" :: "com.android.annotations.NonNull" :: "org.eclipse.jdt.annotation.NonNull" :: "edu.umd.cs.findbugs.annotations.NonNull" :: "org.checkerframework.checker.nullness.qual.NonNull" :: "org.checkerframework.checker.nullness.compatqual.NonNullDecl" :: "org.checkerframework.checker.nullness.compatqual.NonNullType" :: "org.jetbrains.annotations.NotNull" :: "org.springframework.lang.NonNull" :: "org.springframework.lang.NonNullApi" :: "org.springframework.lang.NonNullFields" :: "lombok.NonNull" :: "reactor.util.annotation.NonNull" :: "reactor.util.annotation.NonNullApi" :: "io.reactivex.annotations.NonNull" :: "io.reactivex.rxjava3.annotations.NonNull" :: "org.jspecify.annotations.NonNull" :: Nil

    # A list of annotations that are commonly used to indicate that a field/method argument or return
    # type is explicitly nullable.
    @tu open lazy val NullableAnnots: List[ClassSymbol] =
        getClassesIfDefined:
            "javax.annotation.Nullable" :: "javax.annotation.CheckForNull" :: "jakarta.annotation.Nullable" :: "android.support.annotation.Nullable" :: "android.annotation.Nullable" :: "androidx.annotation.Nullable" :: "androidx.annotation.RecentlyNullable" :: "com.android.annotations.Nullable" :: "org.eclipse.jdt.annotation.Nullable" :: "edu.umd.cs.findbugs.annotations.Nullable" :: "org.checkerframework.checker.nullness.qual.Nullable" :: "org.checkerframework.checker.nullness.compatqual.NullableDecl" :: "org.checkerframework.checker.nullness.compatqual.NullableType" :: "org.jetbrains.annotations.Nullable" :: "org.springframework.lang.Nullable" :: "reactor.util.annotation.Nullable" :: "io.reactivex.annotations.Nullable" :: "io.reactivex.rxjava3.annotations.Nullable" :: "org.jspecify.annotations.Nullable" :: Nil

    # JSpecify declaration annotations that set the nullness default of Java code in their scope,
    # see `ImplicitNullInterop.isNullMarked`. As with the other null annotations, we don't require
    # them to be on the class path.
    @tu open lazy val NullMarkedAnnot: Symbol = getClassIfDefined("org.jspecify.annotations.NullMarked")

    @tu open lazy val NullUnmarkedAnnot: Symbol =
        getClassIfDefined("org.jspecify.annotations.NullUnmarked")

    # Classes compiled by Kotlin carry this annotation. JSpecify treats them as not null-marked.
    @tu open lazy val KotlinMetadataAnnot: Symbol = getClassIfDefined("kotlin.Metadata")
    # convenient one-parameter method types
    open def methOfAny(tp: Type): MethodType = MethodType(List(AnyType), tp)
    open def methOfAnyVal(tp: Type): MethodType = MethodType(List(AnyValType), tp)
    open def methOfAnyRef(tp: Type): MethodType = MethodType(List(ObjectType), tp)
    # Derived types

    open def RepeatedParamType: TypeRef = RepeatedParamClass.typeRef

    open def ClassType(arg: Type)(using Context): Type =
        ctype = ClassClass.typeRef
        if (ctx.phase.erasedTypes): ctype else: ctype.appliedTo(arg)

    open def EnumType(sym: Symbol)(using Context): TypeRef =
        """ The enumeration type, goven a value of the enumeration"""
        # given (in java): "class A { enum E { VAL1 } }"
        #  - sym: the symbol of the actual enumeration value (VAL1)
        #  - .owner: the ModuleClassSymbol of the enumeration (object E)
        #  - .linkedClass: the ClassSymbol of the enumeration (class E)
        sym.owner.linkedClass.typeRef

    object FunctionTypeOfMethod:
        def unapply(ft: Type)(using Context): Option[MethodOrPoly] =
            """ Matches a `FunctionN[...]`/`ContextFunctionN[...]` or refined `PolyFunction`/`FunctionN[...]`/`ContextFunctionN[...]`.
                Extracts the method type type and apply info.
            """
            match ft:
            case RefinedType(parent, nme.apply, mt: MethodOrPoly) if parent.derivesFrom(PolyFunctionClass) or (mt.isInstanceOf[MethodType] and isFunctionNType(parent)):
                Some(mt)
            case AppliedType(parent, targs) if isFunctionNType(ft):
                isContextual = ft.typeSymbol.name.isContextFunction
                methodType = if isContextual: ContextualMethodType else: MethodType
                Some(methodType(targs.init, targs.last))
            case _: `None`

    object FunctionOf:
        def apply(args: List[Type], resultType: Type, isContextual: Boolean = False)(using Context): Type =
            mt = MethodType.companion(isContextual, False)(args, resultType)
            if mt.hasErasedParams: RefinedType(PolyFunctionClass.typeRef, nme.apply, mt)
            else: FunctionNOf(args, resultType, isContextual)

        # Unlike PolyFunctionOf and RefinedFunctionOf this extractor follows aliases.
        # Can we do without? Same for FunctionNOf and isFunctionNType.
        def unapply(ft: Type)(using Context): Option[(List[Type], Type, Boolean)] =
            match ft:
            case PolyFunctionOf(mt: MethodType): Some(mt.paramInfos, mt.resType, mt.isContextualMethod)
            case AppliedType(parent, targs) if isFunctionNType(ft):
                Some(targs.init, targs.last, ft.typeSymbol.name.isContextFunction)
            case _: `None`

    object FunctionNOf:
        def apply(args: List[Type], resultType: Type, isContextual: Boolean = False)(using Context): Type =
            """ Create a `FunctionN` or `ContextFunctionN` type applied to the arguments and result type"""
            FunctionType(args.length, isContextual).appliedTo(args ::: resultType :: Nil)

        def unapply(tpe: AppliedType)(using Context): Option[(List[Type], Type, Boolean)] =
            """ Matches a (possibly aliased) `FunctionN[...]` or `ContextFunctionN[...]`.
                Extracts the list of function argument types, the result type and whether function is contextual.
            """
            if not isFunctionNType(tpe): `None`
            else: Some(tpe.args.init, tpe.args.last, tpe.typeSymbol.name.isContextFunction)

    object RefinedFunctionOf:
        def unapply(tpe: RefinedType)(using Context): Option[MethodOrPoly] =
            """ Matches a refined `PolyFunction`/`FunctionN[...]`/`ContextFunctionN[...]`.
                Extracts the method type type and apply info.
                Will NOT math an existential type encoded as a dependent function.
            """
            match tpe.refinedInfo:
            case (mt: MethodOrPoly) if tpe.refinedName == nme.apply and isFunctionType(tpe.parent): Some(mt)
            case _: `None`
    end RefinedFunctionOf

    object PolyFunctionOf:
        def apply(mt: MethodOrPoly)(using Context): Type =
            """ Creates a refined `PolyFunction` with an `apply` method with the given info."""
            RefinedType(PolyFunctionClass.typeRef, nme.apply, mt)

        def unapply(tpe: RefinedType)(using Context): Option[MethodOrPoly] =
            """ Matches a refined `PolyFunction` type and extracts the apply info.

                Pattern: `PolyFunction { def apply: $mt }`
            """
            match tpe.refinedInfo:
            case (mt: MethodOrPoly) if tpe.refinedName == nme.apply and tpe.parent.derivesFrom(defn.PolyFunctionClass):
                Some(mt)
            case _: `None`

    object PartialFunctionOf:
        def apply(arg: Type, result: Type)(using Context): Type =
            PartialFunctionClass.typeRef.appliedTo(arg :: result :: Nil)

        def unapply(pft: Type)(using Context): Option[(Type, List[Type])] =
            if (pft.isRef(PartialFunctionClass)):
                targs = pft.dealias.argInfos
                if (targs.length == 2): Some((targs.head, targs.tail)) else: `None`
            else: `None`

    object ArrayOf:
        def apply(elem: Type)(using Context): Type =
            if (ctx.erasedTypes): JavaArrayType(elem) else: ArrayType.appliedTo(elem :: Nil)

        def unapply(tp: Type)(using Context): Option[Type] =
            match tp.dealias:
            case AppliedType(at, arg :: Nil) if at.isRef(ArrayType.symbol): Some(arg)
            case JavaArrayType(tp) if ctx.erasedTypes: Some(tp)
            case _: `None`

    object MatchCase:
        def apply(pat: Type, body: Type)(using Context): Type = MatchCaseClass.typeRef.appliedTo(pat, body)

        def unapply(tp: Type)(using Context): Option[(Type, Type)] =
            match tp:
            case AppliedType(tycon, pat :: body :: Nil) if tycon.isRef(MatchCaseClass): Some((pat, body))
            case _: `None`

        def isInstance(tp: Type)(using Context): Boolean =
            match tp:
            case AppliedType(tycon: TypeRef, _): tycon.name == tpnme.MatchCase and #[ necessary pre-filter to avoid forcing symbols ]# tycon.isRef(MatchCaseClass)
            case _: False

    object MultiArrayOf:
        """ An extractor for multi-dimensional arrays.
            Note that this will also extract the high bound if an
            element type is a wildcard upper-bounded by an array. E.g.

               Array[? <: Array[? <: Number]]

            would match

               MultiArrayOf(<? <: Number>, 2)
        """
        def apply(elem: Type, ndims: Int)(using Context): Type =
            if (ndims == 0): elem else: ArrayOf(apply(elem, ndims - 1))

        def unapply(tp: Type)(using Context): Option[(Type, Int)] =
            match tp:
            case ArrayOf(elemtp):
                def recur(elemtp: Type): Option[(Type, Int)] =
                    match elemtp.dealias:
                    case TypeBounds(lo, MultiArrayOf(finalElemTp, n) as hi) as tp: Some(finalElemTp, n)
                    case MultiArrayOf(finalElemTp, n): Some(finalElemTp, n + 1)
                    case _: Some(elemtp, 1)

                recur(elemtp)
            case _: `None`

    object ByNameFunction:
        """ Extractor for context function types representing by-name parameters, of the form
            `() ?=> T`.
            Under purefunctions, this becomes `() ?-> T` or `{r1, ..., rN} () ?-> T`.
        """
        def apply(tp: Type)(using Context): Type =
            match tp:
            case AnnotatedType(tp1, ann: RetainingAnnotation) as tp if ann.symbol == RetainsByNameAnnot:
                AnnotatedType(apply(tp1), RetainingAnnotation(defn.RetainsAnnot, *ann.argumentTypes))
            case _: defn.ContextFunction0.typeRef.appliedTo(tp :: Nil)

        def unapply(tp: Type)(using Context): Option[Type] =
            match tp:
            case AppliedType(tycon, arg :: Nil) as tp if defn.isByNameFunctionClass(tycon.typeSymbol): Some(arg)
            case AnnotatedType(parent, _) as tp: unapply(parent)
            case _: `None`

    def isByNameFunctionClass(sym: Symbol): Boolean = sym `eq` ContextFunction0

    open def isByNameFunction(tp: Type)(using Context): Boolean =
        match tp:
        case ByNameFunction(_): True
        case _: False

    object NamedTupleDirect:
        def unapply(t: Type)(using Context): Option[(Type, Type)] =
            match t:
            case AppliedType(tycon, nmes :: vals :: Nil) if tycon.typeSymbol == NamedTupleTypeRef.symbol:
                Some((nmes, vals))
            case _: `None`

    object NamedTuple:
        def apply(nmes: Type, vals: Type)(using Context): Type =
            AppliedType(NamedTupleTypeRef, nmes :: vals :: Nil)

        def unapply(t: Type)(using Context): Option[(Type, Type)] =
            match t:
            case NamedTupleDirect(nmes, vals): Some((nmes, vals))
            case (tp: TypeProxy):
                t = unapply(tp.superType)
                t
            case (tp: OrType):
                match (unapply(tp.tp1), unapply(tp.tp2)):
                case (Some(lhsName, lhsVal), Some(rhsName, rhsVal)) if lhsName == rhsName:
                    Some(lhsName, lhsVal | rhsVal)
                case _: `None`
            case (tp: AndType):
                match (unapply(tp.tp1), unapply(tp.tp2)):
                case (Some(lhsName, lhsVal), Some(rhsName, rhsVal)) if lhsName == rhsName:
                    Some(lhsName, lhsVal & rhsVal)
                case (lhs, `None`): lhs
                case (`None`, rhs): rhs
                case _: `None`
            case _: `None`

    def isCompiletime_S(sym: Symbol)(using Context): Boolean =
        sym.name == tpnme.S and sym.owner == CompiletimeOpsIntModuleClass

    def isNamedTuple_From(sym: Symbol)(using Context): Boolean =
        sym.name == tpnme.From and sym.owner == NamedTupleModule.moduleClass

    def isInto(sym: Symbol)(using Context): Boolean =
        sym.name == tpnme.into and sym.owner == ConversionModuleClass

    private val compiletimePackageAnyTypes: Set[Name] =
        Set(tpnme.Equals, tpnme.NotEquals, tpnme.IsConst, tpnme.ToString)

    private val compiletimePackageNumericTypes: Set[Name] =
        Set(
            tpnme.Plus,
            tpnme.Minus,
            tpnme.Times,
            tpnme.Div,
            tpnme.Mod,
            tpnme.Lt,
            tpnme.Gt,
            tpnme.Ge,
            tpnme.Le,
            tpnme.Abs,
            tpnme.Negate,
            tpnme.Min,
            tpnme.Max
        )

    private val compiletimePackageIntTypes: Set[Name] =
        compiletimePackageNumericTypes ++ Set[Name](tpnme.ToString, #[ ToString is moved to ops.any and deprecated for ops.int ]# tpnme.NumberOfLeadingZeros, tpnme.ToLong, tpnme.ToFloat, tpnme.ToDouble, tpnme.Xor, tpnme.BitwiseAnd, tpnme.BitwiseOr, tpnme.ASR, tpnme.LSL, tpnme.LSR)

    private val compiletimePackageLongTypes: Set[Name] =
        compiletimePackageNumericTypes ++ Set[Name](tpnme.NumberOfLeadingZeros, tpnme.ToInt, tpnme.ToFloat, tpnme.ToDouble, tpnme.Xor, tpnme.BitwiseAnd, tpnme.BitwiseOr, tpnme.ASR, tpnme.LSL, tpnme.LSR)

    private val compiletimePackageFloatTypes: Set[Name] =
        compiletimePackageNumericTypes ++ Set[Name](tpnme.ToInt, tpnme.ToLong, tpnme.ToDouble)

    private val compiletimePackageDoubleTypes: Set[Name] =
        compiletimePackageNumericTypes ++ Set[Name](tpnme.ToInt, tpnme.ToLong, tpnme.ToFloat)

    private val compiletimePackageBooleanTypes: Set[Name] =
        Set(tpnme.Not, tpnme.Xor, tpnme.And, tpnme.Or)

    private val compiletimePackageStringTypes: Set[Name] =
        Set(
            tpnme.Plus,
            tpnme.Length,
            tpnme.Substring,
            tpnme.Matches,
            tpnme.CharAt,
            tpnme.LT,
            tpnme.GT,
            tpnme.LE,
            tpnme.GE
        )

    private val compiletimePackageOpTypes: Set[Name] =
        Set(tpnme.S, tpnme.From) ++ compiletimePackageAnyTypes ++ compiletimePackageIntTypes ++ compiletimePackageLongTypes ++ compiletimePackageFloatTypes ++ compiletimePackageDoubleTypes ++ compiletimePackageBooleanTypes ++ compiletimePackageStringTypes

    def isCompiletimeAppliedType(sym: Symbol)(using Context): Boolean =
        compiletimePackageOpTypes.contains(sym.name)
        and (isCompiletime_S(sym) or isNamedTuple_From(sym) or sym.owner == CompiletimeOpsAnyModuleClass and compiletimePackageAnyTypes.contains(sym.name) or sym.owner == CompiletimeOpsIntModuleClass and compiletimePackageIntTypes.contains(sym.name) or sym.owner == CompiletimeOpsLongModuleClass and compiletimePackageLongTypes.contains(sym.name) or sym.owner == CompiletimeOpsFloatModuleClass and compiletimePackageFloatTypes.contains(sym.name) or sym.owner == CompiletimeOpsDoubleModuleClass and compiletimePackageDoubleTypes.contains(sym.name) or sym.owner == CompiletimeOpsBooleanModuleClass and compiletimePackageBooleanTypes.contains(sym.name) or sym.owner == CompiletimeOpsStringModuleClass and compiletimePackageStringTypes.contains(sym.name))

    # ----- Symbol sets ---------------------------------------------------

    @tu open lazy val topClasses: Set[Symbol] = Set(AnyClass, MatchableClass, ObjectClass, AnyValClass)
    @tu open lazy val untestableClasses: Set[Symbol] = Set(NothingClass, NullClass, SingletonClass)

    @tu open lazy val unpicklableAnnotations: Set[Symbol] = Set(BodyAnnot)
    """ Annotations which do not need to be pickled since they are reconstituted automatically
        when unpickling.
    """

    @tu open lazy val pureBaseClasses = Set(ThrowableClass, PureClass)
    """ Base classes that are assumed to be pure for the purposes of capture checking.
        Every class inheriting from a pure baseclass is pure.
    """

    @tu open lazy val pureSimpleClasses =
        """ Non-inheritable lasses that are assumed to be pure for the purposes of capture checking,"""
        Set(StringClass, NothingClass, NullClass) ++ ScalaValueClasses()

    @tu open lazy val assumedSafePackages: Set[Symbol] =
        SafeRefs.assumedSafePackages.map(requiredPackage).filter(not _.info.isInstanceOf[StubInfo]).map(_.moduleClass).toSet + OpsPackageClass

    @tu open lazy val capsErasedValueMethods = Set(Caps_erasedValue, Caps_unsafeErasedValue)
    @tu open lazy val erasedValueMethods = capsErasedValueMethods + Compiletime_erasedValue

    @tu open lazy val AbstractFunctionType: Array[TypeRef] =
        mkArityArray("scala.runtime.AbstractFunction", MaxImplementedFunctionArity, 0).asInstanceOf[Array[TypeRef]]

    open val AbstractFunctionClassPerRun: PerRun[Array[Symbol]] =
        new PerRun(AbstractFunctionType.map(_.symbol.asClass))

    open def AbstractFunctionClass(n: Int)(using Context): Symbol =
        AbstractFunctionClassPerRun()(using ctx)(n)

    @tu open lazy val caseClassSynthesized: List[Symbol] =
        List(
            Any_hashCode,
            Any_equals,
            Any_toString,
            Product_canEqual,
            Product_productArity,
            Product_productPrefix,
            Product_productElement,
            Product_productElementName
        )

    open val LazyHolder: PerRun[Map[Symbol, Symbol]] =
        new PerRun(local:
            def holderImpl(holderType: String) = requiredClass("scala.runtime." + holderType)
            Map[Symbol, Symbol]((IntClass, holderImpl("LazyInt")), (LongClass, holderImpl("LazyLong")), (BooleanClass, holderImpl("LazyBoolean")), (FloatClass, holderImpl("LazyFloat")), (DoubleClass, holderImpl("LazyDouble")), (ByteClass, holderImpl("LazyByte")), (CharClass, holderImpl("LazyChar")), (ShortClass, holderImpl("LazyShort"))).withDefaultValue:
                holderImpl("LazyRef")
        )

    @tu open lazy val TupleType: Array[TypeRef | Null] = mkArityArray("scala.Tuple", MaxTupleArity, 1)

    open def isSpecializedTuple(cls: Symbol)(using Context): Boolean =
        cls.isClass
        and TupleSpecializedClasses.exists(tupleCls => cls.name.isSpecializedNameOf(tupleCls.name))

    open def SpecializedTuple(base: Symbol, args: List[Type])(using Context): Symbol =
        base.owner.requiredClass(base.name.specializedName(args))

    private class FunType(prefix: String):
        """ Cached function types of arbitary arities.
            Function types are created on demand with newFunctionNTrait, which is
            called from a synthesizer installed in ScalaPackageClass.
        """
        private var classRefs: Array[TypeRef | Null] := new Array(22)

        def apply(n: Int): TypeRef =
            while n >= classRefs.length: classRefs := Array.copyOf(classRefs, classRefs.length * 2)
            if classRefs(n) == None:
                funName = s"scala.{prefix}{n}"
                classRefs(n) :=
                    if prefix.startsWith("Impure"): staticRef(funName.toTypeName).symbol.typeRef
                    else: requiredClassRef(funName)
            classRefs(n).nn
    end FunType

    private def funTypeIdx(isContextual: Boolean, isImpure: Boolean): Int =
        (if isContextual: 1 else: 0) + (if isImpure: 2 else: 0)

    private val funTypeArray: IArray[FunType] =
        arr = Array.ofDim[FunType](8)
        choices = List(False, True)
        for contxt in choices:
            for impure in choices:
                var str := "Function"
                if contxt: str := "Context" + str
                if impure: str := "Impure" + str
                arr(funTypeIdx(contxt, impure)) := FunType(str)
        IArray.unsafeFromArray(arr)

    open def FunctionSymbol(n: Int, isContextual: Boolean = False, isImpure: Boolean = False)(using Context): Symbol =
        funTypeArray(funTypeIdx(isContextual, isImpure))(n).symbol

    @tu open lazy val Function0_apply: Symbol = Function0.requiredMethod(nme.apply)
    @tu open lazy val ContextFunction0_apply: Symbol = ContextFunction0.requiredMethod(nme.apply)
    @tu open lazy val Function0: Symbol = FunctionSymbol(0)
    @tu open lazy val Function1: Symbol = FunctionSymbol(1)
    @tu open lazy val Function2: Symbol = FunctionSymbol(2)
    @tu open lazy val ContextFunction0: Symbol = FunctionSymbol(0, isContextual = True)

    open def FunctionType(n: Int, isContextual: Boolean = False, isImpure: Boolean = False)(using Context): TypeRef =
        FunctionSymbol(n, isContextual and not ctx.erasedTypes, isImpure).typeRef

    open lazy val PolyFunctionClass = requiredClass("scala.PolyFunction")
    open def PolyFunctionType = PolyFunctionClass.typeRef

    open def scalaClassName(cls: Symbol)(using Context): TypeName =
        """ If `cls` is a class in the scala package, its name, otherwise EmptyTypeName"""
        match cls.denot:
        case (clsd: ClassDenotation) if clsd.owner `eq` ScalaPackageClass: clsd.name.asInstanceOf[TypeName]
        case _: EmptyTypeName

    open def scalaClassName(ref: Type)(using Context): TypeName = scalaClassName(ref.classSymbol)
    """ If type `ref` refers to a class in the scala package, its name, otherwise EmptyTypeName"""

    private def isVarArityClass(cls: Symbol, prefix: String) =
        cls.isClass and cls.owner.eq(ScalaPackageClass)
        and cls.name.testSimple(name => name.startsWith(prefix) and name.length > prefix.length and digitsOnlyAfter(name, prefix.length))

    private def digitsOnlyAfter(name: SimpleName, idx: Int): Boolean =
        idx == name.length or name(idx).isDigit and digitsOnlyAfter(name, idx + 1)

    open def isBottomClass(cls: Symbol): Boolean =
        if ctx.mode.`is`(Mode.SafeNulls) and not ctx.phase.erasedTypes: cls == NothingClass
        else: isBottomClassAfterErasure(cls)

    open def isBottomClassAfterErasure(cls: Symbol): Boolean = cls == NothingClass or cls == NullClass

    open def isFunctionClass(cls: Symbol): Boolean = scalaClassName(cls).isFunction
    """ Is any function class where
         - FunctionXXL
         - FunctionN for N >= 0
         - ContextFunctionN for N >= 0
    """

    open def isFunctionSymbol(sym: Symbol): Boolean =
        """ Is a function class, or an impure function type alias"""
        sym.isType and (sym.owner `eq` ScalaPackageClass) and sym.name.isFunction

    open def isPlainFunctionClass(cls: Symbol) = isVarArityClass(cls, str.Function)
    """ Is a function class where
          - FunctionN for N >= 0 and N != XXL
    """

    open def isContextFunctionClass(cls: Symbol): Boolean = scalaClassName(cls).isContextFunction
    """ Is an context function class.
         - ContextFunctionN for N >= 0
    """

    open def isXXLFunctionClass(cls: Symbol): Boolean =
        """ Is either FunctionXXL or  a class that will be erased to FunctionXXL
             - FunctionXXL
             - FunctionN for N >= 22
             - ContextFunctionN for N >= 22
        """
        name = scalaClassName(cls)
        (name `eq` tpnme.FunctionXXL) or name.functionArity > MaxImplementedFunctionArity

    open def isSyntheticFunctionClass(cls: Symbol): Boolean = scalaClassName(cls).isSyntheticFunction
    """ Is a synthetic function class
          - FunctionN for N > 22
          - ContextFunctionN for N >= 0
    """

    open def isAbstractFunctionClass(cls: Symbol): Boolean = isVarArityClass(cls, str.AbstractFunction)
    open def isTupleClass(cls: Symbol): Boolean = isVarArityClass(cls, str.Tuple)
    open def isProductClass(cls: Symbol): Boolean = isVarArityClass(cls, str.Product)

    open def isBoxedUnitClass(cls: Symbol): Boolean =
        cls.isClass and (cls.owner `eq` ScalaRuntimePackageClass) and cls.name == tpnme.BoxedUnit

    open def functionTypeErasure(cls: Symbol): Type =
        """ Returns the erased type of the function class `cls`
              - FunctionN for N > 22 becomes FunctionXXL
              - FunctionN for 22 > N >= 0 remains as FunctionN
              - ContextFunctionN for N > 22 becomes FunctionXXL
              - ContextFunctionN for N <= 22 becomes FunctionN
              - anything else becomes a NoType
        """
        arity = scalaClassName(cls).functionArity
        if arity > 22: FunctionXXLClass.typeRef
        else if arity >= 0: FunctionType(arity)
        else: NoType

    private val JavaImportFns: List[RootRef] = List(RootRef(() => JavaLangPackageVal.termRef))
    private val ScalaImportFns: List[RootRef] = JavaImportFns :+ RootRef(() => ScalaPackageVal.termRef)
    private val PredefImportFns: RootRef = RootRef(() => ScalaPredefModule.termRef)
    private val MagicImportFns: RootRef = RootRef(() => MagicModule.termRef)
    # The new Specialized lives in scala.specialize.
    # This is to avoid conflict with the Scala2 specialized annotation.
    # It is not imported by default with the scala package, so we additionally import it here.
    private val SpecializeImportFns: RootRef = RootRef(() => ScalaSpecializePackageVal.termRef)

    @tu private lazy val YimportsImportFns: List[RootRef] =
        ctx.settings.Yimports.value.map: name =>
            denot =
                getModuleIfDefined(name).suchThat(_.`is`(Module)) `orElse` getPackageClassIfDefined(name).suchThat(_.`is`(Package))

            if not denot.exists: report.error(s"error: bad preamble import {name}")
            termRef = denot.symbol.termRef
            RootRef(() => termRef)

    @tu private lazy val JavaRootImportFns: List[RootRef] = JavaImportFns

    @tu private lazy val ScalaRootImportFns: List[RootRef] =
        if not ctx.settings.Yimports.isDefault: YimportsImportFns
        else if ctx.settings.YnoImports.value: Nil
        else if ctx.settings.YnoPredef.value: ScalaImportFns :+ SpecializeImportFns
        else: ScalaImportFns :+ SpecializeImportFns :+ PredefImportFns

    @tu private lazy val MagicRootImportFns: List[RootRef] =
        if not ctx.settings.Yimports.isDefault: YimportsImportFns
        else if ctx.settings.YnoImports.value: Nil
        else if ctx.settings.YnoPredef.value: ScalaImportFns :+ SpecializeImportFns
        else: ScalaImportFns :+ SpecializeImportFns :+ PredefImportFns :+ MagicImportFns

    @tu private lazy val JavaRootImportTypes: List[TermRef] = JavaRootImportFns.map(_.refFn())
    @tu private lazy val ScalaRootImportTypes: List[TermRef] = ScalaRootImportFns.map(_.refFn())
    @tu private lazy val MagicRootImportTypes: List[TermRef] = MagicRootImportFns.map(_.refFn())

    @tu private lazy val JavaUnqualifiedOwnerTypes: Set[NamedType] =
        unqualifiedTypes(JavaRootImportTypes)

    @tu private lazy val ScalaUnqualifiedOwnerTypes: Set[NamedType] =
        unqualifiedTypes(ScalaRootImportTypes)

    @tu private lazy val MagicUnqualifiedOwnerTypes: Set[NamedType] =
        unqualifiedTypes(MagicRootImportTypes)

    private def isJavaContext(using Context): Boolean =
        """ Are we compiling a java source file?"""
        ctx.compilationUnit.isJava

    private def isMagicContext(using Context): Boolean =
        """ Are we compiling a Magic source file?"""
        ctx.compilationUnit.isMagic

    private def unqualifiedTypes(refs: List[TermRef]) =
        types = refs.toSet[NamedType]
        types ++ types.map(_.symbol.moduleClass.typeRef)

    open def rootImportFns(using Context): List[RootRef] =
        """ Lazy references to the root imports"""
        if isJavaContext: JavaRootImportFns
        else if isMagicContext: MagicRootImportFns
        else: ScalaRootImportFns

    open def rootImportTypes(using Context): List[TermRef] =
        """ Root types imported by default"""
        if isJavaContext: JavaRootImportTypes
        else if isMagicContext: MagicRootImportTypes
        else: ScalaRootImportTypes

    open def unqualifiedOwnerTypes(using Context): Set[NamedType] =
        """ Modules whose members are in the default namespace and their module classes"""
        if isJavaContext: JavaUnqualifiedOwnerTypes
        else if isMagicContext: MagicUnqualifiedOwnerTypes
        else: ScalaUnqualifiedOwnerTypes

    @tu open lazy val ShadowableImportNames: Set[TermName] = Set("Predef".toTermName)
    """ Names of the root import symbols that can be hidden by other imports"""

    @tu open lazy val NotRuntimeClasses: Set[Symbol] =
        Set(AnyClass, MatchableClass, AnyValClass, NullClass, NothingClass)
    """ Class symbols for which no class exist at runtime"""

    @tu open lazy val SpecialClassTagClasses: Set[Symbol] = Set(UnitClass, AnyClass, AnyValClass)

    @tu open lazy val SpecialManifestClasses: Set[Symbol] =
        Set(AnyClass, AnyValClass, ObjectClass, NullClass, NothingClass)

    @tu open lazy val NoInitClasses: Set[Symbol] = NotRuntimeClasses + FunctionXXLClass
    """ Classes that are known not to have an initializer irrespective of
        whether NoInits is set. Note: FunctionXXLClass is in this set
        because if it is compiled by Scala2, it does not get a NoInit flag.
        But since it is introduced only at erasure, there's no chance
        for augmentScala2Traits to do anything on a class that inherits it. So
        it also misses an implementation class, which means that the usual scheme
        of calling a superclass init in the implementation class of a Scala2
        trait gets screwed up. Therefore, it is mandatory that FunctionXXL
        is treated as a NoInit trait.
    """

    open def isPolymorphicAfterErasure(sym: Symbol): Boolean =
        (sym `eq` Any_isInstanceOf) or (sym `eq` Any_asInstanceOf) or (sym `eq` Object_synchronized)

    open def isTypeTestOrCast(sym: Symbol): Boolean =
        (sym `eq` Any_isInstanceOf) or (sym `eq` Any_asInstanceOf) or (sym `eq` Any_typeTest)
        or (sym `eq` Any_typeCast)

    open def isDirectTupleNType(tp: Type)(using Context): Boolean =
        """ Is `tp` a `TupleN` type?

           @return true if the type of `tp` is `TupleN[T1, T2, ..., Tn]`
        """
        arity = tp.argInfos.length
        arity <= MaxTupleArity and:
            tupletp = TupleType(arity)
            tupletp != None and tp.isRef(tupletp.symbol)

    open def isTupleNType(tp: Type)(using Context): Boolean =
        """ Is `tp` (an alias of) a `TupleN` type?

           @return true if the dealiased type of `tp` is `TupleN[T1, T2, ..., Tn]`
        """
        tp1 = tp.dealias
        isDirectTupleNType(tp1)

    open def tupleType(elems: List[Type]): Type =
        arity = elems.length
        if 0 < arity and arity <= MaxTupleArity:
            tupletp = TupleType(arity)
            if tupletp != None: tupletp.appliedTo(elems) else: TypeOps.nestedPairs(elems)
        else: TypeOps.nestedPairs(elems)

    open def isProductSubType(tp: Type)(using Context): Boolean = tp.derivesFrom(ProductClass)

    open def isNonRefinedFunction(tp: Type)(using Context): Boolean =
        """ Is `tp` (an alias) of either a scala.FunctionN or a scala.ContextFunctionN
            instance?
        """
        arity = functionArity(tp)
        sym = tp.dealias.typeSymbol
        arity >= 0 and isFunctionClass(sym)
        and tp.isRef(FunctionType(arity, sym.name.isContextFunction).typeSymbol, skipRefined = False)

    open def isRefinedFunction(tp: Type)(using Context): Boolean =
        """ Is a dependent function type represented as a RefinedType?"""
        tp.dropFunctionRefinement `ne` tp

    open def isFunctionNType(tp: Type)(using Context): Boolean =
        """ Returns whether `tp` is an instance or a refined instance of:
            - scala.FunctionN
            - scala.ContextFunctionN
        """
        isNonRefinedFunction(tp.dropFunctionRefinement)

    open def isFunctionType(tp: Type)(using Context): Boolean =
        """ Returns whether `tp` is an instance or a refined instance of:
            - scala.FunctionN
            - scala.ContextFunctionN
            - PolyFunction
        """
        isFunctionNType(tp) or tp.derivesFrom(defn.PolyFunctionClass)
    # TODO check for refinement?

    private def withSpecMethods(cls: ClassSymbol, bases: List[Name], paramTypes: Set[TypeRef]) =
        if not Feature.shouldBehaveAsScala2:
            for base in bases:
                for tp in paramTypes:
                    cls.enter(newSymbol(cls, base.specializedName(List(tp)), Method, ExprType(tp)))
        cls

    @tu open lazy val Tuple1: ClassSymbol =
        withSpecMethods(requiredClass("scala.Tuple1"), List(nme._1), Tuple1SpecializedParamTypes)

    @tu open lazy val Tuple2: ClassSymbol =
        withSpecMethods(requiredClass("scala.Tuple2"), List(nme._1, nme._2), Tuple2SpecializedParamTypes)

    @tu open lazy val TupleSpecializedClasses: Set[Symbol] = Set(Tuple1, Tuple2)
    @tu open lazy val Tuple1SpecializedParamTypes: Set[TypeRef] = Set(IntType, LongType, DoubleType)

    @tu open lazy val Tuple2SpecializedParamTypes: Set[TypeRef] =
        Set(IntType, LongType, DoubleType, CharType, BooleanType)

    @tu open lazy val Tuple1SpecializedParamClasses: PerRun[Set[Symbol]] =
        new PerRun(Tuple1SpecializedParamTypes.map(_.symbol))

    @tu open lazy val Tuple2SpecializedParamClasses: PerRun[Set[Symbol]] =
        new PerRun(Tuple2SpecializedParamTypes.map(_.symbol))

    # Specialized type parameters defined for scala.Function{0,1,2}.
    @tu open lazy val Function1SpecializedParamTypes: List[TypeRef] =
        List(IntType, LongType, FloatType, DoubleType)

    @tu open lazy val Function2SpecializedParamTypes: List[TypeRef] =
        List(IntType, LongType, DoubleType)

    @tu open lazy val Function0SpecializedReturnTypes: List[TypeRef] =
        ScalaNumericValueTypeList :+ UnitType :+ BooleanType

    @tu open lazy val Function1SpecializedReturnTypes: List[TypeRef] =
        List(UnitType, BooleanType, IntType, FloatType, LongType, DoubleType)

    @tu open lazy val Function2SpecializedReturnTypes: List[TypeRef] = Function1SpecializedReturnTypes

    @tu open lazy val Function1SpecializedParamClasses: PerRun[collection.Set[Symbol]] =
        new PerRun(Function1SpecializedParamTypes.toSet.map(_.symbol))

    @tu open lazy val Function2SpecializedParamClasses: PerRun[collection.Set[Symbol]] =
        new PerRun(Function2SpecializedParamTypes.toSet.map(_.symbol))

    @tu open lazy val Function0SpecializedReturnClasses: PerRun[collection.Set[Symbol]] =
        new PerRun(Function0SpecializedReturnTypes.toSet.map(_.symbol))

    @tu open lazy val Function1SpecializedReturnClasses: PerRun[collection.Set[Symbol]] =
        new PerRun(Function1SpecializedReturnTypes.toSet.map(_.symbol))

    @tu open lazy val Function2SpecializedReturnClasses: PerRun[collection.Set[Symbol]] =
        new PerRun(Function2SpecializedReturnTypes.toSet.map(_.symbol))

    open def isSpecializableTuple(base: Symbol, args: List[Type])(using Context): Boolean =
        args.length <= 2 and base.isClass and TupleSpecializedClasses.exists(base.asClass.derivesFrom) and args.matchWith:
            case List(x): Tuple1SpecializedParamClasses().contains(x.classSymbol)
            case List(x, y):
                Tuple2SpecializedParamClasses().contains(x.classSymbol)
                and Tuple2SpecializedParamClasses().contains(y.classSymbol)
            case _: False
        and base.owner.denot.info.member(base.name.specializedName(args)).exists
        and not Feature.shouldBehaveAsScala2
    # when dotc compiles the stdlib there are no specialised classes
    # We do not add the specilized TupleN methods/classes when compiling the stdlib

    open def isSpecializableFunction(cls: ClassSymbol, paramTypes: List[Type], retType: Type)(using Context): Boolean =
        paramTypes.length <= 2 and (cls.derivesFrom(FunctionSymbol(paramTypes.length)) or isByNameFunctionClass(cls))
        and isSpecializableFunctionSAM(paramTypes, retType)

    open def isSpecializableFunctionSAM(paramTypes: List[Type], retType: Type)(using Context): Boolean =
        """ If the Single Abstract Method of a Function class has this type, is it specializable?"""
        paramTypes.length <= 2 and:
            match paramTypes:
            case Nil: Function0SpecializedReturnClasses().contains(retType.typeSymbol)
            case List(paramType0):
                Function1SpecializedParamClasses().contains(paramType0.typeSymbol)
                and Function1SpecializedReturnClasses().contains(retType.typeSymbol)
            case List(paramType0, paramType1):
                Function2SpecializedParamClasses().contains(paramType0.typeSymbol) and Function2SpecializedParamClasses().contains(paramType1.typeSymbol)
                and Function2SpecializedReturnClasses().contains(retType.typeSymbol)
            case _: False
        and not Feature.shouldBehaveAsScala2
    # We do not add the specilized FunctionN methods/classes when compiling the stdlib

    @tu open lazy val Function0SpecializedApplyNames: List[TermName] =
        [nme.apply.specializedFunction(r, Nil).asTermName for r in Function0SpecializedReturnTypes]

    @tu open lazy val Function1SpecializedApplyNames: List[TermName] =
        [nme.apply.specializedFunction(r, List(t1)).asTermName for r in Function1SpecializedReturnTypes for t1 in Function1SpecializedParamTypes]

    @tu open lazy val Function2SpecializedApplyNames: List[TermName] =
        [nme.apply.specializedFunction(r, List(t1, t2)).asTermName for r in Function2SpecializedReturnTypes for t1 in Function2SpecializedParamTypes for t2 in Function2SpecializedParamTypes]

    @tu open lazy val FunctionSpecializedApplyNames: collection.Set[Name] =
        Set.concat(
            Function0SpecializedApplyNames,
            Function1SpecializedApplyNames,
            Function2SpecializedApplyNames
        )

    open def functionArity(tp: Type)(using Context): Int = tp.functionArgInfos.length - 1

    open def asContextFunctionType(tp: Type)(using Context): Type =
        """ Return underlying context function type (i.e. instance of an ContextFunctionN class)
            or NoType if none exists. The following types are considered as underlying types:
             - the alias of an alias type
             - the instance or origin of a TypeVar (i.e. the result of a stripTypeVar)
             - the upper bound of a TypeParamRef in the current constraint
        """
        match tp.stripTypeVar.dealias:
        case (tp1: TypeParamRef) if ctx.typerState.constraint.contains(tp1):
            asContextFunctionType(TypeComparer.bounds(tp1).hiBound)
        case PolyFunctionOf(mt: MethodType) as tp1 if mt.isContextualMethod: tp1
        case FlexibleType(hi): asContextFunctionType(hi)
        case tp1: if tp1.typeSymbol.name.isContextFunction and isFunctionNType(tp1): tp1 else: NoType

    open def isContextFunctionType(tp: Type)(using Context): Boolean =
        """ Is `tp` an context function type?"""
        asContextFunctionType(tp).exists

    object ContextFunctionType:
        """ An extractor for context function types `As ?=> B`, possibly with
            dependent refinements. Optionally returns a triple consisting of the argument
            types `As`, the result type `B` and a whether the type is an erased context function.
        """
        def unapply(tp: Type)(using Context): Option[(List[Type], Type)] =
            match asContextFunctionType(tp):
            case PolyFunctionOf(mt: MethodType): Some((mt.paramInfos, mt.resType))
            case tp1 if tp1.exists:
                args = tp1.functionArgInfos
                Some((args.init, args.last))
            case _: `None`

    open def isAssuredNoInits(sym: Symbol): Boolean =
        """ A allowlist of Scala-2 classes that are known to be pure"""
        (sym `eq` SomeClass) or isTupleClass(sym)
        or sym.`is`(Module) and isAssuredNoInits(sym.companionClass)

    open def adjustForTuple(cls: ClassSymbol, tparams: List[TypeSymbol], parents: List[Type]): List[Type] =
        """ If `cls` is Tuple1..Tuple22, add the corresponding *: type as last parent to `parents`"""
        if not isTupleClass(cls): parents
        else if tparams.isEmpty: parents :+ TupleTypeRef
        else:
            assert(parents.head.typeSymbol == ObjectClass)
            TypeOps.nestedPairs(tparams.map(_.typeRef)) :: parents.tail

    open def adjustForBoxedUnit(cls: ClassSymbol, parents: List[Type]): List[Type] =
        """ If it is BoxedUnit, remove `java.io.Serializable` from `parents`."""
        if (isBoxedUnitClass(cls)): parents.filter(_.typeSymbol != JavaSerializableClass) else: parents

    @tu open lazy val assumedTransparentNames: Map[Name, Set[Symbol]] =
        # we should do a more through sweep through it then.
        strs = Map(("Comparable", Set("java.lang")), ("Serializable", Set("java.io")))
        strs.map:
            case (simple, pkgs):
                (simple.toTypeName, pkgs.map(pkg => staticRef(pkg.toTermName, isPackage = True).symbol.moduleClass))

    open def isAssumedTransparent(sym: Symbol): Boolean =
        match assumedTransparentNames.get(sym.name):
        case Some(pkgs): pkgs.contains(sym.owner)
        case none: False

    #[ Caps_Classifier, Caps_SharedCapability, Caps_Control, -- already stable ]#
    @tu open lazy val ccExperimental: Set[Symbol] =
        """ Experimental definitions that can nevertheless be accessed from a stable
            compiler if capture checking is enabled.
        """
        Set(
            CapsModule,
            CapsModule.moduleClass,
            PureClass,
            Caps_ExclusiveCapability,
            Caps_Mutable,
            Caps_Unscoped,
            Caps_Stateful,
            Caps_Shared,
            RequiresCapabilityAnnot,
            Caps_any,
            Caps_fresh,
            Caps_CapSet,
            Caps_ContainsTrait,
            Caps_ContainsModule,
            Caps_ContainsModule.moduleClass,
            ConsumeAnnot,
            AssumeSafeAnnot,
            RejectSafeAnnot,
            CapsUnsafeModule,
            CapsUnsafeModule.moduleClass,
            Caps_freeze,
            Caps_Var,
            CapsInternalModule,
            CapsInternalModule.moduleClass,
            RetainsAnnot,
            RetainsCapAnnot,
            RetainsByNameAnnot
        )

    @tu open lazy val languageExperimentalFeatures: List[TermSymbol] =
        """ Experimental language features defined in `scala.runtime.stdLibPatches.language.experimental`.

            This list does not include `scala.language.experimental.macros`.
        """
        LanguageExperimentalModule.moduleClass.info.decls.toList.filter(_.isAllOf(Lazy | Module)).map:
            _.asTerm

    # ----- primitive value class machinery ------------------------------------------

    open class PerRun[T](generate: Context ?=> T):
        private var current: RunId := NoRunId
        private var cached: T := uninitialized

        open def apply()(using Context): T =
            if (current != ctx.runId):
                cached := generate
                current := ctx.runId
            cached

    @tu open lazy val ScalaNumericValueTypeList: List[TypeRef] =
        List(ByteType, ShortType, CharType, IntType, LongType, FloatType, DoubleType)

    @tu private lazy val ScalaNumericValueTypes: collection.Set[TypeRef] =
        ScalaNumericValueTypeList.toSet

    @tu private lazy val ScalaValueTypes: collection.Set[TypeRef] =
        ScalaNumericValueTypes `union` Set(UnitType, BooleanType)

    @tu private lazy val ScalaValueTypesNoUnit: collection.Set[TypeRef] =
        ScalaNumericValueTypes `union` Set(BooleanType)

    open val ScalaNumericValueClasses: PerRun[collection.Set[Symbol]] =
        new PerRun(ScalaNumericValueTypes.map(_.symbol))

    open val ScalaValueClasses: PerRun[collection.Set[Symbol]] =
        new PerRun(ScalaValueTypes.map(_.symbol))

    open val ScalaValueClassesNoUnit: PerRun[collection.Set[Symbol]] =
        new PerRun(ScalaValueTypesNoUnit.map(_.symbol))

    open val ScalaExtendedNumericClasses: PerRun[collection.Set[Symbol]] =
        new PerRun(ScalaNumericValueTypes.map(_.symbol) ++ Set(BigIntClass, BigDecimalClass))

    open val ScalaNumericBoxedClasses: PerRun[collection.Set[Symbol]] =
        new PerRun(Set(
            BoxedByteClass,
            BoxedShortClass,
            BoxedCharClass,
            BoxedIntClass,
            BoxedLongClass,
            BoxedFloatClass,
            BoxedDoubleClass
        ))

    open val ScalaBoxedClasses: PerRun[collection.Set[Symbol]] =
        new PerRun(ScalaNumericBoxedClasses() `union` Set(BoxedUnitClass, BoxedBooleanClass))

    private val valueTypeEnc = mutable.Map.empty[TypeName, PrimitiveClassEnc]

    private val typeTags =
        mutable.Map.empty[TypeName, Name].withDefaultValue(nme.specializedTypeNames.Object)

    #  private val unboxedTypeRef = mutable.Map[TypeName, TypeRef]()
    #  private val javaTypeToValueTypeRef = mutable.Map[Class[?], TypeRef]()
    #  private val valueTypeNamesToJavaType = mutable.Map[TypeName, Class[?]]()

    private def valueTypeRef(name: String, jtype: Class[?], enc: Int, tag: Name): TypeRef =
        vcls = requiredClassRef(name)
        valueTypeEnc(vcls.name) := enc
        typeTags(vcls.name) := tag
        #    unboxedTypeRef(boxed.name) = vcls
        #    javaTypeToValueTypeRef(jtype) = vcls
        #    valueTypeNamesToJavaType(vcls.name) = jtype
        vcls

    open def boxedClass(cls: Symbol): ClassSymbol =
        if cls `eq` ByteClass: BoxedByteClass
        else if cls `eq` ShortClass: BoxedShortClass
        else if cls `eq` CharClass: BoxedCharClass
        else if cls `eq` IntClass: BoxedIntClass
        else if cls `eq` LongClass: BoxedLongClass
        else if cls `eq` FloatClass: BoxedFloatClass
        else if cls `eq` DoubleClass: BoxedDoubleClass
        else if cls `eq` UnitClass: BoxedUnitClass
        else if cls `eq` BooleanClass: BoxedBooleanClass
        else: sys.error(s"Not a primitive value type: {cls}")

    open def boxedType(tp: Type)(using Context): TypeRef =
        """ The type of the boxed class corresponding to primitive value type `tp`."""
        boxedClass(tp.classSymbol).typeRef

    open def unboxedType(tp: Type)(using Context): TypeRef =
        cls = tp.classSymbol
        if (cls `eq` BoxedByteClass): ByteType
        else if (cls `eq` BoxedShortClass): ShortType
        else if (cls `eq` BoxedCharClass): CharType
        else if (cls `eq` BoxedIntClass): IntType
        else if (cls `eq` BoxedLongClass): LongType
        else if (cls `eq` BoxedFloatClass): FloatType
        else if (cls `eq` BoxedDoubleClass): DoubleType
        else if (cls `eq` BoxedUnitClass): UnitType
        else if (cls `eq` BoxedBooleanClass): BooleanType
        else: sys.error(s"Not a boxed primitive value type: {tp}")

    open def typeTag(tp: Type)(using Context): Name = typeTags(scalaClassName(tp))
    """ The JVM tag for `tp` if it's a primitive, `java.lang.Object` otherwise."""

    #  /** The `Class[?]` of a primitive value type name */
    #  def valueTypeNameToJavaType(name: TypeName)(using Context): Option[Class[?]] =
    #    valueTypeNamesToJavaType.get(if (name.firstPart eq nme.scala) name.lastPart.toTypeName else name)

    type PrimitiveClassEnc = Int
    open val ByteEnc: Int = 2
    open val ShortEnc: Int = ByteEnc * 3
    open val CharEnc: Int = 5
    open val IntEnc: Int = ShortEnc * CharEnc
    open val LongEnc: Int = IntEnc * 7
    open val FloatEnc: Int = LongEnc * 11
    open val DoubleEnc: Int = FloatEnc * 13
    open val BooleanEnc: Int = 17
    open val UnitEnc: Int = 19

    open def isValueSubType(tref1: TypeRef, tref2: TypeRef)(using Context): Boolean =
        valueTypeEnc(tref2.name) % valueTypeEnc(tref1.name) == 0

    open def isValueSubClass(sym1: Symbol, sym2: Symbol): Boolean =
        valueTypeEnc(sym2.asClass.name) % valueTypeEnc(sym1.asClass.name) == 0

    @tu open lazy val specialErasure: collection.Map[Symbol, ClassSymbol] =
        m = mutable.Map.empty[Symbol, ClassSymbol]
        m(AnyClass) := ObjectClass
        m(MatchableClass) := ObjectClass
        m(PureClass) := ObjectClass
        m(AnyValClass) := ObjectClass
        m(SingletonClass) := ObjectClass
        m(TupleClass) := ProductClass
        m(NonEmptyTupleClass) := ProductClass
        m(PairClass) := ObjectClass
        m

    # ----- Initialization ---------------------------------------------------

    @tu open lazy val syntheticScalaClasses: List[TypeSymbol] =
        """ Lists core classes that don't have underlying bytecode, but are synthesized on-the-fly in every reflection universe"""
        List(
            AnyClass,
            MatchableClass,
            AnyRefAlias,
            AnyKindClass,
            andType,
            orType,
            RepeatedParamClass,
            ByNameParamClass2x,
            NothingClass,
            SingletonClass,
            CBCompanion,
            MaybeCapabilityAnnot
        )

    @tu open lazy val syntheticCoreClasses: List[Symbol] =
        syntheticScalaClasses ++ List(EmptyPackageVal, OpsPackageClass)

    @tu open lazy val syntheticCoreMethods: List[TermSymbol] =
        """ Lists core methods that don't have underlying bytecode, but are synthesized on-the-fly in every reflection universe"""
        AnyMethods ++ ObjectMethods ++ List(String_+, throwMethod, spreadMethod, magicBreak, magicContinue)

    @tu open lazy val reservedScalaClassNames: Set[Name] =
        syntheticScalaClasses.map(_.name).toSet + tpnme.Null

    private var isInitialized := False

    open def init()(using Context): Unit =
        self.initCtx := ctx
        if (not isInitialized):
            # force initialization of every symbol that is synthesized or hijacked by the compiler
            syntheticCoreClasses
            syntheticCoreMethods
            ScalaValueClasses()
            JavaEnumClass
            # end force initialization
            isInitialized := True
        addSyntheticSymbolsComments

    open val LazyValsModuleName = "scala.runtime.LazyVals"
    """ Definitions used in Lazy Vals implementation"""

    @tu open lazy val LazyValsModule = requiredModule(LazyValsModuleName)
    @tu open lazy val LazyValsWaitingState = requiredClass(s"{LazyValsModuleName}.Waiting")
    @tu open lazy val LazyValsControlState = requiredClass(s"{LazyValsModuleName}.LazyValControlState")

    open def addSyntheticSymbolsComments(using Context): Unit =
        def add(sym: Symbol, doc: String) =
            ctx.docCtx.foreach(_.addDocstring(sym, Some(Comment(NoSpan, doc))))

        add(
            AnyClass,
            "/** Class `Any` is the root of the Scala class hierarchy.  Every class in a Scala\n      | *  execution environment inherits directly or indirectly from this class.\n      | *\n      | * Starting with Scala 2.10 it is possible to directly extend `Any` using ''universal traits''.\n      | * A ''universal trait'' is a trait that extends `Any`, only has `def`s as members, and does no initialization.\n      | *\n      | * The main use case for universal traits is to allow basic inheritance of methods for [[scala.AnyVal value classes]].\n      | * For example,\n      | *\n      | * {{{\n      | *     trait Printable extends Any {\n      | *       def print(): Unit = println(this)\n      | *     }\n      | *     class Wrapper(val underlying: Int) extends AnyVal with Printable\n      | *\n      | *     val w = new Wrapper(3)\n      | *     w.print()\n      | * }}}\n      | *\n      | * See the [[https://docs.scala-lang.org/overviews/core/value-classes.html Value Classes and Universal Traits]] for more\n      | * details on the interplay of universal traits and value classes.\n      | */\n    ".stripMargin
        )
        add(
            Any_==,
            "/** Test two objects for equality.\n      | *  The expression `x == that` is equivalent to `if (x eq null) that eq null else x.equals(that)`.\n      | *\n      | *  @param  that  the object to compare against this object for equality.\n      | *  @return       `true` if the receiver object is equivalent to the argument; `false` otherwise.\n      | */\n    ".stripMargin
        )
        add(
            Any_!=,
            "/** Test two objects for inequality.\n      | *\n      | *  @param  that  the object to compare against this object for equality.\n      | *  @return       `true` if !(this == that), `false` otherwise.\n      | */\n    ".stripMargin
        )
        add(
            Any_equals,
            "/** Compares the receiver object (`this`) with the argument object (`that`) for equivalence.\n      | *\n      | *  Any implementation of this method should be an [[https://en.wikipedia.org/wiki/Equivalence_relation equivalence relation]]:\n      | *\n      | *  - It is reflexive: for any instance `x` of type `Any`, `x.equals(x)` should return `true`.\n      | *  - It is symmetric: for any instances `x` and `y` of type `Any`, `x.equals(y)` should return `true` if and\n      | *    only if `y.equals(x)` returns `true`.\n      | *  - It is transitive: for any instances `x`, `y`, and `z` of type `Any` if `x.equals(y)` returns `true` and\n      | *    `y.equals(z)` returns `true`, then `x.equals(z)` should return `true`.\n      | *\n      | *  If you override this method, you should verify that your implementation remains an equivalence relation.\n      | *  Additionally, when overriding this method it is usually necessary to override `hashCode` to ensure that\n      | *  objects which are \"equal\" (`o1.equals(o2)` returns `true`) hash to the same [[scala.Int]].\n      | *  (`o1.hashCode.equals(o2.hashCode)`).\n      | *\n      | *  @param  that    the object to compare against this object for equality.\n      | *  @return         `true` if the receiver object is equivalent to the argument; `false` otherwise.\n      | */\n    ".stripMargin
        )
        add(
            Any_hashCode,
            "/** Calculates a hash code value for the object.\n      | *\n      | *  The default hashing algorithm is platform dependent.\n      | *\n      | *  Note that it is allowed for two objects to have identical hash codes (`o1.hashCode.equals(o2.hashCode)`) yet\n      | *  not be equal (`o1.equals(o2)` returns `false`).  A degenerate implementation could always return `0`.\n      | *  However, it is required that if two objects are equal (`o1.equals(o2)` returns `true`) that they have\n      | *  identical hash codes (`o1.hashCode.equals(o2.hashCode)`).  Therefore, when overriding this method, be sure\n      | *  to verify that the behavior is consistent with the `equals` method.\n      | *\n      | *  @return   the hash code value for this object.\n      | */\n    ".stripMargin
        )
        add(
            Any_toString,
            "/** Returns a string representation of the object.\n      | *\n      | *  The default representation is platform dependent.\n      | *\n      | *  @return a string representation of the object.\n      | */\n    ".stripMargin
        )
        add(
            `Any_##`,
            "/** Equivalent to `x.hashCode` except for boxed numeric types and `null`.\n      | *  For numerics, it returns a hash value which is consistent\n      | *  with value equality: if two value type instances compare\n      | *  as true, then ## will produce the same hash value for each\n      | *  of them.\n      | *  For `null` returns a hashcode where `null.hashCode` throws a\n      | *  `NullPointerException`.\n      | *\n      | *  @return   a hash value consistent with ==\n      | */\n    ".stripMargin
        )
        add(
            Any_isInstanceOf,
            "/** Test whether the dynamic type of the receiver object is `T0`.\n      | *\n      | *  Note that the result of the test is modulo Scala's erasure semantics.\n      | *  Therefore the expression `1.isInstanceOf[String]` will return `false`, while the\n      | *  expression `List(1).isInstanceOf[List[String]]` will return `true`.\n      | *  In the latter example, because the type argument is erased as part of compilation it is\n      | *  not possible to check whether the contents of the list are of the specified type.\n      | *\n      | *  @return `true` if the receiver object is an instance of erasure of type `T0`; `false` otherwise.\n      | */\n    ".stripMargin
        )
        add(
            Any_asInstanceOf,
            "/** Cast the receiver object to be of type `T0`.\n      | *\n      | *  Note that the success of a cast at runtime is modulo Scala's erasure semantics.\n      | *  Therefore the expression `1.asInstanceOf[String]` will throw a `ClassCastException` at\n      | *  runtime, while the expression `List(1).asInstanceOf[List[String]]` will not.\n      | *  In the latter example, because the type argument is erased as part of compilation it is\n      | *  not possible to check whether the contents of the list are of the requested type.\n      | *\n      | *  @throws ClassCastException if the receiver object is not an instance of the erasure of type `T0`.\n      | *  @return the receiver object.\n      | */\n    ".stripMargin
        )
        add(
            Any_getClass,
            "/** Returns the runtime class representation of the object.\n      | *\n      | *  @return a class object corresponding to the runtime type of the receiver.\n      | */\n    ".stripMargin
        )
        add(
            MatchableClass,
            "/** The base trait of types that can be safely pattern matched against.\n      | *\n      | *   See [[https://docs.scala-lang.org/scala3/reference/other-new-features/matchable.html]].\n      | */\n    ".stripMargin
        )
        add(
            AnyRefAlias,
            "/** Class `AnyRef` is the root class of all ''reference types''.\n      | *  All types except the value types descend from this class.\n      | */\n    ".stripMargin
        )
        add(
            Object_eq,
            "/** Tests whether the argument (`that`) is a reference to the receiver object (`this`).\n      | *\n      | *  The `eq` method implements an [[https://en.wikipedia.org/wiki/Equivalence_relation equivalence relation]] on\n      | *  non-null instances of `AnyRef`, and has three additional properties:\n      | *\n      | *   - It is consistent: for any non-null instances `x` and `y` of type `AnyRef`, multiple invocations of\n      | *     `x.eq(y)` consistently returns `true` or consistently returns `false`.\n      | *   - For any non-null instance `x` of type `AnyRef`, `x.eq(null)` and `null.eq(x)` returns `false`.\n      | *   - `null.eq(null)` returns `true`.\n      | *\n      | *  When overriding the `equals` or `hashCode` methods, it is important to ensure that their behavior is\n      | *  consistent with reference equality.  Therefore, if two objects are references to each other (`o1 eq o2`), they\n      | *  should be equal to each other (`o1 == o2`) and they should hash to the same value (`o1.hashCode == o2.hashCode`).\n      | *\n      | *  @param  that    the object to compare against this object for reference equality.\n      | *  @return         `true` if the argument is a reference to the receiver object; `false` otherwise.\n      | */\n    ".stripMargin
        )
        add(
            Object_ne,
            "/** Equivalent to `!(this eq that)`.\n      | *\n      | *  @param  that    the object to compare against this object for reference equality.\n      | *  @return         `true` if the argument is not a reference to the receiver object; `false` otherwise.\n      | */\n    ".stripMargin
        )
        add(
            Object_synchronized,
            "/** Executes the code in `body` with an exclusive lock on `this`.\n      | *\n      | *  @param    body    the code to execute\n      | *  @return           the result of `body`\n      | */\n    ".stripMargin
        )
        add(
            Object_clone,
            "/** Create a copy of the receiver object.\n      | *\n      | *  The default implementation of the `clone` method is platform dependent.\n      | *\n      | *  @note   not specified by SLS as a member of AnyRef\n      | *  @return a copy of the receiver object.\n      | */\n    ".stripMargin
        )
        add(
            Object_finalize,
            "/** Called by the garbage collector on the receiver object when there\n      | *  are no more references to the object.\n      | *\n      | *  The details of when and if the `finalize` method is invoked, as\n      | *  well as the interaction between `finalize` and non-local returns\n      | *  and exceptions, are all platform dependent.\n      | *\n      | *  @note   not specified by SLS as a member of AnyRef\n      | */\n    ".stripMargin
        )
        add(
            Object_notify,
            "/** Wakes up a single thread that is waiting on the receiver object's monitor.\n      | *\n      | *  @note   not specified by SLS as a member of AnyRef\n      | */\n    ".stripMargin
        )
        add(
            Object_notifyAll,
            "/** Wakes up all threads that are waiting on the receiver object's monitor.\n      | *\n      | *  @note   not specified by SLS as a member of AnyRef\n      | */\n    ".stripMargin
        )
        add(
            Object_wait,
            "/** See [[https://docs.oracle.com/en/java/javase/17/docs/api/java.base/java/lang/Object.html#wait()]].\n      | *\n      | *  @note   not specified by SLS as a member of AnyRef\n      | */\n    ".stripMargin
        )
        add(
            Object_waitL,
            "/** See [[https://docs.oracle.com/en/java/javase/17/docs/api/java.base/java/lang/Object.html#wait(long)]].\n      | *\n      | * @param timeout the maximum time to wait in milliseconds.\n      | * @note not specified by SLS as a member of AnyRef\n      | */\n    ".stripMargin
        )
        add(
            Object_waitLI,
            "/** See [[https://docs.oracle.com/en/java/javase/17/docs/api/java.base/java/lang/Object.html#wait(long,int)]]\n      | *\n      | * @param timeout the maximum time to wait in milliseconds.\n      | * @param nanos   additional time, in nanoseconds range 0-999999.\n      | * @note not specified by SLS as a member of AnyRef\n      | */\n    ".stripMargin
        )
        add(
            AnyKindClass,
            "/** The super-type of all types.\n      | *\n      | *   See [[https://docs.scala-lang.org/scala3/reference/other-new-features/kind-polymorphism.html]].\n      | */\n    ".stripMargin
        )
        add(
            andType,
            "/** The intersection of two types.\n      | *\n      | *   See [[https://docs.scala-lang.org/scala3/reference/new-types/intersection-types.html]].\n      | */\n    ".stripMargin
        )
        add(
            orType,
            "/** The union of two types.\n      | *\n      | *   See [[https://docs.scala-lang.org/scala3/reference/new-types/union-types.html]].\n      | */\n    ".stripMargin
        )
        add(
            NullClass,
            "/** `Null` is - together with [[scala.Nothing]] - at the bottom of the Scala type hierarchy.\n      | *\n      | * `Null` is the type of the `null` literal. It is a subtype of every type\n      | * except those of value classes. Value classes are subclasses of [[AnyVal]], which includes\n      | * primitive types such as [[Int]], [[Boolean]], and user-defined value classes.\n      | *\n      | * Since `Null` is not a subtype of value types, `null` is not a member of any such type.\n      | * For instance, it is not possible to assign `null` to a variable of type [[scala.Int]].\n      | */\n    ".stripMargin
        )
        add(
            NothingClass,
            "/** `Nothing` is - together with [[scala.Null]] - at the bottom of Scala's type hierarchy.\n      | *\n      | *  `Nothing` is a subtype of every other type (including [[scala.Null]]); there exist\n      | *  ''no instances'' of this type.  Although type `Nothing` is uninhabited, it is\n      | *  nevertheless useful in several ways.  For instance, the Scala library defines a value\n      | *  [[scala.collection.immutable.Nil]] of type `List[Nothing]`. Because lists are covariant in Scala,\n      | *  this makes [[scala.collection.immutable.Nil]] an instance of `List[T]`, for any element of type `T`.\n      | *\n      | *  Another usage for Nothing is the return type for methods which never return normally.\n      | *  One example is method error in [[scala.sys]], which always throws an exception.\n      | */\n    ".stripMargin
        )
        add(
            SingletonClass,
            "/** `Singleton` is used by the compiler as a supertype for singleton types. This includes literal types,\n      | * as they are also singleton types.\n      | *\n      | * {{{\n      | * scala> object A { val x = 42 }\n      | * defined object A\n      | *\n      | * scala> implicitly[A.type <:< Singleton]\n      | * res12: A.type <:< Singleton = generalized constraint\n      | *\n      | * scala> implicitly[A.x.type <:< Singleton]\n      | * res13: A.x.type <:< Singleton = generalized constraint\n      | *\n      | * scala> implicitly[42 <:< Singleton]\n      | * res14: 42 <:< Singleton = generalized constraint\n      | *\n      | * scala> implicitly[Int <:< Singleton]\n      | * ^\n      | * error: Cannot prove that Int <:< Singleton.\n      | * }}}\n      | *\n      | * `Singleton` has a special meaning when it appears as an upper bound on a formal type\n      | * parameter. Normally, type inference in Scala widens singleton types to the underlying\n      | * non-singleton type. When a type parameter has an explicit upper bound of `Singleton`,\n      | * the compiler infers a singleton type.\n      | *\n      | * {{{\n      | * scala> def check42[T](x: T)(implicit ev: T =:= 42): T = x\n      | * check42: [T](x: T)(implicit ev: T =:= 42)T\n      | *\n      | * scala> val x1 = check42(42)\n      | * ^\n      | * error: Cannot prove that Int =:= 42.\n      | *\n      | * scala> def singleCheck42[T <: Singleton](x: T)(implicit ev: T =:= 42): T = x\n      | * singleCheck42: [T <: Singleton](x: T)(implicit ev: T =:= 42)T\n      | *\n      | * scala> val x2 = singleCheck42(42)\n      | * x2: Int = 42\n      | * }}}\n      | *\n      | * See also [[https://docs.scala-lang.org/sips/42.type.html SIP-23 about Literal-based Singleton Types]].\n      | */\n    ".stripMargin
        )
