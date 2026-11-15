# package dotty.tools
# package dotc
# package core
from Symbols import *
from Types import *
from Contexts import *
from Flags import *
from Names import *
from StdNames import *
from Phases import *
from Flags import JavaDefined
from Uniques import unique
from backend.sjs import JSDefinitions
from transform.ExplicitOuter import *
from transform import Specialization
from transform.ValueClasses import *
from transform.ContextFunctionResults import *
from unpickleScala2 import Scala2Erasure
from Decorators import *
from Definitions import MaxImplementedFunctionArity
from scala.annotation import tailrec
from dotty.tools.dotc.transform import DesugarSpecializedTraits
from dotty.tools.dotc.util import Property

enum SourceLanguage:
    """ The language in which the definition being erased was written."""
    case Java, Scala2, Scala3
    def isJava: Boolean = self `eq` Java
    def isScala2: Boolean = self `eq` Scala2
    def isScala3: Boolean = self `eq` Scala3

object SourceLanguage:
    def apply(sym: Symbol)(using Context): SourceLanguage =
        """ The language in which `sym` was defined."""
        # We might be using this method while recalculating the denotation,
        # so let's use `lastKnownDenotation`.
        # This is ok as the source of the symbol and whether it is inline should
        # not change between runs/phases.
        val denot = sym.lastKnownDenotation
        # Scala 2 methods don't have Inline set, except for the ones injected with `patchStdlibClass`
        # which are really Scala 3 methods.
        if denot.`is`(JavaDefined): SourceLanguage.Java
        else if denot.isClass and denot.`is`(Scala2x) or (denot.maybeOwner.lastKnownDenotation.`is`(Scala2x) and not denot.`is`(Inline)) or denot.`is`(Param) and denot.maybeOwner.`is`(Method) and denot.maybeOwner.maybeOwner.lastKnownDenotation.`is`(Scala2x):
            SourceLanguage.Scala2
        else: SourceLanguage.Scala3

    def bits: Int =
        """ Number of bits needed to represent this enum."""
        val len = values.length
        val log2 = 31 - Integer.numberOfLeadingZeros(len)
        if len == 1 << log2: log2 else: log2 + 1

    def commonLanguage(x: SourceLanguage, y: SourceLanguage): SourceLanguage =
        if x.ordinal > y.ordinal: x else: y
    """ A common language to use when matching definitions written in different
        languages.
    """
end SourceLanguage

object TypeErasure:
    """ Erased types are:

        ErasedValueType
        TypeRef(prefix is ignored, denot is ClassDenotation)
        TermRef(prefix is ignored, denot is SymDenotation)
        JavaArrayType
        AnnotatedType
        MethodType
        ThisType
        SuperType
        ClassInfo (NoPrefix, ...)
        NoType
        NoPrefix
        WildcardType
        ErrorType

        only for isInstanceOf, asInstanceOf: PolyType, TypeParamRef, TypeBounds
    """
    private val DisallowSpecialized = Property.Key[Unit]

    private def erasureDependsOnArgs(sym: Symbol)(using Context) =
        sym == defn.ArrayClass or sym == defn.PairClass or sym.isDerivedValueClass or sym.isSpecializedTrait

    def tupleArity(tp: Type)(using Context): Int =
        """ The arity of this tuple type, which can be made up of EmptyTuple, TupleX and `*:` pairs.

            NOTE: This method is used to determine how to erase tuples, so it can
                  only be changed in very limited ways without breaking
                  binary-compatibility. In particular, note that it returns -1 for
                  all tuples that end with the `EmptyTuple` type alias instead of
                  `EmptyTuple.type` because of a missing dealias, but this is now
                  impossible to fix.

            @return  The arity if it can be determined, or:
                     -1 if this type does not have a fixed arity
                     -2 if the arity depends on an uninstantiated type variable or WildcardType.
        """
        match tp #[.dealias]#:
        case AppliedType(tycon, _ :: tl :: Nil) if tycon.isRef(defn.PairClass):
            val arity = tupleArity(tl)
            if (arity < 0): arity else: arity + 1
        case (tp: SingletonType): if tp.termSymbol == defn.EmptyTupleModule: 0 else: -1
        case (tp: AndOrType):
            val arity1 = tupleArity(tp.tp1)
            val arity2 = tupleArity(tp.tp2)
            if arity1 == arity2: arity1 else: math.min(-1, math.min(arity1, arity2))
        case (tp: WildcardType): -2
        case (tp: TypeVar) if not tp.isInstantiated: -2
        case _:
            if defn.isTupleNType(tp): tp.dealias.argInfos.length
            else:
                match tp.dealias:
                case (tp: TypeVar) if not tp.isInstantiated: -2
                case _: -1

    def normalizeClass(cls: ClassSymbol)(using Context): ClassSymbol =
        match defn.specialErasure.get(cls):
        case Some(se): se
        case `None`:
            if cls.owner == defn.ScalaPackageClass and cls == defn.UnitClass: defn.BoxedUnitClass else: cls

    def isErasedType(tp: Type)(using Context): Boolean =
        """ A predicate that tests whether a type is a legal erased type. Only asInstanceOf and
            isInstanceOf may have types that do not satisfy the predicate.
            ErasedValueType is considered an erased type because it is valid after Erasure (it is
            eliminated by ElimErasedValueType).
        """
        match tp:
        case (_: ErasedValueType): True
        case (tp: TypeRef):
            val sym = tp.symbol
            sym.isClass and (not erasureDependsOnArgs(sym) or sym.isDerivedValueClass) and not defn.specialErasure.contains(sym)
            and not defn.isSyntheticFunctionClass(sym)
        case (_: TermRef): True
        case JavaArrayType(elem): isErasedType(elem)
        case AnnotatedType(tp, _): isErasedType(tp)
        case ThisType(tref): isErasedType(tref)
        case (tp: MethodType): tp.paramInfos.forall(isErasedType) and isErasedType(tp.resultType)
        case ClassInfo(pre, _, parents, decls, _) as tp: isErasedType(pre) and parents.forall(isErasedType)  #&& decls.forall(sym => isErasedType(sym.info)) && isErasedType(tp.selfType)
        case NoType | NoPrefix | WildcardType | (_: ErrorType) | SuperType(_, _): True
        case _: False

    #[abstract]# case class ErasedValueType(tycon: TypeRef, erasedUnderlying: Type) extends CachedGroundType, ValueType:
        override def computeHash(bs: Hashable.Binders): Int = doHash(bs, tycon, erasedUnderlying)
    " A type representing the semi-erasure of a derived value class, see SIP-15\n where it's called \"C\\$unboxed\" for a class C.\n Derived value classes are erased to this type during Erasure (when\n semiEraseVCs = true) and subsequently erased to their underlying type\n during ElimErasedValueType. This type is outside the normal Scala class\n hierarchy: it is a subtype of no other type and is a supertype only of\n Nothing. This is because this type is only useful for type adaptation (see\n `Erasure.Boxing#adaptToType`).\n\n @param   tycon             A TypeRef referring to the value class symbol\n @param   erasedUnderlying  The erased type of the single field of the value class"

    class CachedErasedValueType(tycon: TypeRef, erasedUnderlying: Type) extends ErasedValueType(tycon, erasedUnderlying)

    object ErasedValueType:
        def apply(tycon: TypeRef, erasedUnderlying: Type)(using Context): ErasedValueType =
            assert(erasedUnderlying.exists)
            unique(new CachedErasedValueType(tycon, erasedUnderlying))

    private def erasureIdx(sourceLanguage: SourceLanguage, semiEraseVCs: Boolean, isConstructor: Boolean, isSymbol: Boolean, inSigName: Boolean) =
        extension (b: Boolean) def toInt = if b: 1 else: 0
        inSigName.toInt + (isSymbol.toInt << 1) + (isConstructor.toInt << 2) + (semiEraseVCs.toInt << 3) + (sourceLanguage.ordinal << 4)

    private val erasures = new Array[TypeErasure](1 << (SourceLanguage.bits + 4))
    for sourceLanguage in SourceLanguage.values:
        for semiEraseVCs in List(False, True):
            for isConstructor in List(False, True):
                for isSymbol in List(False, True):
                    for inSigName in List(False, True):
                        erasures(erasureIdx(sourceLanguage, semiEraseVCs, isConstructor, isSymbol, inSigName)) :=
                            new TypeErasure(sourceLanguage, semiEraseVCs, isConstructor, isSymbol, inSigName)

    private def erasureFn(sourceLanguage: SourceLanguage, semiEraseVCs: Boolean, isConstructor: Boolean, isSymbol: Boolean, inSigName: Boolean): TypeErasure =
        erasures(erasureIdx(sourceLanguage, semiEraseVCs, isConstructor, isSymbol, inSigName))
    """ Produces an erasure function. See the documentation of the class [[TypeErasure]]
        for a description of each parameter.
    """

    def preErasureCtx(using Context) = if (ctx.erasedTypes): ctx.withPhase(erasurePhase) else: ctx
    """ The current context with a phase no later than erasure"""

    def disallowSpecializedCtx(using Context) = ctx.fresh.setProperty(DisallowSpecialized, ())
    """ The current context but with `Foo[Int]` erasing to `Foo` instead of
        `Foo$sp$Int` when `Foo` is a specialized trait.
    """

    def allowSpecializedCtx(using Context) = ctx.fresh.dropProperty(DisallowSpecialized)
    """ The current context but with `Foo[Int]` erasing to `Foo$sp$Int` instead of
        `Foo` when `Foo` is a specialized trait.
    """

    def erasure(tp: Type)(using Context): Type =
        erasureFn(sourceLanguage = SourceLanguage.Scala3, semiEraseVCs = False, isConstructor = False, isSymbol = False, inSigName = False)(tp)(using preErasureCtx)
    """ The standard erasure of a Scala type. Value classes are erased as normal classes.

        @param tp            The type to erase.
    """

    def valueErasure(tp: Type)(using Context): Type =
        erasureFn(sourceLanguage = SourceLanguage.Scala3, semiEraseVCs = True, isConstructor = False, isSymbol = False, inSigName = False)(tp)(using preErasureCtx)
    """ The value class erasure of a Scala type, where value classes are semi-erased to
        ErasedValueType (they will be fully erased in `ElimErasedValueType`).

        @param tp            The type to erase.
    """

    def scala2Erasure(tp: Type)(using Context): Type =
        erasureFn(sourceLanguage = SourceLanguage.Scala2, semiEraseVCs = True, isConstructor = False, isSymbol = False, inSigName = False)(tp)(using preErasureCtx)
    """ The erasure that Scala 2 would use for this type."""

    def fullErasure(tp: Type)(using Context): Type =
        """ Like value class erasure, but value classes erase to their underlying type erasure"""
        match valueErasure(tp):
        case ErasedValueType(_, underlying): erasure(underlying)
        case etp: etp

    def escapeJavaArray(tp: Type)(using Context): Type =
        """ Rewrite a `JavaArrayType` (the post-erasure representation of `T[]`) to its
            source-level Scala `Array[T]` form. Other types are returned unchanged. Used
            when an erased type has to flow back into a tree where only Scala-level types
            are valid, e.g. the type argument of a class literal.
        """
        match tp:
        case JavaArrayType(elemTp): defn.ArrayOf(escapeJavaArray(elemTp))
        case _: tp

    def sigName(tp: Type, sourceLanguage: SourceLanguage)(using Context): TypeName =
        val normTp = tp.translateFromRepeated(toArray = sourceLanguage.isJava)

        val erase =
            erasureFn(
                sourceLanguage,
                semiEraseVCs = not sourceLanguage.isJava,
                isConstructor = False,
                isSymbol = False,
                inSigName = True
            )

        erase.sigName(normTp)(using preErasureCtx)

    def erasedRef(tp: Type)(using Context): Type =
        """ The erasure of a top-level reference. Differs from normal erasure in that
            TermRefs are kept instead of being widened away.
        """
        match tp:
        case (tp: TermRef) if tp.symbol.exists:
            val tp1 = makePackageObjPrefixExplicit(tp)
            if (tp1 `ne` tp): erasedRef(tp1) else: TermRef(erasedRef(tp.prefix), tp.symbol.asTerm)
        case (tp: ThisType): tp
        case tp: valueErasure(tp)

    def transformInfo(sym: Symbol, tp: Type)(using Context): Type =
        """  The symbol's erased info. This is the type's erasure, except for the following symbols:

             - For `$asInstanceOf`         : `[T]T`
             - For `$isInstanceOf`         : `[T]Boolean`
             - For all abstract types      : = `?`

             `sourceLanguage`, `isConstructor` and `semiEraseVCs` are set based on the symbol.
        """
        val sourceLanguage = SourceLanguage(sym)
        val semiEraseVCs = not sourceLanguage.isJava  # Java sees our value classes as regular classes.

        val erase =
            erasureFn(sourceLanguage, semiEraseVCs, sym.isConstructor, isSymbol = True, inSigName = False)

        def eraseParamBounds(tp: PolyType): Type =
            tp.derivedLambdaType(
                tp.paramNames,
                tp.paramNames `map` (Function.const(TypeBounds.upper(defn.ObjectType))),
                tp.resultType
            )

        if (defn.isPolymorphicAfterErasure(sym)): eraseParamBounds(sym.info.asInstanceOf[PolyType])
        else if (sym.isAbstractOrParamType): TypeAlias(WildcardType)
        else if sym.`is`(PhantomSymbol): NoType
        else if (sym.isConstructor): outer.addParam(sym.owner.asClass, erase(tp)(using preErasureCtx))
        else if (sym.`is`(Label)): erase.eraseResult(sym.info)(using preErasureCtx)
        else:
            match erase.eraseInfo(tp, sym)(using preErasureCtx):
            case (einfo: MethodType):
                if (sym.isGetter and einfo.resultType.isRef(defn.UnitClass)):
                    MethodType(Nil, defn.BoxedUnitClass.typeRef)
                else if (sym.isAnonymousFunction and einfo.paramInfos.length > MaxImplementedFunctionArity):
                    MethodType(nme.ALLARGS :: Nil, JavaArrayType(defn.ObjectType) :: Nil, einfo.resultType)
                else if (sym.name == nme.apply and sym.owner.derivesFrom(defn.PolyFunctionClass)):
                    # The erasure of `apply` in subclasses of PolyFunction has to match
                    # the erasure of FunctionN#apply, since after `ElimPolyFunction` we replace
                    # a `PolyFunction` parent by a `FunctionN` parent.
                    einfo.derivedLambdaType(
                        paramInfos = einfo.paramInfos.map(_ => defn.ObjectType),
                        resType = defn.ObjectType
                    )
                else: einfo
            case einfo:
                # Erase the parameters of `apply` in subclasses of PolyFunction
                # Preserve PolyFunction argument types to support PolyFunctions with
                # PolyFunction arguments
                if (sym.`is`(TermParam) and sym.owner.name == nme.apply and sym.owner.owner.derivesFrom(defn.PolyFunctionClass) and not (tp <:< defn.PolyFunctionType)):
                    defn.ObjectType
                else: einfo

    def isGenericArrayElement(tp: Type, isScala2: Boolean)(using Context): Boolean =
        """ Is `Array[tp]` a generic Array that needs to be erased to `Object`?
            This is true if among the subtypes of `Array[tp]` there is either:
            - both a reference array type and a primitive array type
              (e.g. `Array[_ <: Int | String]`, `Array[_ <: Any]`)
            - or two different primitive array types (e.g. `Array[_ <: Int | Double]`)
            In both cases the erased lub of those array types on the JVM is `Object`.

            In addition, if `isScala2` is true, we mimic the Scala 2 erasure rules and
            also return true for element types upper-bounded by a non-reference type
            such as in `Array[_ <: Int]` or `Array[_ <: UniversalTrait]`.
        """
        def arrayUpperBound(t: Type): Symbol =
            """ A symbol that represents the sort of JVM array that values of type `t` can be stored in:
                - If we can always store such values in a reference array, return Object
                - If we can always store them in a specific primitive array, return the
                  corresponding primitive class
                - Otherwise, return `NoSymbol`.
            """
            match t.dealias:
            case (t: TypeRef) if t.symbol.isClass:
                val sym = t.symbol
                # Only a few classes have both primitives and references as subclasses.
                # We only need to check for primitives because derived value classes in arrays are always boxed.
                if (sym `eq` defn.AnyClass) or (sym `eq` defn.AnyValClass) or (sym `eq` defn.MatchableClass) or (sym `eq` defn.SingletonClass) or isScala2 and not ((t.derivesFrom(defn.ObjectClass) or t.isNullType) | t.isNothingType):
                    NoSymbol
                else if sym.isPrimitiveValueClass: sym
                else: defn.ObjectClass
            case (tp: TypeProxy): arrayUpperBound(tp.translucentSuperType)
            case (tp: AndOrType):
                val repr1 = arrayUpperBound(tp.tp1)
                val repr2 = arrayUpperBound(tp.tp2)
                if repr1 `eq` repr2: repr1
                else if tp.isAnd: repr1.orElse(repr2)
                else: NoSymbol
            case _: NoSymbol

        def fitsInJVMArray(t: Type): Boolean = arrayUpperBound(t).exists
        """ Can one of the JVM Array type store all possible values of type `t`?"""

        match tp.dealias:
        case (tp: TypeRef) if not tp.symbol.isOpaqueAlias:
            not tp.symbol.isClass and not tp.symbol.`is`(JavaDefined) and #[ In Java code, Array[T] can never erase to Object ]# not fitsInJVMArray(tp)
        case (tp: TypeParamRef): not fitsInJVMArray(tp)
        case (tp: TypeAlias): isGenericArrayElement(tp.alias, isScala2)
        case (tp: TypeBounds): not fitsInJVMArray(tp.hi)
        case (tp: MatchType):
            val alts = tp.alternatives
            alts.nonEmpty and not fitsInJVMArray(alts.reduce(OrType(_, _, soft = True)))
        case AppliedType(tycon, _) as tp if tycon.isLambdaSub: not fitsInJVMArray(tp.translucentSuperType)
        case (tp: TypeProxy): isGenericArrayElement(tp.translucentSuperType, isScala2)
        case (tp: AndType):
            isGenericArrayElement(tp.tp1, isScala2) and isGenericArrayElement(tp.tp2, isScala2)
        case (tp: OrType):
            isGenericArrayElement(tp.tp1, isScala2) or isGenericArrayElement(tp.tp2, isScala2)
        case _: False

    def isGeneric(tp: Type)(using Context): Boolean =
        """ Is `tp` an abstract type or polymorphic type parameter, or another unbounded generic type?"""
        match tp.dealias:
        case (tp: TypeRef) if not tp.symbol.isOpaqueAlias: not tp.symbol.isClass
        case (tp: TypeParamRef): True
        case (tp: TypeProxy): isGeneric(tp.translucentSuperType)
        case (tp: AndType): isGeneric(tp.tp1) or isGeneric(tp.tp2)
        case (tp: OrType): isGeneric(tp.tp1) or isGeneric(tp.tp2)
        case _: False

    def isGenericArrayArg(tp: Type)(using Context): Boolean =
        """ Is `tp` of the form `Array^N[T]` where T is generic?"""
        match tp.dealias:
        case defn.ArrayOf(elem): isGenericArrayArg(elem)
        case _: isGeneric(tp)
    end isGenericArrayArg

    def erasedLub(tp1: Type, tp2: Type)(using Context): Type =
        """ The erased least upper bound of two erased types is computed as follows
            - if both argument are arrays of objects, an array of the erased lub of the element types
            - if both arguments are arrays of same primitives, an array of this primitive
            - if one argument is array of primitives and the other is array of objects, Object
            - if one argument is an array, Object
            - otherwise a common superclass or trait S of the argument classes, with the
              following two properties:
                S is minimal: no other common superclass or trait derives from S
                S is last   : in the linearization of the first argument type `tp1`
                              there are no minimal common superclasses or traits that
                              come after S.
            The reason to pick last is that we prefer classes over traits that way,
            which leads to more predictable bytecode and (?) faster dynamic dispatch.
        """
        # We need to short-circuit the following 2 case because the regular lub logic in the else relies on
        # the class hierarchy, which doesn't properly capture `Nothing`/`Null` subtyping behaviour.
        if tp1.isRef(defn.NothingClass) or (tp1.isRef(defn.NullClass) and tp2.derivesFrom(defn.ObjectClass)):  # After erasure, Nothing | T is just T and Null | C is just C, if C is a reference type.  # After erasure, T | Nothing is just T and C | Null is just C, if C is a reference type.
            tp2
        else if tp2.isRef(defn.NothingClass) or (tp2.isRef(defn.NullClass) and tp1.derivesFrom(defn.ObjectClass)):
            tp1
        else:
            match tp1:
            case JavaArrayType(elem1):
                match tp2:
                case JavaArrayType(elem2):
                    if (elem1.isPrimitiveValueType or elem2.isPrimitiveValueType):
                        if (elem1.classSymbol `eq` elem2.classSymbol): #[ same primitive ]# JavaArrayType(elem1) else: defn.ObjectType
                    else: JavaArrayType(erasedLub(elem1, elem2))
                case _: defn.ObjectType
            case _:
                match tp2:
                case JavaArrayType(_): defn.ObjectType
                case _:
                    val cls2 = tp2.classSymbol

                    def takeUntil[T](l: List[T])(f: T => Boolean): List[T] =
                        """ takeWhile+1"""
                        @tailrec def loop(tail: List[T], acc: List[T]): List[T] =
                            match tail:
                            case h :: t: loop(if (f(h)): t else: Nil, h :: acc)
                            case Nil: acc.reverse

                        loop(l, Nil)

                    # We are not interested in anything that is not a supertype of tp2
                    # We filter out Pure from the base classes since CC should not affect binary compatibitlity
                    # and the algorithm here sometimes will take the erasure of Pure
                    # The root problem is described here: https://github.com/scala/scala3/issues/24148
                    val tp2superclasses = tp1.baseClasses.filter(_ != defn.PureClass).filter(cls2.derivesFrom)
                    # From the spec, "Linearization also satisfies the property that a
                    # linearization of a class always contains the linearization of its
                    # direct superclass as a suffix"; it's enough to consider every
                    # candidate up to the first class.
                    val candidates = takeUntil(tp2superclasses)(not _.`is`(Trait))

                    # Candidates st "no other common superclass or trait derives from S"
                    # Also, drop `PairClass` since it is not valid after erasure
                    val minimums =
                        candidates.filter: cand =>
                            cand != defn.PairClass and candidates.forall(x => not x.derivesFrom(cand) or x.eq(cand))

                    # Pick the last minimum to prioritise classes over traits
                    match minimums.lastOption:
                    case Some(lub): valueErasure(lub.typeRef)
                    case _: defn.ObjectType

    def erasedGlb(tp1: Type, tp2: Type)(using Context): Type =
        if compareErasedGlb(tp1, tp2) <= 0: tp1 else: tp2
    """ The erased greatest lower bound of two erased type picks one of the two argument types.

        This operation has the following the properties:
        - Associativity and commutativity, because this method acts as the minimum
          of the total order induced by `compareErasedGlb`.
    """

    def erasedGlb(tps: Iterable[Type])(using Context): Type =
        tps.min(using (a, b) => compareErasedGlb(a, b))
    """ Overload of `erasedGlb` to compare more than two types at once."""

    private def compareErasedGlb(tp1: Type, tp2: Type)(using Context): Int =
        """ A comparison function that induces a total order on erased types,
            where `A <= B` implies that the erasure of `A & B` should be A.

            This order respects the following properties:
            - ErasedValueTypes <= non-ErasedValueTypes
            - arrays <= non-arrays
            - primitives <= non-primitives
            - real classes <= traits
            - subtypes <= supertypes

            Since this isn't enough to order to unrelated classes, we use
            lexicographic ordering of the class symbol full name as a tie-breaker.
            This ensure that `A <= B && B <= A` iff `A =:= B`.

            @see erasedGlb
        """
        # this check is purely an optimization.
        if tp1 `eq` tp2: return 0
        val isEVT1 = tp1.isInstanceOf[ErasedValueType]
        val isEVT2 = tp2.isInstanceOf[ErasedValueType]
        if isEVT1 and isEVT2:
            return:
                compareErasedGlb(tp1.asInstanceOf[ErasedValueType].tycon, tp2.asInstanceOf[ErasedValueType].tycon)
        else if isEVT1: return -1
        else if isEVT2: return 1
        val isArray1 = tp1.isInstanceOf[JavaArrayType]
        val isArray2 = tp2.isInstanceOf[JavaArrayType]
        if isArray1 and isArray2:
            return:
                compareErasedGlb(tp1.asInstanceOf[JavaArrayType].elemType, tp2.asInstanceOf[JavaArrayType].elemType)
        else if isArray1: return -1
        else if isArray2: return 1
        val sym1 = tp1.classSymbol
        val sym2 = tp2.classSymbol

        # Intentionally compare Strings and not Names, since the ordering on
        # Names depends on implementation details like `NameKind#tag`.
        def compareClasses: Int =
            if sym1.isSubClass(sym2): -1
            else if sym2.isSubClass(sym1): 1
            else: sym1.fullName.toString.compareTo(sym2.fullName.toString)

        val isPrimitive1 = sym1.isPrimitiveValueClass
        val isPrimitive2 = sym2.isPrimitiveValueClass
        if isPrimitive1 and isPrimitive2: return compareClasses
        else if isPrimitive1: return -1
        else if isPrimitive2: return 1
        val isRealClass1 = sym1.isRealClass
        val isRealClass2 = sym2.isRealClass
        if isRealClass1 and isRealClass2: return compareClasses
        else if isRealClass1: return -1
        else if isRealClass2: return 1
        compareClasses
    end compareErasedGlb

    def hasStableErasure(tp: Type)(using Context): Boolean =
        """ Does the (possibly generic) type `tp` have the same erasure in all its
            possible instantiations?
        """
        match tp:
        case (tp: TypeRef) if not tp.symbol.isOpaqueAlias:
            match tp.info:
            case TypeAlias(alias): hasStableErasure(alias)
            case (_: ClassInfo): True
            case _: False
        case (_: TypeParamRef): False
        case (_: TypeBounds): False
        case (_: MatchType): False
        case (tp: TypeProxy): hasStableErasure(tp.translucentSuperType)
        case (tp: AndType): hasStableErasure(tp.tp1) and hasStableErasure(tp.tp2)
        case (tp: OrType): hasStableErasure(tp.tp1) and hasStableErasure(tp.tp2)
        case _: False

    def erasePolyFunction(applyInfo: Type)(using Context): Type =
        """ The erasure of `PolyFunction { def apply ... }, given the type of the
            `apply` method `applyInfo`.
             - `PolyFunction { def apply(x_1: P_1, ..., x_N: P_N): R }` erases to FunctionN
               with erased parameters dropped.
             - `PolyFunction { def apply[T_1, T_N]: R }` erases to |R|
        """
        match applyInfo:
        case (info: PolyType): erasure(info.resultType)
        case (info: MethodType): erasure(defn.FunctionType(info.nonErasedParamCount))

    def additionalAdaptationNeeded(implParamTypes: List[Type], implResultType: Type, samParamTypes: List[Type], samResultType: Type)(using Context): (paramNeeded: Boolean, resultNeeded: Boolean) =
        """ Check if LambdaMetaFactory can handle signature adaptation between two method types.

            LMF has limitations on what type adaptations it can perform automatically.
            This method checks whether manual bridging is needed for params and/or result.

            The adaptation rules are:
            - For parameters: primitives and value classes cannot be auto-adapted by LMF
              because the Scala spec requires null to be "unboxed" to the default value,
              but LMF throws `NullPointerException` instead.
            - For results: value classes and Unit cannot be auto-adapted by LMF.
              Non-Unit primitives can be auto-adapted since LMF only needs to box (not unbox).
            - LMF cannot auto-adapt between Object and Array types.

            @param implParamTypes  Parameter types of the implementation method
            @param implResultType  Result type of the implementation method
            @param samParamTypes   Parameter types of the SAM method
            @param samResultType   Result type of the SAM method

            @return (paramNeeded, resultNeeded) indicating what needs bridging
        """
        def sameClass(tp1: Type, tp2: Type) = tp1.classSymbol == tp2.classSymbol

        def autoAdaptedParam(tp: Type) = not tp.isErasedValueType and not tp.isPrimitiveValueType
        """ Can the implementation parameter type `tp` be auto-adapted to a different
            parameter type in the SAM?

            For derived value classes, we always need to do the bridging manually.
            For primitives, we cannot rely on auto-adaptation on the JVM because
            the Scala spec requires null to be "unboxed" to the default value of
            the value class, but the adaptation performed by LambdaMetaFactory
            will throw a `NullPointerException` instead.
        """

        def autoAdaptedResult(tp: Type) =
            not tp.isErasedValueType and not (tp.classSymbol `eq` defn.UnitClass)
        """ Can the implementation result type be auto-adapted to a different result
            type in the SAM?

            For derived value classes, it's the same story as for parameters.
            For non-Unit primitives, we can actually rely on the `LambdaMetaFactory`
            adaptation, because it only needs to box, not unbox, so no special
            handling of null is required.
        """

        # LambdaMetaFactory cannot auto-adapt between Object and Array types
        val paramAdaptationNeeded =
            implParamTypes.lazyZip(samParamTypes).exists: (implType, samType) =>
                not sameClass(implType, samType)
                and (not autoAdaptedParam(implType) or samType.isInstanceOf[JavaArrayType])

        val resultAdaptationNeeded =
            not sameClass(implResultType, samResultType) and not autoAdaptedResult(implResultType)

        (paramAdaptationNeeded, resultAdaptationNeeded)
    end additionalAdaptationNeeded

    def samExpansionNotNeeded(cls: ClassSymbol)(using Context): Boolean =
        """ Check if LambdaMetaFactory can handle the SAM method's required signature adaptation.

            When a SAM method overrides other methods, the erased signatures must be compatible
            to be qualifies as a valid functional interface on JVM.
            This method returns true if all overridden methods have compatible erased signatures
            that LMF can auto-adapt (or don't need adaptation).

            Additionally, all abstract methods from parent traits must be either:
            - Still abstract in the SAM class (so they are the SAM method), or
            - Overridden by the SAM method (so the lambda implements them via the SAM)
            Otherwise, a lambda generated by LMF won't inherit the concrete implementation
            and will fail with AbstractMethodError at runtime.

            When this returns true, the SAM class does not need to be expanded.

            @param cls  The SAM class to check
            @return     true if LMF can handle the required adaptation
        """
        match cls.typeRef.possibleSamMethods:
        case Seq(samMeth):
            val samMethSym = samMeth.symbol

            # Check that all abstract methods from parent traits are covered by the SAM method
            # or remain abstract in the SAM class.
            # If a parent trait's abstract method is implemented by a non-SAM method,
            # the lambda generated by LMF won't inherit that implementation (see i24826).
            val parentAbstractMethodsCoveredBySam =
                cls.directlyInheritedTraits.forall: parentTrait =>
                    parentTrait.typeRef.possibleSamMethods.forall: absMethod =>
                        # Either the SAM method overrides this abstract method
                        # Or the method remains abstract in the SAM class
                        val absMethodSym = absMethod.symbol
                        samMethSym.allOverriddenSymbols.contains(absMethodSym)
                        or cls.typeRef.member(absMethodSym.name).alternatives.exists(_.symbol.`is`(Deferred))

            if not parentAbstractMethodsCoveredBySam: return False
            val erasedSamInfo = transformInfo(samMethSym, samMeth.info)
            val (erasedSamParamTypes, erasedSamResultType) =
                match erasedSamInfo:
                case (mt: MethodType): (mt.paramInfos, mt.resultType)
                case _: return False
            samMethSym.allOverriddenSymbols.forall: overridden =>
                val erasedOverriddenInfo = transformInfo(overridden, overridden.info)
                match erasedOverriddenInfo:
                case (mt: MethodType):
                    val (paramNeeded, resultNeeded) =
                        additionalAdaptationNeeded(erasedSamParamTypes, erasedSamResultType, mt.paramInfos, mt.resultType)
                    not (paramNeeded or resultNeeded)
                case _: True
        case _: False
    end samExpansionNotNeeded
end TypeErasure

from TypeErasure import *

class TypeErasure(sourceLanguage: SourceLanguage, semiEraseVCs: Boolean, isConstructor: Boolean, isSymbol: Boolean, inSigName: Boolean):
    """ @param sourceLanguage Adapt our erasure rules to mimic what the given language
                              would do.
        @param semiEraseVCs   If true, value classes are semi-erased to ErasedValueType
                              (they will be fully erased in `ElimErasedValueType`).
                              If false, they are erased like normal classes.
        @param isConstructor  Argument forms part of the type of a constructor
        @param isSymbol       If true, the type being erased is the info of a symbol.
        @param inSigName      This eraser is used for `TypeErasure.sigName`,
                              see `TypeErasure#apply` for more information.
    """
    private def apply(tp: Type)(using Context): Type =
        """  The erasure |T| of a type T.

             If computing the erasure of T requires erasing a WildcardType or an
             uninstantiated type variable, then an exception signaling an internal
             error will be thrown, unless `inSigName` is set in which case WildcardType
             will be returned.

            In all other situations, |T| will be computed as follow:
             - For a refined type scala.Array[T]:
                - {Scala 2} if T is Nothing or Null, []Object
                - otherwise, if T <: Object, []|T|
                - otherwise, if T is a type parameter coming from Java, []Object
                - otherwise, Object
             - For a term ref p.x, the type <noprefix> # x.
             - For a refined type scala.PolyFunction { def apply[...]: R }, |R|
             - For a refined type scala.PolyFunction { def apply(...): R }, FunctionN where N is # non-erased params in (...)
             - For a typeref scala.Any, scala.AnyVal, scala.Singleton, scala.Tuple, or scala.*: : |java.lang.Object|
             - For a typeref scala.Unit, |scala.runtime.BoxedUnit|.
             - For a typeref scala.FunctionN, where N > MaxImplementedFunctionArity, scala.FunctionXXL
             - For a typeref scala.ContextFunctionN, | scala.FunctionN |
             - For a typeref P.C where C refers to a class, <noprefix> # C.
             - For a typeref P.C where C refers to an alias type, the erasure of C's alias.
             - For a typeref P.C where C refers to an abstract type, the erasure of C's upper bound.
             - For a this-type C.this, the type itself.
             - For all other type proxies: The erasure of the underlying type.
             - For T1 & T2, the erased glb of |T1| and |T2| (see erasedGlb)
             - For T1 | T2, the first base class in the linearization of T which is also a base class of T2
             - For => T, ()T
             - For a method type (Fs)scala.Unit, (|Fs|)scala.Unit.
             - For any other uncurried method type (Fs)T, (|Fs|)|T|.
             - For a curried method type (Fs1)(Fs2)T, (|Fs1|,Es2)ET where (Es2)ET = |(Fs2)T|.
             - For a polymorphic type [Ts](Ps)T, |(Ps)T|
             _ For a polymorphic type [Ts]T where T is not a method type, ()|T|
             - For the class info type of java.lang.Object, the same type without any parents.
             - For a class info type of a value class, the same type without any parents.
             - For any other class info type with parents Ps, the same type with
               parents |Ps|, but with duplicate references of Object removed.
             - For NoType or NoPrefix, the type itself.
             - For any other type, exception.
        """
        val etp =
            match tp:
            case (_: ErasedValueType): tp
            case (tp: TypeRef):
                val sym = tp.symbol
                if not sym.isClass: self(checkedSuperType(tp))
                else if semiEraseVCs and sym.isDerivedValueClass: eraseDerivedValueClass(tp)
                else if defn.isSyntheticFunctionClass(sym): defn.functionTypeErasure(sym)
                else if sym == defn.PolyFunctionClass: defn.ObjectType
                else: eraseNormalClassRef(tp)
            # At the beginning the $sp$ trait symbols are not present so up until
            # erasure need to consider the signature of def foo(x: Foo[Int]): Int as
            # foo(Foo):Int. Only at erasure do the symbols swap. This ensures
            # the signatures don't change before erasure which is required (meta-ordering
            # constraint in Compiler.scala)
            case Specialization(spec) if ((ctx.phase == erasurePhase or ctx.erasedTypes) and spec.isSpecialized and ctx.property(DisallowSpecialized).isEmpty):
                val specName = spec.newSpecializedTraitName
                val interfaceSymbol = spec.symbol.owner.enclosingPackageClass.info.decls.lookup(specName)
                assert(interfaceSymbol.exists and interfaceSymbol.isClass)
                self(interfaceSymbol.typeRef.appliedTo(spec.unspecializedTypeArgs))
            case (tp: AppliedType):
                val tycon = tp.tycon
                if (tycon.isRef(defn.ArrayClass)): eraseArray(tp)
                else if (tycon.isRef(defn.PairClass)): erasePair(tp)
                else if (tp.isRepeatedParam): apply(tp.translateFromRepeated(toArray = sourceLanguage.isJava))
                else if (semiEraseVCs and tycon.classSymbol.isDerivedValueClass): eraseDerivedValueClass(tp)
                else: self(checkedSuperType(tp))
            case (tp: TermRef): self(underlyingOfTermRef(tp))
            case (_: ThisType): self(tp.widen)
            case SuperType(thistpe, supertpe):
                val eThis = self(thistpe)
                val eSuper = self(supertpe)
                if eThis.isInstanceOf[WildcardType] or eSuper.isInstanceOf[WildcardType]: WildcardType
                else: SuperType(eThis, eSuper)
            case ExprType(rt): defn.FunctionType(0)
            case defn.PolyFunctionOf(mt): erasePolyFunction(mt)
            case (tp: TypeVar) if not tp.isInstantiated:
                assert(inSigName, i"Cannot erase uninstantiated type variable {tp}")
                WildcardType
            case (tp: TypeProxy): self(tp.underlying)
            # When erasing something that is `A & Pure` or `Pure & A`, we should take the erasure of A
            # This also work for [T <: Pure] `T & A` or `A & T`
            # The root problem is described here: https://github.com/scala/scala3/issues/24113
            case AndType(tp1, tp2) if tp1.dealias.classSymbol == defn.PureClass: self(tp2)
            case AndType(tp1, tp2) if tp2.dealias.classSymbol == defn.PureClass: self(tp1)
            case AndType(tp1, tp2) as tp:
                if sourceLanguage.isJava: self(tp1)
                else if sourceLanguage.isScala2:
                    self(Scala2Erasure.intersectionDominator(Scala2Erasure.flattenedParents(tp)))
                else:
                    val e1 = self(tp1)
                    val e2 = self(tp2)
                    if e1.isInstanceOf[WildcardType] or e2.isInstanceOf[WildcardType]: WildcardType
                    else: erasedGlb(e1, e2)
            case OrType(tp1, tp2):
                val e1 = self(tp1)
                val e2 = self(tp2)

                val result =
                    if e1.isInstanceOf[WildcardType] or e2.isInstanceOf[WildcardType]: WildcardType
                    else: TypeComparer.orType(e1, e2, isErased = True)

                def isNullStripped =
                    tp2.isNullType and e1.derivesFrom(defn.ObjectClass)
                    or tp1.isNullType and e2.derivesFrom(defn.ObjectClass)

                if isSymbol and sourceLanguage.isScala2 and ctx.settings.scalajs.value and not isNullStripped:
                    # In Scala2Unpickler we unpickle Scala.js pseudo-unions as if they were
                    # real unions, but we must still erase them as Scala 2 would to emit
                    # the correct signatures in SJSIR.
                    # We only do this when `isSymbol` is true since in other situations we
                    # cannot distinguish a Scala.js pseudo-union from a Scala 3 union that
                    # has been substituted into a Scala 2 type (e.g., via `asSeenFrom`),
                    # erasing these unions as if they were pseudo-unions could have an
                    # impact on overriding relationships so it's best to leave them
                    # alone (and this doesn't impact the SJSIR we generate).
                    JSDefinitions.jsdefn.PseudoUnionType
                else: result
            case (tp: MethodType):
                def paramErasure(tpToErase: Type) =
                    erasureFn(sourceLanguage, semiEraseVCs, isConstructor, isSymbol, inSigName = False)(tpToErase)

                val (names, formals0) =
                    if tp.hasErasedParams:
                        tp.paramNames.zip(tp.paramInfos).zip(tp.paramErasureStatuses).collect:
                            case (param, isErased) if not isErased: param
                        .unzip
                    else: (tp.paramNames, tp.paramInfos)
                val formals = formals0.mapConserve(paramErasure)
                match eraseResult(tp.resultType):
                case (rt: MethodType):
                    tp.derivedLambdaType(names ++ rt.paramNames, formals ++ rt.paramInfos, rt.resultType)
                case NoType:
                    # Can happen if we smuggle in a Nothing in the qualifier. Normally we prevent that
                    # in Checking.checkMembersOK, but compiler-generated code can bypass this test.
                    # See i15377.scala for a test case.
                    NoType
                case rt: tp.derivedLambdaType(names, formals, rt)
            case (tp: PolyType): self(tp.resultType)
            case ClassInfo(pre, cls, parents, decls, _) as tp:
                if (cls.`is`(Package)): tp
                else:
                    def eraseParent(tp: Type)(using Context) =  # note: can't be opaque, since it's a class parent
                        match tp.dealias:
                        case (tp: AppliedType) if tp.tycon.isRef(defn.PairClass): defn.ObjectType
                        case _: apply(tp)

                    val erasedParents: List[Type] =
                        if ((cls `eq` defn.ObjectClass) or cls.isPrimitiveValueClass): Nil
                        else:
                            # Match corresponding tree erasure in Erasure::typedClassDef
                            val parents1 =  # {source: inline trait Bar[T: Specialized] extends Foo[T] both specialized traits} inline trait Bar$sp$Int extends Object, Bar, Foo$sp$Int
                                if cls.isSpecializedTraitInterface:
                                    val (obj :: originalTrait :: inheritedParents) = (parents: @unchecked)
                                    eraseParent(obj) :: apply(originalTrait)(using disallowSpecializedCtx) :: inheritedParents.mapConserve(eraseParent(_)(using allowSpecializedCtx))
                                else if cls.isSpecializedTraitImplementationClass and not cls.isRawSpecializedTraitImplementationClass:
                                    # {source: Bar, Foo both specialized traits} class Bar$impl$Int extends Object, Bar$sp$Int, Bar(10)
                                    val (objectParent :: traitSpParent :: originalTraitSpecializedParent :: Nil) = (parents: @unchecked)
                                    eraseParent(objectParent) :: eraseParent(traitSpParent)(using allowSpecializedCtx) :: apply(originalTraitSpecializedParent)(using disallowSpecializedCtx) :: Nil
                                else:
                                    val originalSpecializedTraits =
                                        parents.filter(p => p.typeSymbol.isSpecializedTrait).map(eraseParent(_)(using allowSpecializedCtx))

                                    # {source: class Bar extends Foo[Int](10) with Baz[Int](10)}
                                    # class Bar extends Object, Foo(10), Baz(10), Foo$sp$Int, Baz$sp$Int
                                    parents.mapConserve(p => if p.typeSymbol.isSpecializedTrait: apply(p)(using disallowSpecializedCtx) else: eraseParent(p)) ::: originalSpecializedTraits

                            match parents1:
                            case tr :: trs1:
                                assert(not tr.classSymbol.`is`(Trait), i"{cls} has bad parents {parents}%, %")
                                val tr1 = if (cls.`is`(Trait)): defn.ObjectType else: tr
                                tr1 :: trs1.filterNot(_.isAnyRef)
                            case nil: nil

                    val erasedDecls =
                        decls.filteredScope(
                            keep = sym => not sym.isType or sym.isClass,
                            rename = sym =>
                                if sym.lastKnownDenotation.unforcedAnnotation(defn.TargetNameAnnot).isDefined and sym.targetName != sym.name:
                                    sym.targetName
                                else: None
                        )

                    val selfType1 = if cls.`is`(Module): cls.sourceModule.termRef else: NoType
                    tp.derivedClassInfo(NoPrefix, erasedParents, erasedDecls, selfType1)
                    # can't replace selftype by NoType because this would lose the sourceModule link
            case (_: ErrorType) | JavaArrayType(_): tp
            case (tp: WildcardType):
                assert(inSigName, i"Cannot erase wildcard type {tp}")
                WildcardType
            case tp if (tp `eq` NoType) or (tp `eq` NoPrefix): tp

        assert(not etp.isInstanceOf[WildcardType] or inSigName, i"Unexpected WildcardType erasure for {tp}")
        etp

    private def checkedSuperType(tp: TypeProxy)(using Context): Type =
        """ Like translucentSuperType, but issue a fatal error if it does not exist.
            If using the best-effort option, the fatal error will not be issued.
        """
        val tp1 = tp.translucentSuperType
        if not tp1.exists:
            val typeErr =
                match tp.typeConstructor:
                case (tycon: TypeRef): MissingType(tycon.prefix, tycon.name)
                case _: TypeError(em"Cannot resolve reference to {tp}")

            if ctx.isBestEffort: report.error(typeErr.toMessage) else: raise typeErr
        tp1

    private def underlyingOfTermRef(tp: TermRef)(using Context) =
        """ Widen term ref, skipping any `()` parameter of an eventual getter. Used to erase a TermRef.
            Since getters are introduced after erasure, one would think that erasing a TermRef
            could just use `widen`. However, it's possible that the TermRef got read from a class
            file after Getters (i.e. in the backend). In that case, the reference will not get
            an earlier denotation even when time travelling forward to erasure. Hence, we
            need to take the extra precaution of going from nullary method types to their resuls.
            A test case where this is needed is pos/i15649.scala, which fails non-deterministically
            if `underlyingOfTermRef` is replaced by `widen`.
        """
        match tp.widen:
        case MethodType(Nil) as tpw if tp.symbol.isGetter: tpw.resultType
        case tpw: tpw

    private def eraseArray(tp: Type)(using Context) =
        val defn.ArrayOf(elemtp) = (tp: @unchecked)
        if isGenericArrayElement(elemtp, isScala2 = sourceLanguage.isScala2): defn.ObjectType
        else if sourceLanguage.isScala2 and (elemtp.hiBound.isNullType or elemtp.hiBound.isNothingType):
            JavaArrayType(defn.ObjectType)
        else:
            ctx.handleRecursive("erase array type", tp):
                match erasureFn(sourceLanguage, semiEraseVCs = False, isConstructor, isSymbol, inSigName)(elemtp):
                case (_: WildcardType): WildcardType
                case elem: JavaArrayType(elem)

    private def erasePair(tp: Type)(using Context): Type =
        val arity = tupleArity(tp)
        if arity == -2: WildcardType  # erasure depends on an uninstantiated type variable or WildcardType
        else if arity == -1: defn.ProductClass.typeRef
        else if arity <= Definitions.MaxTupleArity: defn.TupleType(arity).nn
        else: defn.TupleXXLClass.typeRef

    def eraseInfo(tp: Type, sym: Symbol)(using Context): Type =
        """ The erasure of a symbol's info. This is different from `apply` in the way `ExprType`s and
            `PolyType`s are treated. `eraseInfo` maps them to method types, whereas `apply` maps them
            to the underlying type.
        """
        val tp1 =
            match tp:
            case (tp: MethodicType): integrateContextResults(tp, contextResultCount(sym))
            case _: tp

        match tp1:
        # Note that params with ExprTypes are eliminated by ElimByName,
        # but potentially re-introduced by ResolveSuper, when we add
        # forwarders to mixin methods.
        # See doc comment for ElimByName for speculation how we could improve this.
        case ExprType(rt):
            if sym.`is`(Param): apply(tp1)
            else: MethodType(Nil, Nil, eraseResult(rt.translateFromRepeated(toArray = sourceLanguage.isJava)))
        case (tp1: PolyType):
            if sym.isAnonymousFunction:
                val defn.FunctionTypeOfMethod(mt) = tp1.resType.dealias.runtimeChecked
                self(mt)
            else:
                match eraseResult(tp1.resType):
                case (rt: MethodType): rt
                case rt: MethodType(Nil, Nil, rt)
        case tp1: self(tp1)

    private def eraseDerivedValueClass(tp: Type)(using Context): Type =
        val cls = tp.classSymbol.asClass
        val unbox = valueClassUnbox(cls)
        if unbox.exists:
            val genericUnderlying = unbox.info.resultType
            val underlying = tp.select(unbox).widen.resultType
            # The underlying part of an ErasedValueType cannot be an ErasedValueType itself
            val erase = erasureFn(sourceLanguage, semiEraseVCs = False, isConstructor, isSymbol, inSigName)
            val erasedUnderlying = erase(underlying)
            if erasedUnderlying.isInstanceOf[WildcardType]: return WildcardType

            # Ideally, we would just use `erasedUnderlying` as the erasure of `tp`, but to
            # be binary-compatible with Scala 2 we need two special cases for polymorphic
            # value classes:
            # - Given `class Foo[A](x: A) extends AnyVal`, `Foo[X]` should erase like
            #   `X`, except if its a primitive in which case it erases to the boxed
            #   version of this primitive.
            # - Given `class Bar[A](x: Array[A]) extends AnyVal`, `Bar[X]` will be
            #   erased like `Array[A]` as seen from its definition site, no matter
            #   the `X` (same if `A` is bounded).
            #
            # The binary compatibility is checked by tests/run/i8001
            val erasedValueClass =
                if erasedUnderlying.isPrimitiveValueType and not genericUnderlying.isPrimitiveValueType:
                    defn.boxedType(erasedUnderlying)
                else if genericUnderlying.derivesFrom(defn.ArrayClass): erasure(genericUnderlying)
                else: erasedUnderlying

            if erasedValueClass.exists: ErasedValueType(cls.typeRef, erasedValueClass)
            else:
                assert(ctx.reporter.errorsReported, i"no erasure for {underlying}")
                NoType
        else: NoType

    private def eraseNormalClassRef(tref: TypeRef)(using Context): Type =
        val cls = tref.symbol.asClass
        (if (cls.owner.`is`(Package)): normalizeClass(cls) else: cls).typeRef

    def eraseResult(tp: Type)(using Context): Type =
        """ The erasure of a function result type."""
        # For a value class V, "new V(x)" should have type V for type adaptation to work
        # correctly (see SIP-15 and [[Erasure.Boxing.adaptToType]]), so the result type of a
        # constructor method should not be semi-erased.
        if semiEraseVCs and isConstructor and not tp.isInstanceOf[MethodOrPoly]:
            erasureFn(sourceLanguage, semiEraseVCs = False, isConstructor, isSymbol, inSigName).eraseResult(tp)
        else if isErasedToVoid(tp):
            # This should always be UnitType. However, there is one exception: if we
            # are computing the erasure of a Scala 2 symbol whose result type is a
            # Scala.js pseudo-union type, we must preserve the pseudo-union.
            # Typical example: js.undefined, which returns a `Unit | Nothing`.
            if ctx.settings.scalajs.value and isSymbol and sourceLanguage.isScala2:
                match apply(tp):
                case erased if erased.isRef(JSDefinitions.jsdefn.PseudoUnionClass): erased
                case _: defn.UnitType
            else: defn.UnitType
        else: apply(tp)

    private def isErasedToVoid(tp: Type)(using Context): Boolean =
        tp.isRef(defn.UnitClass) or nonClassEqUnit(tp)
    """ True if a result type should erase to JVM void.

        `isRef(UnitClass)` covers `Unit` and aliases of `Unit` without full equality.
        `=:=` is kept for remaining Unit-equivalent types, but must not be used on
        class TypeRefs: comparing them to `Unit` forces base classes, which is cyclic
        for nested self-typed traits loaded from TASTy (#26959, introduced by #26252).
    """

    private def nonClassEqUnit(tp: Type)(using Context): Boolean =
        match tp.stripTypeVar:
        case (tref: TypeRef) if tref.symbol.isClass: False
        case AnnotatedType(tp1, _): nonClassEqUnit(tp1)
        case _: tp =:= defn.UnitType

    private def sigName(tp: Type)(using Context): TypeName =
        """ The name of the type as it is used in `Signature`s.

            If `tp` is WildcardType, or if computing its erasure requires erasing a
            WildcardType or an uninstantiated type variable, then the special name
            `tpnme.Uninstantiated` which is used to signal an underdefined signature
            is used.

            Note: Need to ensure correspondence with erasure!
        """
        printOnAssertionError(s"no sig for {tp}"):
            match tp:
            case (tp: TypeRef):
                if (not tp.denot.exists): raise new MissingType(tp.prefix, tp.name)
                val sym = tp.symbol
                if (not sym.isClass):
                    val info = checkedSuperType(tp)
                    if (not info.exists): assert(False, i"undefined: {tp} with symbol {sym}")
                    return sigName(info)
                if (semiEraseVCs and sym.isDerivedValueClass):
                    val erasedVCRef = eraseDerivedValueClass(tp)
                    if (erasedVCRef.exists): return sigName(erasedVCRef)
                if (defn.isSyntheticFunctionClass(sym)): sigName(defn.functionTypeErasure(sym))
                else:
                    val cls = normalizeClass(sym.asClass)

                    val fullName =
                        if not ctx.erasedTypes:
                            # It's important to use the initial symbol to compute the full name
                            # because the current symbol might have a different name or owner
                            # and signatures are required to be stable before erasure.
                            cls.initial.fullName
                        else: cls.fullName

                    fullName.asTypeName
            case (tp: AppliedType):
                val sym = tp.tycon.typeSymbol
                sigName:
                    #[ todo: what about repeatedParam? ]# if (erasureDependsOnArgs(sym)): self(tp)
                    else if (sym.isClass): tp.underlying
                    else: checkedSuperType(tp)
            case ErasedValueType(_, underlying): sigName(underlying)
            case JavaArrayType(elem):
                val elemName = sigName(elem)
                if elemName `eq` tpnme.Uninstantiated: elemName else: elemName ++ "[]"
            case (tp: TermRef): sigName(underlyingOfTermRef(tp))
            case ExprType(rt): sigName(defn.FunctionNOf(Nil, rt))
            case (tp: TypeVar) if not tp.isInstantiated: tpnme.Uninstantiated
            case defn.PolyFunctionOf(_) as tp:
                # we need this case rather than falling through to the default
                # because RefinedTypes <: TypeProxy and it would be caught by
                # the case immediately below
                sigName(self(tp))
            case (tp: TypeProxy): sigName(tp.underlying)
            case (tp: WildcardType): tpnme.Uninstantiated
            case (_: ErrorType) | NoType: tpnme.ERROR
            case _:
                val erasedTp = self(tp)
                assert(erasedTp `ne` tp, tp)
                sigName(erasedTp)
