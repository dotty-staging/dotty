# package dotty.tools
# package dotc
# package core
from .TypeErrors import CyclicReference, TypeError
from .Symbols import *
from .Flags import *
from .Names import *
from .StdNames import *
from .NameOps import *
from .NullOpsDecorator import *
from .NameKinds import SkolemName, WildcardParamName
from .Scopes import *
from .Constants import *
from .Contexts import *
from .Phases import *
from .Annotations import *
from .SymDenotations import *
from .Decorators import *
from .Denotations import *
from .Periods import *
from .CheckRealizable import *
from .Variances import Variance, setStructuralVariances, Invariant
from .typer import Nullables
from .util.Stats import *
from .util import SimpleIdentityMap, SimpleIdentitySet
from .ast.tpd import *
from .ast import TreeTypeMap
from .printing.Texts import *
from .printing import Printer
from .Hashable import *
from .Uniques import *
from .collection import mutable
from .config import Config
from .config.Feature import sourceVersion
from .config import SourceVersion
from .annotation import tailrec, constructorOnly
import scala.util.hashing.MurmurHash3 as hashing
from .config.Printers import core, typr, matchTypes
from .reporting import trace, Message
from java.lang.ref import WeakReference
from .compiletime import uninitialized
from .ContextOps import isRechecking
from .cc import *
from .cc.Capability import Capabilities
from .cc.CaptureOps import derivedCapturingType, isRetains, isRetainsLike, isTrackableRef
from .CaptureSet import IdentityCaptRefMap
from .Capabilities import *
from .transform.Recheck import currentRechecker
from scala.annotation.internal import sharable
from scala.annotation import threadUnsafe
from scala.util.control import NonFatal

object Types extends TypeUtils, TypeApplications:
    @sharable private var nextId := 0
    witness def eqType: CanEqual[Type, Type] = CanEqual.derived

    abstract class Type extends Hashable, printing.Showable:
        " Main class representing types.\n\n The principal subclasses and sub-objects are as follows:\n\n ```none\n Type -+- ProxyType --+- NamedType ----+--- TypeRef\n       |              |                 \\\n       |              +- SingletonType-+-+- TermRef\n       |              |                |\n       |              |                +--- ThisType\n       |              |                +--- SuperType\n       |              |                +--- ConstantType\n       |              |                +--- TermParamRef\n       |              |                +----RecThis\n       |              |                +--- SkolemType\n       |              +- TypeParamRef\n       |              +- RefinedOrRecType -+-- RefinedType\n       |              |                    +-- RecType\n       |              +- AppliedType\n       |              +- TypeBounds\n       |              +- ExprType\n       |              +- AnnotatedType\n       |              +- TypeVar\n       |              +- HKTypeLambda\n       |              +- MatchType\n       |              +- FlexibleType\n       |              +- LazyRef\n       |\n       +- GroundType -+- AndType\n                      +- OrType\n                      +- MethodOrPoly ---+-- PolyType\n                      |                  +-- MethodType\n                      +- ClassInfo\n                      |\n                      +- NoType\n                      +- NoPrefix\n                      +- ErrorType\n                      +- WildcardType\n ```\n\n Note: please keep in sync with copy in `docs/docs/internals/type-system.md`."
        # ----- Tests -----------------------------------------------------

        #    // debug only: a unique identifier for a type
        #    val uniqId = { nextId = nextId + 1; nextId }
        #    if uniqId == 19555 then trace.dumpStack()

        @sharable private var mightBeProvisional := True
        """ A cache indicating whether the type was still provisional, last time we checked"""

        open def isProvisional(using Context): Boolean = mightBeProvisional and testProvisional
        """ Is this type still provisional? This is the case if the type contains, or depends on,
            uninstantiated type variables or type symbols that have the Provisional flag set.
            This is an antimonotonic property - once a type is not provisional, it stays so forever.

            FIXME: The semantics of this flag are broken by the existence of `TypeVar#resetInst`,
                   a non-provisional type could go back to being provisional after
                   a call to `resetInst`. This means all caches that rely on `isProvisional`
                   can likely end up returning stale results.
        """

        private def testProvisional(using Context): Boolean =
            class ProAcc extends TypeAccumulator[Boolean]:
                override def apply(x: Boolean, t: Type) = x or test(t, self)

            def test(t: Type, theAcc: TypeAccumulator[Boolean] | Null): Boolean =
                if t.mightBeProvisional:
                    t.mightBeProvisional :=
                        match t:
                        case (t: TypeRef):
                            t.currentSymbol.isProvisional or not t.currentSymbol.isStatic and:
                                (t: Type).mightBeProvisional := False  # break cycles
                                test(t.prefix, theAcc) or t.denot.infoOrCompleter.matchWith:
                                    case (info: LazyType): True
                                    case (info: AliasingBounds): test(info.alias, theAcc)
                                    case TypeBounds(lo, hi): test(lo, theAcc) or test(hi, theAcc)
                                    case _: False
                        case (t: TermRef): not t.currentSymbol.isStatic and test(t.prefix, theAcc)
                        case (t: AppliedType): t.fold(False, (x, tp) => x or test(tp, theAcc))
                        case (t: TypeVar): not t.isPermanentlyInstantiated or test(t.permanentInst, theAcc)
                        case (t: LazyRef): not t.completed or test(t.ref, theAcc)
                        case (t: ParamRef):
                            (t: Type).mightBeProvisional := False  # break cycles
                            test(t.underlying, theAcc)
                        case _: (if theAcc != None: theAcc else: ProAcc()).foldOver(False, t)
                t.mightBeProvisional
            end test

            test(self, None)
        end testProvisional

        def exists: Boolean = self.ne(NoType)
        """ Is this type different from NoType?"""

        inline def orElse(inline that: Type): Type = if (exists): self else: that
        """ This type, if it exists, otherwise `that` type"""

        def isValueType: Boolean = self.isInstanceOf[ValueType]
        """ Is this type a value type?"""

        def isValueTypeOrLambda: Boolean = isValueType or self.isInstanceOf[TypeLambda]
        """ Is this a value type or a type lambda?"""

        def isValueTypeOrWildcard: Boolean = isValueType or self.isInstanceOf[WildcardType]
        """ Is this a value type or a wildcard?"""

        def isStable(using Context): Boolean =
            """ Does this type denote a stable reference (i.e. singleton type)?

               Like in isStableMember, "stability" means idempotence.
               Rationale: If an expression has a stable type, the expression must be idempotent, so stable types
               must be singleton types of stable expressions.
            """
            match stripTypeVar:
            case (tp: TermRef): tp.symbol.isStableMember and tp.prefix.isStable or tp.info.isStable
            case (_: SingletonType) | NoPrefix: True
            case (tp: RefinedOrRecType): tp.parent.isStable
            case (tp: ExprType): tp.resultType.isStable
            case (tp: AnnotatedType):
                # NOTE UncheckedStableAnnot was originally meant to be put on fields,
                # not on types. Allowing it on types is a Scala 3 extension. See:
                # https://www.scala-lang.org/files/archive/spec/2.11/11-annotations.html#scala-compiler-annotations
                tp.annot.symbol == defn.UncheckedStableAnnot or tp.parent.isStable
            case (tp: AndType):
                tp.tp1.isStable and (realizability(tp.tp2) `eq` Realizable)
                or tp.tp2.isStable and (realizability(tp.tp1) `eq` Realizable)
            case (tp: AppliedType): tp.cachedIsStable
            case _: False

        open def isRef(sym: Symbol, skipRefined: Boolean = True)(using Context): Boolean =
            """ Is this type a (possibly refined, applied, aliased or annotated) type reference
                to the given type symbol?
                @sym  The symbol to compare to. It must be a class symbol or abstract type.
                      It makes no sense for it to be an alias type because isRef would always
                      return false in that case.
            """
            match self:
            case (this1: TypeRef):
                # avoid forcing symbol if it's a class, not a type alias (see i15177.FakeEnum.scala)
                if this1.symbol.isClass: this1.symbol `eq` sym  # see comment in Namer#TypeDefCompleter#typeSig
                else:
                    match this1.info:
                    case TypeAlias(tp): tp.isRef(sym, skipRefined)
                    case _: this1.symbol `eq` sym
            case (this1: RefinedOrRecType) if skipRefined: this1.parent.isRef(sym, skipRefined)
            case (this1: AppliedType):
                this2 = this1.dealias
                if (this2 `ne` this1): this2.isRef(sym, skipRefined) else: this1.underlying.isRef(sym, skipRefined)
            case (this1: TypeVar): this1.instanceOpt.isRef(sym, skipRefined)
            case (this1: AnnotatedType): this1.parent.isRef(sym, skipRefined)
            case _: False

        open def isDirectRef(sym: Symbol)(using Context): Boolean =
            """ Is this type a (neither aliased nor applied nor annotated) reference to class `sym`?"""
            match stripTypeVar:
            case (this1: TypeRef): this1.name == sym.name and #[ avoid forcing info if names differ ]# (this1.symbol `eq` sym)
            case _: False

        open def isAny(using Context): Boolean = isRef(defn.AnyClass, skipRefined = False)
        open def isAnyRef(using Context): Boolean = isRef(defn.ObjectClass, skipRefined = False)
        open def isAnyKind(using Context): Boolean = isRef(defn.AnyKindClass, skipRefined = False)

        open def isTopType(using Context): Boolean =
            match dealias:
            case (tp: TypeRef): defn.topClasses.contains(tp.symbol)
            case _: False

        open def isExactlyNull(using Context): Boolean =
            """ Is this type exactly Null (no vars, aliases, refinements etc allowed)?"""
            match self:
            case (tp: TypeRef): tp.name == tpnme.Null and (tp.symbol `eq` defn.NullClass)
            case _: False

        open def isExactlyNothing(using Context): Boolean =
            """ Is this type exactly Nothing (no vars, aliases, refinements etc allowed)?"""
            match self:
            case (tp: TypeRef): tp.name == tpnme.Nothing and (tp.symbol `eq` defn.NothingClass)
            case AndType(tp1, tp2): tp1.isExactlyNothing or tp2.isExactlyNothing
            case OrType(tp1, tp2): tp1.isExactlyNothing and tp2.isExactlyNothing
            case _: False

        open def isExactlyAny(using Context): Boolean =
            """ Is this type exactly Any (no vars, aliases, refinements etc allowed)?"""
            match self:
            case (tp: TypeRef): tp.name == tpnme.Any and (tp.symbol `eq` defn.AnyClass)
            case AndType(tp1, tp2): tp1.isExactlyAny and tp2.isExactlyAny
            case OrType(tp1, tp2): tp1.isExactlyAny or tp2.isExactlyAny
            case _: False

        open def isTopOfSomeKind(using Context): Boolean =
            """ Is this type exactly `Any`, or a type lambda ending in `Any`?"""
            match dealias:
            case (tp: TypeLambda): tp.resType.isTopOfSomeKind
            case _: isExactlyAny

        open def isBottomType(using Context): Boolean =
            if ctx.mode.`is`(Mode.SafeNulls) and not ctx.phase.erasedTypes: hasClassSymbol(defn.NothingClass)
            else: isBottomTypeAfterErasure

        open def isBottomTypeAfterErasure(using Context): Boolean =
            d = defn
            hasClassSymbol(d.NothingClass) or hasClassSymbol(d.NullClass)

        def derivesFrom(cls: Symbol, defaultIfUnknown: Boolean = False)(using Context): Boolean =
            """ True if this type is an instance of the given `cls` or an instance of
                a non-bottom subclass of `cls`.
            """
            inline def isLowerBottomType(tp: Type) =
                tp.isBottomType
                and (tp.hasClassSymbol(defn.NothingClass) or cls != defn.NothingClass and not cls.isValueClass)

            def loop(tp: Type): Boolean =
                ctx.handleRecursive("check derivation from", cls):
                    match tp:
                    case (tp: TypeRef):
                        sym = tp.symbol
                        if (sym.isClass): sym.derivesFrom(cls, defaultIfUnknown) else: loop(tp.superType)
                    case (tp: AppliedType): tp.superType.derivesFrom(cls)
                    case (tp: MatchType): tp.bound.derivesFrom(cls) or tp.reduced.derivesFrom(cls)
                    case (tp: TypeProxy): loop(tp.underlying)
                    case (tp: AndType): loop(tp.tp1) or loop(tp.tp2)
                    case (tp: OrType):
                        # If the type is `T | Null` or `T | Nothing`, the class is != Nothing,
                        # and `T` derivesFrom the class, then the OrType derivesFrom the class.
                        # Otherwise, we need to check both sides derivesFrom the class.
                        if isLowerBottomType(tp.tp1): loop(tp.tp2)
                        else if isLowerBottomType(tp.tp2): loop(tp.tp1)
                        else: loop(tp.tp1) and loop(tp.tp2)
                    case (tp: JavaArrayType): cls == defn.ObjectClass
                    case _: False

            loop(self)

        open def isConversionInstance(using Context): Boolean =
            derivesFrom(defn.ConversionClass) or derivesFrom(defn.ImplicitConversionClass)

        open def isFromJavaObject(using Context): Boolean =
            isRef(defn.ObjectClass) and (typeSymbol `eq` defn.FromJavaObjectSymbol)

        open def containsFromJavaObject(using Context): Boolean =
            match self:
            case FlexibleType(hi): hi.containsFromJavaObject
            case (tp: OrType): tp.tp1.containsFromJavaObject or tp.tp2.containsFromJavaObject
            case (tp: AndType): tp.tp1.containsFromJavaObject and tp.tp2.containsFromJavaObject
            case _: isFromJavaObject

        open def isArgPrefixOf(symd: SymDenotation)(using Context): Boolean =  # Early exit if possible because the next check would force SymbolLoaders
            """ True iff `symd` is a denotation of a class type parameter and the reference
                `<pre> . <symd>` is an actual argument reference, i.e. `pre` is not the
                ThisType of `symd`'s owner, or a reference to `symd`'s owner.'
            """
            symd.exists and not symd.owner.`is`(Package) and symd.isAllOf(ClassTypeParam) and:
                match self:
                case (tp: ThisType): tp.cls `ne` symd.owner
                case (tp: TypeRef): tp.symbol `ne` symd.owner
                case _: True

        open def isSingleton(using Context): Boolean = dealias.isInstanceOf[SingletonType]
        """ Is this type a (possibly aliased) singleton type?"""

        open def isEffectivelySingleton(using Context): Boolean =
            """ Is this type a (possibly aliased) singleton type or a type proxy
                or an AndType where one operand is effectively a singleton?
            """
            match dealias:
            case (tp: SingletonType): True
            case (tp: TypeProxy): tp.superType.isEffectivelySingleton
            case AndType(tpL, tpR): tpL.isEffectivelySingleton or tpR.isEffectivelySingleton
            case _: False

        open def isSingletonBounded(frozen: Boolean)(using Context): Boolean =
            """ Is this upper-bounded by a (possibly aliased) singleton type?
                Overridden in TypeVar
            """
            match self.dealias.normalized:
            case (tp: SingletonType): tp.isStable
            case (tp: TypeParamRef): ctx.typerState.constraint.bounds(tp).hi.isSingletonBounded(frozen)
            case (tp: TypeRef):
                tp.name == tpnme.Singleton and tp.symbol == defn.SingletonClass
                or tp.superType.isSingletonBounded(frozen)
            case (tp: TypeVar) if not tp.isInstantiated:
                if frozen: tp `frozen_<:<` defn.SingletonType else: tp <:< defn.SingletonType
            case (tp: HKTypeLambda): False
            case (tp: TypeProxy): tp.superType.isSingletonBounded(frozen)
            case (tp: AndType): tp.tp1.isSingletonBounded(frozen) or tp.tp2.isSingletonBounded(frozen)
            case _: False

        open def hasAnyKind(using Context): Boolean =
            """ Is this type of kind `AnyKind`?"""
            @tailrec def loop(tp: Type): Boolean =
                match tp:
                case (tp: TypeRef):
                    sym = tp.symbol
                    if (sym.isClass): sym == defn.AnyKindClass else: loop(tp.translucentSuperType)
                case (tp: TypeProxy): loop(tp.underlying)  # underlying OK here since an AnyKinded type cannot be a type argument of another type
                case _: False

            loop(self)

        def isNotNull(using Context): Boolean =
            """ Is this type guaranteed not to have `null` as a value?"""
            match self:
            case (tp: ConstantType): tp.value.value != None
            case FlexibleType(_): False
            case (tp: ThisType): True
            case (tp: SuperType): True
            case (tp: ClassInfo): not tp.cls.isNullableClass and not tp.isNothingType
            case (tp: AppliedType): tp.superType.isNotNull
            case (tp: TypeBounds): tp.hi.isNotNull
            case (tp: TypeProxy): tp.underlying.isNotNull
            case AndType(tp1, tp2): tp1.isNotNull or tp2.isNotNull
            case OrType(tp1, tp2): tp1.isNotNull and tp2.isNotNull
            case _: False

        open def admitsNull(using Context): Boolean =
            """ Is `null` a value of this type?"""
            isNullType or isAny or:
                match self:
                case OrType(l, r): r.admitsNull or l.admitsNull
                case AndType(l, r): r.admitsNull and l.admitsNull
                case TypeBounds(lo, hi): lo.admitsNull
                case FlexibleType(_): True
                case (tp: TypeProxy): tp.underlying.admitsNull
                case _: False

        def isError(using Context): Boolean = stripTypeVar.isInstanceOf[ErrorType]
        """ Is this type produced as a repair for an error?"""

        open def isErroneous(using Context): Boolean =
            """ Is some part of the widened version of this type produced as a repair for an error?"""
            try: widen.existsPart(_.isError, forceLazy = False)
            except TypeError as ex: True

        open def unusableForInference(using Context): Boolean =
            """ Is this type unusable for implicit search or overloading resolution
                since it has embedded errors that can match anything? This is weaker and more
                ad-hoc than isErroneous. The main differences are that we always consider aliases
                (since these are relevant for inference or resolution) but never consider prefixes
                (since these often do not constrain the search space anyway).
            """
            ctx.handleRecursive("unusableForInference", self):
                match widenDealias:
                case AppliedType(tycon, args): tycon.unusableForInference or args.exists(_.unusableForInference)
                case RefinedType(parent, _, rinfo): parent.unusableForInference or rinfo.unusableForInference
                case TypeBounds(lo, hi): lo.unusableForInference or hi.unusableForInference
                case (tp: AndOrType): tp.tp1.unusableForInference or tp.tp2.unusableForInference
                case (tp: LambdaType):
                    tp.resultType.unusableForInference or tp.paramInfos.exists(_.unusableForInference)
                case WildcardType(optBounds): optBounds.unusableForInference
                case CapturingType(parent, refs):
                    parent.unusableForInference or refs.elems.exists(_.coreType.unusableForInference)
                case (_: ErrorType): True
                case _: False

        @tailrec def hasAnnotation(cls: ClassSymbol)(using Context): Boolean =
            """ Does the type carry an annotation that is an instance of `cls`?"""
            match stripTypeVar:
            case AnnotatedType(tp, annot): annot.matches(cls) or tp.hasAnnotation(cls)
            case _: False

        @tailrec def getAnnotation(cls: ClassSymbol)(using Context): Option[Annotation] =
            """ Returns the annotation that is an instance of `cls` carried by the type."""
            match stripTypeVar:
            case AnnotatedType(tp, annot): if annot.matches(cls): Some(annot) else: tp.getAnnotation(cls)
            case _: `None`

        open def derivesAnnotWith(p: Annotation => Boolean)(using Context): Boolean =
            """ Does this type have a supertype with an annotation satisfying given predicate `p`?"""
            match self:
            case (tp: AnnotatedType): p(tp.annot) or tp.parent.derivesAnnotWith(p)
            case (tp: TypeProxy): tp.superType.derivesAnnotWith(p)
            case AndType(l, r): l.derivesAnnotWith(p) or r.derivesAnnotWith(p)
            case OrType(l, r): l.derivesAnnotWith(p) and r.derivesAnnotWith(p)
            case _: False

        open def occursIn(that: Type)(using Context): Boolean =
            """ Does this type occur as a part of type `that`?"""
            that.existsPart(self == _)

        def isGround(using Context): Boolean =
            """ Does this type not refer to TypeParamRefs or uninstantiated TypeVars?"""
            (new isGroundAccumulator).apply(True, self)

        open def isRepeatedParam(using Context): Boolean =
            """ Is this a type of a repeated parameter?"""
            match self:
            case FlexibleType(hi): hi.isRepeatedParam
            case _: typeSymbol `eq` defn.RepeatedParamClass

        open def isInto(using Context): Boolean =
            """ Is this type of the form `compiletime.into[T]`, which means it can be the
                target of an implicit converson without requiring a language import?
            """
            match self:
            case AppliedType(tycon: TypeRef, arg :: Nil): defn.isInto(tycon.symbol)
            case _: False

        open def isContextBoundCompanion(using Context): Boolean =
            """ Is this type of the form `<context-bound-companion>[Ref1] & ... & <context-bound-companion>[RefN]`?
                Where the intersection may be introduced by `NamerOps.addContextBoundCompanionFor`
                or by inheriting multiple context bound companions for the same name.
            """
            match self.widen:
            case AndType(tp1, tp2): tp1.isContextBoundCompanion.ensuring(_ == tp2.isContextBoundCompanion)
            case tp: tp.typeSymbol == defn.CBCompanion

        open def isConversionTargetType(using Context): Boolean =
            """ Is this type a legal target type for an implicit conversion, so that
                no `implicitConversions` language import is necessary?
            """
            dealias(KeepOpaques).matchWith:
                case (tp: TypeRef): (tp.symbol.isClass or tp.symbol.isOpaqueAlias) and tp.symbol.`is`(Into)
                case AppliedType(tycon, _) as tp: tp.isInto or tycon.isConversionTargetType
                case (tp: AndOrType): tp.tp1.isConversionTargetType and tp.tp2.isConversionTargetType
                case (tp: TypeVar): False
                case (tp: MatchType):
                    tp1 = tp.reduced
                    (tp1 `ne` tp) and tp1.isConversionTargetType
                case (tp: RefinedType): tp.parent.isConversionTargetType
                case _: False

        open def isVarArgsMethod(using Context): Boolean =
            """ Is this the type of a method that has a repeated parameter type as
                last parameter type?
            """
            match stripPoly:
            case (mt: MethodType): mt.paramInfos.nonEmpty and mt.paramInfos.last.isRepeatedParam
            case _: False

        open def isMethodWithByNameArgs(using Context): Boolean =
            """ Is this the type of a method that has a by-name parameters?"""
            match stripPoly:
            case (mt: MethodType): mt.paramInfos.exists(_.isInstanceOf[ExprType])
            case _: False

        open def isNullaryMethod(using Context): Boolean =
            """ Is this the type of a method with a leading empty parameter list?"""
            match stripPoly:
            case MethodType(Nil): True
            case _: False

        def isTypeAlias: Boolean = self.isInstanceOf[TypeAlias]
        """ Is this an alias TypeBounds?"""

        open def isImplicitMethod: Boolean = False
        """ Is this a Method or PolyType which has implicit or contextual parameters?"""

        open def isContextualMethod: Boolean = False
        """ Is this a Method or PolyType which has contextual parameters as first value parameter list?"""

        open def hasErasedParams(using Context): Boolean = False
        """ Is this a MethodType for which the parameters will not be used?"""

        open def isMatch(using Context): Boolean =
            """ Is this a match type or a higher-kinded abstraction of one?"""
            match stripped:
            case (tp: MatchType): True
            case (tp: HKTypeLambda): tp.resType.isMatch
            case _: False

        open def isMatchAlias(using Context): Boolean = underlyingNormalizable.isMatch
        """ Does this application expand to a match type?"""

        open def isDeclaredVarianceLambda: Boolean = False
        """ Is this a higher-kinded type lambda with given parameter variances?
            These lambdas are used as the RHS of higher-kinded abstract types or
            type aliases. The variance info is strictly needed only for abstract types.
            For type aliases we allow the user to write the variance, and we use it
            to check that the structural variance of the type lambda is compatible
            with the declared variance, and that the declared variance is compatible
            with any abstract types that are overridden.

            But it's important to note that the variance of a type parameter in
            a type lambda is strictly determined by how it occurs in the body of
            the lambda. Declared variances have no influence here. For instance
            the following two lambdas are variant, even though no parameter variance
            is indicated:

                [X] =>> List[X]      // covariant
                [X] =>> X => Unit    // contravariant

            Why store declared variances in lambdas at all? It's because type symbols are just
            normal symbols, and there is no field in a Symbol that keeps a list of variances.
            Generally we have the design that we store all info that applies to some symbols
            but not others in the symbol's types.
        """

        def containsWildcardTypes(using Context) =
            """ Does this type contain wildcard types?"""
            existsPart(_.isInstanceOf[WildcardType], StopAt.Static, forceLazy = False)

        # ----- Higher-order combinators -----------------------------------

        def existsPart(p: Type => Boolean, stopAt: StopAt = StopAt.`None`, forceLazy: Boolean = True)(using Context): Boolean =
            """ Returns true if there is a part of this type that satisfies predicate `p`."""
            new ExistsAccumulator(p, stopAt, forceLazy).apply(False, self)

        def forallParts(p: Type => Boolean)(using Context): Boolean =
            """ Returns true if all parts of this type satisfy predicate `p`."""
            not existsPart(not p(_))

        def foreachPart(p: Type => Unit, stopAt: StopAt = StopAt.`None`)(using Context): Unit =
            """ Performs operation on all parts of this type"""
            new ForeachAccumulator(p, stopAt).apply((), self)

        open def namedPartsWith(p: NamedType => Boolean)(using Context): List[NamedType] =
            """ The parts of this type which are type or term refs and which
                satisfy predicate `p`.

                @param p                   The predicate to satisfy
            """
            new NamedPartsAccumulator(p).apply(Nil, self)

        open def mapReduceAnd[T](f: Type => T)(g: (T, T) => T)(using Context): T =
            """ Map function `f` over elements of an AndType, rebuilding with function `g`"""
            match stripTypeVar:
            case AndType(tp1, tp2): g(tp1.mapReduceAnd(f)(g), tp2.mapReduceAnd(f)(g))
            case _: f(self)

        def mapReduceOr[T](f: Type => T)(g: (T, T) => T)(using Context): T =
            """ Map function `f` over elements of an OrType, rebuilding with function `g`"""
            match stripTypeVar:
            case OrType(tp1, tp2): g(tp1.mapReduceOr(f)(g), tp2.mapReduceOr(f)(g))
            case _: f(self)

        # ----- Associated symbols ----------------------------------------------

        @tailrec def typeSymbol(using Context): Symbol =
            """ The type symbol associated with the type"""
            match self:
            case (tp: TypeRef): tp.symbol
            case (tp: TypeProxy): tp.underlying.typeSymbol
            case (tp: ClassInfo): tp.cls
            case (_: JavaArrayType): defn.ArrayClass
            case _: NoSymbol

        def classSymbol(using Context): ClassSymbol | {NoSymbol} =
            """ The least class or trait of which this type is a subtype or parameterized
                instance, or NoSymbol if none exists (either because this type is not a
                value type, or because superclasses are ambiguous).
            """
            match self:
            case (tp: TypeRef):
                match tp.symbol:
                case (classSym: ClassSymbol): classSym
                case _: tp.superType.classSymbol
            case (tp: TypeProxy): tp.superType.classSymbol
            case (tp: ClassInfo): tp.cls
            case AndType(l, r):
                lsym = l.classSymbol
                rsym = r.classSymbol
                if lsym.isSubClass(rsym): lsym
                else if rsym.isSubClass(lsym): rsym
                else: NoSymbol
            case (tp: OrType):
                if tp.tp1.hasClassSymbol(defn.NothingClass): tp.tp2.classSymbol
                else if tp.tp2.hasClassSymbol(defn.NothingClass): tp.tp1.classSymbol
                else:
                    def tp1Null = tp.tp1.hasClassSymbol(defn.NullClass)
                    def tp2Null = tp.tp2.hasClassSymbol(defn.NullClass)
                    if ctx.erasedTypes and (tp1Null or tp2Null):
                        otherSide = if tp1Null: tp.tp2.classSymbol else: tp.tp1.classSymbol
                        if otherSide.isValueClass: defn.AnyClass else: otherSide
                    else: tp.join.classSymbol
            case (_: JavaArrayType): defn.ArrayClass
            case _: NoSymbol

        def parentSymbols(include: Symbol => Boolean)(using Context): List[Symbol] =
            """ The least (wrt <:<) set of symbols satisfying the `include` predicate of which this type is a subtype"""
            match self:
            case (tp: TypeRef):
                sym = tp.symbol
                if (include(sym)): sym :: Nil else: tp.superType.parentSymbols(include)
            case (tp: TypeProxy): tp.superType.parentSymbols(include)
            case (tp: ClassInfo): tp.cls :: Nil
            case AndType(l, r): l.parentSymbols(include).setUnion(r.parentSymbols(include))
            case OrType(l, r): l.parentSymbols(include) `intersect` r.parentSymbols(include)  # TODO does not conform to spec
            case _: Nil

        def classSymbols(using Context): List[ClassSymbol] =
            """ The least (wrt <:<) set of class symbols of which this type is a subtype"""
            parentSymbols(_.isClass).asInstanceOf

        def hasClassSymbol(cls: Symbol)(using Context): Boolean =
            """ Same as `this.classSymbols.contains(cls)` but more efficient"""
            match self:
            case (tp: TypeRef):
                sym = tp.symbol
                sym == cls or not sym.isClass and tp.superType.hasClassSymbol(cls)
            case (tp: TypeProxy): tp.superType.hasClassSymbol(cls)
            case (tp: ClassInfo): tp.cls == cls
            case AndType(l, r): l.hasClassSymbol(cls) or r.hasClassSymbol(cls)
            case OrType(l, r): l.hasClassSymbol(cls) and r.hasClassSymbol(cls)
            case _: False

        open def isMatchableBound(using Context): Boolean =
            """ Same as hasClassSmbol(MatchableClass), except that we also follow the constraint
                bounds of type variables in the constraint.
            """
            match dealias:
            case (tp: TypeRef):
                sym = tp.symbol
                sym == defn.MatchableClass or not sym.isClass and tp.superType.isMatchableBound
            case (tp: TypeParamRef):
                match ctx.typerState.constraint.entry(tp):
                case (bounds: TypeBounds): bounds.hi.isMatchableBound
                case _: False
            case (tp: TypeProxy): tp.superType.isMatchableBound
            case (tp: AndType): tp.tp1.isMatchableBound or tp.tp2.isMatchableBound
            case (tp: OrType): tp.tp1.isMatchableBound and tp.tp2.isMatchableBound
            case _: False

        @tailrec def termSymbol(using Context): Symbol =
            """ The term symbol associated with the type"""
            match self:
            case (tp: TermRef): tp.symbol
            case (tp: TypeProxy): tp.underlying.termSymbol
            case _: NoSymbol

        open def baseClasses(using Context): List[ClassSymbol] =
            """ The base classes of this type as determined by ClassDenotation
                in linearization order, with the class itself as first element.
                Inherited by all type proxies. Overridden for And and Or types.
                `Nil` for all other types.
            """
            record("baseClasses")
            ctx.handleRecursive("base classes of", self):
                match self:
                case (tp: TypeProxy): tp.superType.baseClasses
                case (tp: ClassInfo): tp.cls.classDenot.baseClasses
                case (tp: WildcardType): tp.effectiveBounds.hi.baseClasses
                case _: Nil

        # ----- Member access -------------------------------------------------

        @tailrec def decls(using Context): Scope =
            """ The scope of all declarations of this type.
                Defined by ClassInfo, inherited by type proxies.
                Empty scope for all other types.
            """
            match self:
            case (tp: ClassInfo): tp.decls
            case (tp: TypeProxy): tp.superType.decls
            case _: EmptyScope

        def decl(name: Name)(using Context): Denotation =
            """ A denotation containing the declaration(s) in this type with the given name.
                The result is either a SymDenotation or a MultiDenotation of SymDenotations.
                The info(s) are the original symbol infos, no translation takes place.
            """
            record("decl")
            findDecl(name, EmptyFlags)

        def nonPrivateDecl(name: Name)(using Context): Denotation =
            """ A denotation containing the non-private declaration(s) in this type with the given name"""
            findDecl(name, Private)

        @tailrec def findDecl(name: Name, excluded: FlagSet)(using Context): Denotation =
            """ A denotation containing the declaration(s) in this type with the given
                name, as seen from prefix type `pre`. Declarations that have a flag
                in `excluded` are omitted.
            """
            match self:
            case (tp: ClassInfo):
                tp.decls.denotsNamed(name).filterWithFlags(EmptyFlags, excluded).toDenot(NoPrefix)
            case (tp: TypeProxy): tp.superType.findDecl(name, excluded)
            case (err: ErrorType): newErrorSymbol(classSymbol.orElse(defn.RootClass), name, err.msg)
            case _: NoDenotation

        def member(name: Name)(using Context): Denotation =
            """ The member of this type with the given name"""
            record("member")
            memberBasedOnFlags(name, required = EmptyFlags, excluded = EmptyFlags)

        def nonPrivateMember(name: Name)(using Context): Denotation =
            """ The non-private member of this type with the given name."""
            record("nonPrivateMember")
            memberBasedOnFlags(name, required = EmptyFlags, excluded = Flags.Private)

        def memberBasedOnFlags(name: Name, required: FlagSet = EmptyFlags, excluded: FlagSet = EmptyFlags)(using Context): Denotation =
            """ The member with given `name` and required and/or excluded flags"""
            # We need a valid prefix for `asSeenFrom`
            pre =
                match self:
                case (tp: ClassInfo): tp.appliedRef
                case _: widenIfUnstable

            findMember(name, pre, required, excluded)

        open def implicitMembersNamed(name: Name)(using Context): List[SingleDenotation] =
            """ The implicit members with given name. If there are none and the denotation
                contains private members, also look for shadowed non-private implicits.
            """
            d = member(name)
            alts = d.altsWith(_.isOneOf(GivenOrImplicitVal))
            if alts.isEmpty and d.hasAltWith(_.symbol.`is`(Private)):
                nonPrivateMember(name).altsWith(_.isOneOf(GivenOrImplicitVal))
            else: alts

        def findMember(name: Name, pre: Type, required: FlagSet = EmptyFlags, excluded: FlagSet = EmptyFlags)(using Context): Denotation =
            """ Find member of this type with given `name`, all `required`
                flags and no `excluded` flag and produce a denotation that contains
                the type of the member as seen from given prefix `pre`.
            """
            @tailrec def go(tp: Type): Denotation =
                match tp:
                case (tp: TermRef):
                    go:
                        match tp.underlying:
                        case (mt: MethodType) if mt.paramInfos.isEmpty and tp.symbol.`is`(StableRealizable): mt.resultType
                        case tp1: tp1
                case (tp: TypeRef):
                    match tp.denot:
                    case (d: ClassDenotation): d.findMember(name, pre, required, excluded)
                    case d: go(d.info)
                case (tp: AppliedType):
                    match tp.tycon:
                    case (tc: TypeRef):
                        if (tc.symbol.isClass): go(tc)
                        else:
                            normed = tp.tryNormalize
                            go(if (normed.exists): normed else: tp.superType)
                    case (tc: HKTypeLambda): goApplied(tp, tc)
                    case _: go(tp.superType)
                case (tp: ThisType): #[ ??? inline ]# goThis(tp)
                case (tp: RefinedType): if (name `eq` tp.refinedName): goRefined(tp) else: go(tp.parent)
                case (tp: RecType): goRec(tp)
                case (tp: TypeParamRef): goParam(tp)
                case (tp: SuperType): goSuper(tp)
                case (tp: MatchType):
                    normed = tp.tryNormalize
                    go(if (normed.exists): normed else: tp.underlying)
                case (tp: TypeProxy): go(tp.underlying)
                case (tp: ClassInfo): tp.cls.findMember(name, pre, required, excluded)
                case AndType(l, r): goAnd(l, r)
                case (tp: OrType): goOr(tp)
                case (tp: JavaArrayType): defn.ObjectType.findMember(name, pre, required, excluded)
                case (tp: WildcardType): go(tp.bounds)
                case (err: ErrorType): newErrorSymbol(pre.classSymbol.orElse(defn.RootClass), name, err.msg)
                case _: NoDenotation

            def goRec(tp: RecType) =
                # this can be called while we're initializing `tp.parent`, at which point it's null
                if ((tp.parent: Type | Null) == None): NoDenotation
                else if (tp `eq` pre): go(tp.parent)
                else:
                    #println(s"find member $pre . $name in $tp")

                    # We have to be careful because we might open the same (wrt eq) recursive type
                    # twice during findMember with two different prefixes, which risks picking the wrong prefix
                    # in the `substRecThis(rt, pre)` call below. To avoid this problem we do a defensive copy
                    # of the recursive type if the new prefix `pre` is neq the prefix with which the
                    # type was previously opened.

                    openedPre = tp.openedWithPrefix

                    rt =
                        if openedPre.exists and (openedPre `ne` pre): #[ defensive copy ]# RecType(rt => tp.parent.substRecThis(tp, rt.recThis))
                        else: tp

                    rt.openedWithPrefix := pre
                    try: go(rt.parent).mapInfo(_.substRecThis(rt, pre))
                    finally: rt.openedWithPrefix := NoType
            end goRec

            def goRefined(tp: RefinedType) =
                pdenot = go(tp.parent)
                pinfo = pdenot.info
                rinfo = tp.refinedInfo
                if (name.isTypeName and not pinfo.isInstanceOf[ClassInfo]):  # simplified case that runs more efficiently
                    jointInfo =
                        if rinfo.isInstanceOf[TypeAlias] and not ctx.mode.`is`(Mode.CheckBoundsOrSelfType):
                            # In normal situations, the only way to "improve" on rinfo is to return an empty type bounds
                            # So, we do not lose anything essential in "widening" to rinfo.
                            # We need to compute the precise info only when checking for empty bounds
                            # which is communicated by the CheckBoundsOrSelfType mode.
                            rinfo
                        else if ctx.base.pendingMemberSearches.contains(name): pinfo `safe_&` rinfo
                        else: pinfo `recoverable_&` rinfo

                    pdenot.asSingleDenotation.derivedSingleDenotation(pdenot.symbol, jointInfo)
                else if tp.isPrecise: pdenot.asSingleDenotation.derivedSingleDenotation(pdenot.symbol, rinfo)
                else:
                    isRefinedMethod = rinfo.isInstanceOf[MethodOrPoly]

                    # We have to do a collapseFresh here since `pdenot` will see the class
                    # view and a fresh in the class will not be able to subsume a
                    # refinement from outside since level checking would fail.
                    joint =
                        CCState.withCollapsedLocalCaps:
                            pdenot.meet(
                                new JointRefDenotation(NoSymbol, rinfo, Period.allInRun(ctx.runId), pre, isRefinedMethod),
                                pre,
                                safeIntersection = ctx.base.pendingMemberSearches.contains(name)
                            )

                    match joint:
                    case (joint: SingleDenotation) if isRefinedMethod and (rinfo <:< joint.info or name == nme.apply and defn.isFunctionType(tp.parent)):
                        # use `rinfo` to keep the right parameter names for named args. See i8516.scala.
                        joint.derivedSingleDenotation(joint.symbol, rinfo, pre, isRefinedMethod)
                    case _: joint

            def goApplied(tp: AppliedType, tycon: HKTypeLambda) =
                go(tycon.resType).mapInfo: info =>
                    tycon.derivedLambdaAbstraction(tycon.paramNames, tycon.paramInfos, info).appliedTo(tp.args)

            def goThis(tp: ThisType) =
                underlying = tp.underlying
                d = go(underlying)
                if d.exists:
                    if underlying.isInstanceOf[AndType]:
                        # The underlying type of `this` is specified in a self type clause.
                        # In this case we need to exclude all private members from `d` which are
                        # not defined in the class of the `this` type. We could do this test
                        # always, but the restriction to test only if `underlying` is an AndType
                        # is made to save execution time in the common case. See i9844.scala for test cases.
                        def qualifies(sd: SingleDenotation) = not sd.symbol.`is`(Private) or sd.symbol.owner == tp.cls
                        d.matchWith:
                            case (d: SingleDenotation): if qualifies(d): d else: NoDenotation
                            case d: d.filterWithPredicate(qualifies)
                        .orElse(findMember(name, pre, required, excluded | Private))
                        # Only inaccessible private symbols were found. But there could still be
                        # shadowed non-private symbols, so as a fallback search for those.
                        # Test case is i18361.scala.
                    else: d
                else:
                    # There is a special case to handle:
                    #   trait Super { this: Sub => private class Inner {} println(this.Inner) }
                    #   class Sub extends Super
                    # When resolving Super.this.Inner, the normal logic goes to the self type and
                    # looks for Inner from there. But this fails because Inner is private.
                    # We fix the problem by having the following fallback case, which links up the
                    # member in Super instead of Sub.
                    # As an example of this in the wild, see
                    # loadClassWithPrivateInnerAndSubSelf in ShowClassTests
                    go(tp.cls.typeRef).orElse(d)

            def goParam(tp: TypeParamRef) =
                next = tp.underlying
                match ctx.typerState.constraint.entry(tp):
                case (bounds: TypeBounds) if bounds `ne` next: go(bounds.hi)
                case _: go(next)

            def goSuper(tp: SuperType) =
                match go(tp.underlying):
                case (d: JointRefDenotation):
                    typr.println(i"redirecting super.{name} from {tp} to {d.symbol.showLocated}")
                    new UniqueRefDenotation(d.symbol, tp.memberInfo(d.symbol), currentStablePeriod, pre)
                case d: d

            def goAnd(l: Type, r: Type) =
                go(l).meet(go(r), pre, safeIntersection = ctx.base.pendingMemberSearches.contains(name))

            def goOr(tp: OrType) =
                inline def searchAfterJoin =
                    # we need to keep the invariant that `pre <: tp`. Branch `union-types-narrow-prefix`
                    # achieved that by narrowing `pre` to each alternative, but it led to merge errors in
                    # lots of places. The present strategy is instead of widen `tp` using `join` to be a
                    # supertype of `pre`.
                    go(tp.join)

                if Nullables.unsafeNullsEnabled:
                    match tp:
                    case OrNull(tp1) if tp1 <:< defn.ObjectType:
                        # Selecting `name` from a type `T | Null` is like selecting `name` from `T`, if
                        # unsafeNulls is enabled and T is a subtype of AnyRef.
                        # This can throw at runtime, but we trade soundness for usability.
                        tp1.findMember(name, pre.stripNull(), required, excluded)
                    case _: searchAfterJoin
                else: searchAfterJoin

            recCount = ctx.base.findMemberCount
            if (recCount >= Config.LogPendingFindMemberThreshold):
                ctx.base.pendingMemberSearches := name :: ctx.base.pendingMemberSearches
            ctx.base.findMemberCount := recCount + 1

            def showPrefixSafely(pre: Type)(using Context): String =
                match pre.stripTypeVar:
                case (pre: TermRef): i"{pre.symbol.name}."
                case (pre: TypeRef): i"{pre.symbol.name}#"
                case (pre: TypeProxy): showPrefixSafely(pre.superType)
                case _: if (pre.typeSymbol.exists): i"{pre.typeSymbol.name}#" else: "."

            try: ctx.handleRecursive("find-member", () => i"{showPrefixSafely(pre)}{name}")(go(self))
            except Throwable as _ex_ :
                match _ex_ :
                case NonFatal(t):
                    core.println(s"findMember exception for {self} member {name}, pre = {pre}, recCount = {recCount}")
                    raise t
                case _: raise
            finally:
                if (recCount >= Config.LogPendingFindMemberThreshold):
                    ctx.base.pendingMemberSearches := ctx.base.pendingMemberSearches.tail
                ctx.base.findMemberCount := recCount

        def memberNames(keepOnly: NameFilter, pre: Type = self)(using Context): Set[Name] =
            """ The set of names of members of this type that pass the given name filter
                when seen as members of `pre`. More precisely, these are all
                of members `name` such that `keepOnly(pre, name)` is `true`.
                @note: OK to use a Set[Name] here because Name hashcodes are replayable,
                       hence the Set will always give the same names in the same order.
            """
            match self:
            case (tp: ClassInfo):
                names = tp.cls.classDenot.memberNames(keepOnly)
                if keepOnly.isStable: names else: names.filter(keepOnly(pre, _))
            case (tp: RefinedType):
                ns = tp.parent.memberNames(keepOnly, pre)
                if (keepOnly(pre, tp.refinedName)): ns + tp.refinedName else: ns
            case (tp: TypeProxy): tp.superType.memberNames(keepOnly, pre)
            case (tp: AndType): tp.tp1.memberNames(keepOnly, pre) | tp.tp2.memberNames(keepOnly, pre)
            case (tp: OrType): tp.tp1.memberNames(keepOnly, pre) & tp.tp2.memberNames(keepOnly, pre)
            case _: Set.empty

        open def memberDenots(keepOnly: NameFilter, f: (Name, mutable.Buffer[SingleDenotation]) => Unit)(using Context): Seq[SingleDenotation] =
            buf = mutable.ListBuffer.empty[SingleDenotation]
            for name in memberNames(keepOnly): f(name, buf)
            buf.toList

        open def sortedParents(using Context): mutable.LinkedHashSet[Type] =
            """ For use in quotes reflect.
                A bit slower than the usual approach due to the use of LinkedHashSet.
            """
            match self:
            case (tp: ClassInfo):
                mutable.LinkedHashSet(tp) | mutable.LinkedHashSet(*tp.declaredParents.flatMap(_.sortedParents.toList))
            case (tp: RefinedType): tp.parent.sortedParents
            case (tp: TypeProxy): tp.superType.sortedParents
            case (tp: AndType): tp.tp1.sortedParents | tp.tp2.sortedParents
            case (tp: OrType): tp.tp1.sortedParents & tp.tp2.sortedParents
            case _: mutable.LinkedHashSet()

        def abstractTermMembers(using Context): Seq[SingleDenotation] =
            """ The set of abstract term members of this type."""
            record("abstractTermMembers")
            memberDenots(
                abstractTermNameFilter,
                (name, buf) => buf ++= nonPrivateMember(name).altsWith(_.`is`(Deferred))
            )

        def possibleSamMethods(using Context): Seq[SingleDenotation] =
            """Returns the set of methods that are abstract and do not overlap with any of
               [[java.lang.Object]] methods.

               Conceptually, a SAM (functional interface) has exactly one abstract method.
               If an interface declares an abstract method overriding one of the public
               methods of [[java.lang.Object]], that also does not count toward the interface's
               abstract method count.

               @see https://docs.oracle.com/en/java/javase/17/docs/api/java.base/java/lang/FunctionalInterface.html

               @return the set of methods that are abstract and do not match any of [[java.lang.Object]]
            """
            record("possibleSamMethods")
            atPhaseNoLater(erasurePhase):
                abstractTermMembers.toList.filterConserve: m =>
                    not m.symbol.matchingMember(defn.ObjectType).exists and not m.symbol.isSuperAccessor
                    and not m.symbol.isInlineMethod
            .map(_.current)

        def abstractTypeMembers(using Context): Seq[SingleDenotation] =
            """ The set of abstract type members of this type."""
            record("abstractTypeMembers")
            memberDenots(
                abstractTypeNameFilter,
                (name, buf) => buf += nonPrivateMember(name).asSingleDenotation
            )

        def nonClassTypeMembers(using Context): Seq[SingleDenotation] =
            """ The set of abstract type members of this type."""
            record("nonClassTypeMembers")
            memberDenots(nonClassTypeNameFilter, (name, buf) => buf += member(name).asSingleDenotation)

        def typeAliasMembers(using Context): Seq[SingleDenotation] =
            """ The set of type alias members of this type"""
            record("typeAliasMembers")
            memberDenots(typeAliasNameFilter, (name, buf) => buf += member(name).asSingleDenotation)

        def typeMembers(using Context): Seq[SingleDenotation] =
            """ The set of type members of this type"""
            record("typeMembers")
            memberDenots(typeNameFilter, (name, buf) => buf += member(name).asSingleDenotation)

        def implicitMembers(using Context): List[TermRef] =
            """ The set of implicit term members of this type"""
            record("implicitMembers")
            memberDenots(implicitFilter, (name, buf) => buf ++= implicitMembersNamed(name)).toList.map: d =>
                TermRef(self, d.symbol.asTerm)

        def memberClasses(using Context): Seq[SingleDenotation] =
            """ The set of member classes of this type"""
            record("memberClasses")
            memberDenots(typeNameFilter, (name, buf) => buf ++= member(name).altsWith(x => x.isClass))

        def fields(using Context): Seq[SingleDenotation] =
            record("fields")
            memberDenots(fieldFilter, (name, buf) => buf ++= member(name).altsWith(x => not x.`is`(Method)))

        def membersBasedOnFlags(required: FlagSet, excluded: FlagSet)(using Context): Seq[SingleDenotation] =
            """ The set of members of this type that have all of `required` flags but none of `excluded` flags set."""
            record("membersBasedOnFlags")
            memberDenots(
                takeAllFilter,
                (name, buf) => buf ++= memberBasedOnFlags(name, required, excluded).alternatives
            )

        def allMembers(using Context): Seq[SingleDenotation] =
            """ All members of this type. Warning: this can be expensive to compute!"""
            record("allMembers")
            memberDenots(takeAllFilter, (name, buf) => buf ++= member(name).alternatives)

        def memberInfo(sym: Symbol)(using Context): Type =
            """ The info of `sym`, seen as a member of this type."""
            sym.info.asSeenFrom(self, sym.owner)

        def asSeenFrom(pre: Type, cls: Symbol)(using Context): Type =
            """ This type seen as if it were the type of a member of prefix type `pre`
                declared in class `cls`.
            """
            record("asSeenFrom")
            if (not cls.membersNeedAsSeenFrom(pre)): self else: TypeOps.asSeenFrom(self, pre, cls)

        # ----- Subtype-related --------------------------------------------

        def <:<(that: Type)(using Context): Boolean =
            """ Is this type a subtype of that type?"""
            record("<:<")
            TypeComparer.topLevelSubType(self, that)

        def frozen_<:<(that: Type)(using Context): Boolean =
            """ Is this type a subtype of that type without adding to the constraint?"""
            record("frozen_<:<")
            TypeComparer.isSubTypeWhenFrozen(self, that)

        def =:=(that: Type)(using Context): Boolean =
            """ Is this type the same as that type?
                This is the case iff `this <:< that` and `that <:< this`.
            """
            record("=:=")
            TypeComparer.isSameType(self, that)

        def frozen_=:=(that: Type)(using Context): Boolean = TypeComparer.isSameTypeWhenFrozen(self, that)

        open def isValueSubType(that: Type)(using Context): Boolean =
            """ Is this type a primitive value type which can be widened to the primitive value type `that`?"""
            match widenDealias:
            case (_self_ : TypeRef) if _self_.symbol.isPrimitiveValueClass:
                match that.widenExpr.dealias:
                case (that: TypeRef) if that.symbol.isPrimitiveValueClass:
                    defn.isValueSubClass(_self_.symbol, that.symbol)
                case _: False
            case _: False

        open def relaxed_<:<(that: Type)(using Context): Boolean =
            (self <:< that) or self.isValueSubType(that)

        def overrides(that: Type, matchLoosely: => Boolean, checkClassInfo: Boolean = True)(using Context): Boolean =
            """ Is this type a legal type for member `sym1` that overrides another
                member `sym2` of type `that`? This is the same as `<:<`, except that
                @param relaxedCheck   if true type `Null` becomes a subtype of non-primitive value types in TypeComparer.
                @param matchLoosely   if true the types `=> T` and `()T` are seen as overriding each other.
                @param checkClassInfo if true we check that ClassInfos are within bounds of abstract types

                @param isSubType      a function used for checking subtype relationships.
            """
            not checkClassInfo and self.isInstanceOf[ClassInfo] or (self.widenExpr `frozen_<:<` that.widenExpr) or matchLoosely and:
                this1 = self.widenNullaryMethod
                that1 = that.widenNullaryMethod
                ((this1 `ne` self) or (that1 `ne` that)) and this1.overrides(that1, False, checkClassInfo)

        open def matches(that: Type)(using Context): Boolean =
            """ Is this type close enough to that type so that members
                with the two types would override each other?
                This means:
                  - Either both types are polytypes with the same number of
                    type parameters and their result types match after renaming
                    corresponding type parameters
                  - Or both types are method types with =:=-equivalent(*) parameter types
                    and matching result types after renaming corresponding parameter types
                    if the method types are dependent.
                  - Or both types are =:=-equivalent
                  - Or phase.erasedTypes is false, and neither type takes
                    term or type parameters.

                (*) when matching with a Java method, we also regard Any and Object as equivalent
                    parameter types.

                Under explicit nulls, this function will always use unsafe-nulls semamtics to
                check the types. This is because we are using a relaxed rule (ignoring `Null` types)
                to check overriding Java methods.
            """
            record("matches")
            withoutMode(Mode.SafeNulls):
                TypeComparer.matchesType(self, that, relaxed = not ctx.phase.erasedTypes)

        open def matchesLoosely(that: Type)(using Context): Boolean =
            """ This is the same as `matches` except that it also matches => T with T and
                vice versa.
            """
            self.matches(that) or:
                thisResult = self.widenExpr
                thatResult = that.widenExpr
                (self `eq` thisResult) != (that `eq` thatResult) and thisResult.matchesLoosely(thatResult)

        def baseType(base: Symbol)(using Context): Type =
            """ The basetype of this type with given class symbol, NoType if `base` is not a class."""
            record("baseType")
            match base.denot:
            case (classd: ClassDenotation): classd.baseTypeOf(self)
            case _: NoType

        open def &(that: Type)(using Context): Type =
            record("&")
            TypeComparer.glb(self, that)

        open def safe_&(that: Type)(using Context): Type =
            """ Safer version of `&`.

                This version does not simplify the bounds of the intersection of
                two TypeBounds. The simplification done by `&` requires subtyping checks
                which may end up calling `&` again, in most cases this should be safe
                but because of F-bounded types, this can result in an infinite loop
                (which will be masked unless `-Yno-deep-subtypes` is enabled).
                pos/i536 demonstrates that the infinite loop can also involve lower bounds.
            """
            match (self, that):
            case (TypeBounds(lo1, hi1), TypeBounds(lo2, hi2)):
                TypeBounds(
                    OrType.makeHk(lo1.stripLazyRef, lo2.stripLazyRef),
                    AndType.makeHk(hi1.stripLazyRef, hi2.stripLazyRef)
                )
            case _: self & that

        # A test case where this happens is tests/pos/i536.scala.
        # The & causes a subtype check which calls baseTypeRef again with the same
        # superclass.
        open def recoverable_&(that: Type)(using Context): Type =
            """ `this & that`, but handle CyclicReferences by falling back to `safe_&`."""
            try: ctx.handleRecursive("construction of & with", that)(self & that)
            except CyclicReference as ex: self `safe_&` that

        open def |(that: Type)(using Context): Type =
            record("|")
            TypeComparer.lub(self, that)

        # ----- Unwrapping types -----------------------------------------------

        open def stripTypeVar(using Context): Type = self
        """ Map a TypeVar to either its instance if it is instantiated, or its origin,
            if not, until the result is no longer a TypeVar. Identity on all other types.
        """

        open def stripAnnots(keep: Annotation => Context ?=> Boolean)(using Context): Type = self
        """ Remove all AnnotatedTypes wrapping this type."""

        def stripAnnots(using Context): Type = stripAnnots(_ => False)

        open def stripped(using Context): Type = self
        """ Strip TypeVars and Annotation and CapturingType wrappers"""

        open def strippedDealias(using Context): Type =
            tp1 = stripped.dealias
            if tp1 `ne` self: tp1.strippedDealias else: self

        open def rewrapAnnots(tp: Type)(using Context): Type =
            match tp.stripTypeVar:
            case AnnotatedType(tp1, annot): AnnotatedType(rewrapAnnots(tp1), annot)
            case _: self

        open def stripPoly(using Context): Type =
            """ Strip PolyType prefixes"""
            match self:
            case (tp: PolyType): tp.resType.stripPoly
            case _: self

        open def stripLazyRef(using Context): Type =
            """ Strip LazyRef wrappers"""
            match self:
            case (lzy: LazyRef): lzy.ref.stripLazyRef
            case _: self

        def widen(using Context): Type =
            """ Widen from singleton type to its underlying non-singleton
                base type by applying one or more `underlying` dereferences,
                Also go from => T to T.
                Identity for all other types. Example:

                class Outer { class C ; val x: C }
                def o: Outer
                <o.x.type>.widen = o.C
            """
            match self:
            case (_: TypeRef) | (_: MethodOrPoly): self  # fast path for most frequent cases
            case (tp: TermRef):  # fast path for next most frequent case
                denot = tp.denot
                if denot.isOverloaded: tp else: denot.info.widen
            case (tp: SingletonType): tp.underlying.widen
            case (tp: ExprType): tp.resultType.widen
            case tp:
                tp1 = tp.stripped
                if tp1 `eq` tp: tp
                else:
                    tp2 = tp1.widen
                    if tp2 `ne` tp1: tp2 else: tp

        def widenSingleton(using Context): Type =
            """ Widen from singleton type to its underlying non-singleton
                base type by applying one or more `underlying` dereferences.
            """
            match stripped:
            case (tp: TermRef):
                denot = tp.denot
                if denot.isOverloaded: self else: denot.info.widenSingleton
            case (tp: SingletonType): tp.underlying.widenSingleton
            case _: self

        def widenTermRefExpr(using Context): Type =
            """ Widen from TermRef to its underlying non-termref
                base type, while also skipping Expr types.
            """
            match stripTypeVar:
            case (tp: TermRef):
                denot = tp.denot
                if denot.isOverloaded: self else: denot.info.widenExpr.widenTermRefExpr
            case _: self

        def widenExpr: Type =
            """ Widen from ExprType type to its result type.
                (Note: no stripTypeVar needed because TypeVar's can't refer to ExprTypes.)
            """
            match self:
            case (tp: ExprType): tp.resType
            case _: self

        def widenIfUnstable(using Context): Type =
            """ Widen type if it is unstable (i.e. an ExprType, or TermRef to unstable symbol"""
            match stripTypeVar:
            case (tp: ExprType): tp.resultType.widenIfUnstable
            case (tp: TermRef) if tp.symbol.exists and not tp.symbol.isStableMember:
                tp.underlying.widenIfUnstable
            case _: self

        def widenSkolem(using Context): Type =
            """ If this is a skolem, its underlying type, otherwise the type itself"""
            match self:
            case (tp: SkolemType): tp.underlying
            case _: self

        open def widenUnion(using Context): Type =
            """ Widen this type and if the result contains embedded soft union types, replace
                them by their joins.
                "Embedded" means: inside type lambdas, intersections or recursive types,
                in prefixes of refined types, or in hard union types.
                If an embedded soft union is found, we first try to simplify or eliminate it by
                re-lubbing it while allowing type parameters to be constrained further.
                Any remaining union types are replaced by their joins.

                For instance, if `A` is an unconstrained type variable, then

                  ArrayBuffer[Int] | ArrayBuffer[A]

                is approximated by constraining `A` to be =:= to `Int` and returning `ArrayBuffer[Int]`
                instead of `ArrayBuffer[? >: Int | A <: Int & A]`

                Exception (if `-YexplicitNulls` is set): if this type is a nullable union (i.e. of the form `T | Null`),
                then the top-level union isn't widened. This is needed so that type inference can infer nullable types.
            """
            match widen:
            case (tp: OrType) if ctx.explicitNulls:
                tp1 = tp.stripNull(stripFlexibleTypes = False)
                if tp1 `ne` tp:
                    tp1Widen = tp1.widenUnionWithoutNull
                    if tp1Widen.isRef(defn.AnyClass): tp1Widen else: tp.derivedOrType(tp1Widen, defn.NullType)
                else: tp.widenUnionWithoutNull
            case tp: tp.widenUnionWithoutNull

        open def widenUnionWithoutNull(using Context): Type =
            """ Overridden in OrType"""
            match widen:
            case (tp: AndType): tp.derivedAndType(tp.tp1.widenUnionWithoutNull, tp.tp2.widenUnionWithoutNull)
            case (tp: RefinedType): tp.derivedRefinedType(parent = tp.parent.widenUnion)
            case (tp: RecType): tp.rebind(tp.parent.widenUnion)
            case (tp: HKTypeLambda): tp.derivedLambdaType(resType = tp.resType.widenUnion)
            case FlexibleType(hi) as tp: tp.derivedFlexibleType(hi.widenUnionWithoutNull)
            case tp: tp

        open def widenSingletons(skipSoftUnions: Boolean = False)(using Context): Type =
            """ Widen all top-level singletons reachable by dealiasing and going to the
                operands of intersections and soft unions (only when `skipSoftUnions` is
                `false`). Overridden and cached in [[OrType]].
            """
            match dealias:
            case (tp: SingletonType): tp.widen
            case (tp: OrType):
                tp1w = tp.widenSingletons(skipSoftUnions)
                if (tp1w `eq` tp): self else: tp1w
            case (tp: AndType):
                tp1w = tp.tp1.widenSingletons(skipSoftUnions)
                tp2w = tp.tp2.widenSingletons(skipSoftUnions)
                if ((tp.tp1 `eq` tp1w) and (tp.tp2 `eq` tp2w)): self else: tp1w & tp2w
            case _: self

        open def widenNullaryMethod(using Context): Type =
            """ If this is a nullary method type, its result type"""
            match self:
            case MethodType(Nil) as tp: tp.resType
            case _: self

        open def atoms(using Context): Atoms =
            """ The singleton types that must or may be in this type. @see Atoms.
                Overridden and cached in OrType.
            """
            def normalize(tp: Type): Type =
                match tp:
                case (tp: SingletonType):
                    match tp.underlying.dealias:
                    case (tp1: SingletonType): normalize(tp1)
                    case _:
                        match tp:
                        case (tp: TermRef): tp.derivedSelect(normalize(tp.prefix))
                        case _: tp
                case _: tp

            def single(tp: Type): Atoms =
                if tp.isStable:
                    set = Set.empty + normalize(tp)
                    Atoms.Range(set, set)
                else: Atoms.Unknown

            match dealias.normalized:
            case (tp: SingletonType):
                match tp.underlying.atoms:
                case Atoms.Range(lo, hi) as `as`: if hi.size == 1: `as` else: Atoms.Range(Set.empty, hi)  # if there's just one atom, there's no uncertainty which one it is
                case Atoms.Unknown: single(tp)
            case (tp: ExprType): tp.resType.atoms
            case (tp: OrType): tp.atoms  # `atoms` overridden in OrType
            case (tp: AndType): tp.tp1.atoms & tp.tp2.atoms
            case (tp: TypeRef) if tp.symbol.`is`(ModuleClass):
                # The atom of a module class is the module itself,
                # this corresponds to the special case in TypeComparer
                # which ensures that `X$ <:< X.type` returns true.
                single(tp.symbol.companionModule.termRef.asSeenFrom(tp.prefix, tp.symbol.owner))
            case (tp: TypeProxy):
                match tp.superType.atoms:
                case Atoms.Range(_, hi): Atoms.Range(Set.empty, hi)
                case Atoms.Unknown: Atoms.Unknown
            case _: Atoms.Unknown

        open def dealias(keeps: Keeps)(using Context): Type =
            match self:
            case (tp: TypeRef):
                if tp.symbol.isClass: tp
                else:
                    match tp.info:
                    case TypeAlias(alias) if (keeps & KeepOpaques) == 0 or not tp.symbol.`is`(Opaque):
                        alias.dealias(keeps)
                    case _: tp
            case AppliedType(tycon, _) as app:
                tycon1 = tycon.dealias(keeps)
                if tycon1 `ne` tycon: app.superType.dealias(keeps) else: self
            case (tp: TypeVar):
                tp1 = tp.instanceOpt
                if tp1.exists: tp1.dealias(keeps) else: tp
            case (tp: AnnotatedType):
                parent1 = tp.parent.dealias(keeps)
                if (keeps & KeepAnnots) != 0 or (keeps & KeepRefiningAnnots) != 0 and tp.isRefining:
                    tp.derivedAnnotatedType(parent1, tp.annot)
                else:
                    match tp:
                    case CapturingType(parent, refs) as tp: tp.derivedCapturingType(parent1, refs)
                    case _: parent1
            case (tp: LazyRef): tp.ref.dealias(keeps)
            case _: self

        def dealias(using Context): Type = dealias(KeepNothing)
        """ Follow aliases and dereference LazyRefs, annotated types and instantiated
            TypeVars until type is no longer alias type, annotated type, LazyRef,
            or instantiated type variable.
        """

        def dealiasKeepAnnots(using Context): Type = dealias(KeepAnnots)
        """ Follow aliases and dereference LazyRefs and instantiated TypeVars until type
            is no longer alias type, LazyRef, or instantiated type variable.
            Goes through annotated types and rewraps annotations on the result.
        """

        def dealiasKeepRefiningAnnots(using Context): Type = dealias(KeepRefiningAnnots)
        """ Like `dealiasKeepAnnots`, but keeps only refining annotations"""

        def dealiasKeepOpaques(using Context): Type = dealias(KeepOpaques)
        """ Like dealias, but does not follow aliases if symbol is Opaque. This is
            necessary if we want to look at the info of a symbol containing opaque
            type aliases but pretend "it's from the outside". For instance, consider:

              opaque type IArray[T] = Array[? <: T]
              object IArray:
                def head[T](xs: IArray[T]): T = ???

            If we dealias types in the info of `head`, those types appear with prefix
            IArray.this, where IArray's self type is `IArray { type IArray[T] = Array[? <: T] }`.
            Hence, if we see IArray it will appear as an alias of [T] =>> Array[? <: T].
            But if we want to see the type from the outside of object IArray we need to
            suppress this dealiasing. A test case where this matters is i18909.scala.
            Here, we dealias symbol infos at the start of capture checking in operation `fluidify`.
            We have to be careful not to accidentally reveal opaque aliases when doing so.
        """

        def dealiasKeepAnnotsAndOpaques(using Context): Type =
            """ Like dealiasKeepAnnots, but does not follow opaque aliases. See `dealiasKeepOpaques`
                for why this is sometimes necessary.
            """
            dealias(KeepAnnots | KeepOpaques)

        def deskolemized(using Context): Type =
            """ Approximate this type with a type that does not contain skolem types."""
            deskolemizer =
                new ApproximatingTypeMap:
                    def apply(tp: Type) =
                        #[trace(i"deskolemize($tp) at $variance", show = true)]# match tp:
                        case (tp: SkolemType): range(defn.NothingType, atVariance(1)(apply(tp.info)))
                        case _: mapOver(tp)

            deskolemizer(self)

        def normalized(using Context): Type = tryNormalize.orElse(self)
        """ The result of normalization, or the type itself if none apply."""

        open def tryNormalize(using Context): Type =
            """ If this type has an underlying match type or applied compiletime.ops,
                then the result after applying all toplevel normalizations, otherwise NoType.
            """
            match underlyingNormalizable:
            case (mt: MatchType): mt.reduced.normalized
            case (tp: AppliedType): tp.tryCompiletimeConstantFold
            case _: NoType

        open def underlyingNormalizable(using Context): Type =
            """ Perform successive strippings, and beta-reductions of applied types until
                a match type or applied compiletime.ops is reached, if any, otherwise NoType.
            """
            match stripped.stripLazyRef:
            case (tp: MatchType): tp
            case (tp: AppliedType): tp.underlyingNormalizable
            case _: NoType

        private def widenDealias(keeps: Keeps)(using Context): Type =
            tp1 = widen.dealias(keeps)
            if tp1 `eq` self: self else: tp1.widenDealias(keeps)

        def widenDealias(using Context): Type = widenDealias(KeepNothing)
        """ Perform successive widenings and dealiasings until none can be applied anymore"""

        def widenDealiasKeepAnnots(using Context): Type = widenDealias(KeepAnnots)
        """ Perform successive widenings and dealiasings while rewrapping annotations, until none can be applied anymore"""

        def widenDealiasKeepRefiningAnnots(using Context): Type = widenDealias(KeepRefiningAnnots)
        """ Perform successive widenings and dealiasings while rewrapping refining annotations, until none can be applied anymore"""

        def deconst(using Context): Type =
            """ Widen from constant type to its underlying non-constant
                base type.
            """
            match stripTypeVar:
            case (tp: ConstantType): tp.value.tpe
            case _: self

        def dropFunctionRefinement(using Context): Type =
            """ Dealias, and if result is a dependent function type, drop the `apply` refinement."""
            match dealias:
            case RefinedType(parent, nme.apply, mt) if defn.isNonRefinedFunction(parent): parent
            case tp: tp

        def typeConstructor(using Context): Type =
            """ The type constructor of an applied type, otherwise the type itself"""
            match self:
            case AppliedType(tycon, _): tycon
            case _: self

        open def underlyingClassRef(refinementOK: Boolean)(using Context): Type =
            """ If this is a (possibly aliased, annotated, and/or parameterized) reference to
                a class, the class type ref, otherwise NoType.
                @param  refinementOK   If `true` we also skip refinements.
            """
            match dealias:
            case (tp: TypeRef):
                if (tp.symbol.isClass): tp
                else if (tp.symbol.isAliasType): tp.underlying.underlyingClassRef(refinementOK)
                else: NoType
            case (tp: AppliedType):
                if (tp.tycon.isLambdaSub): NoType else: tp.superType.underlyingClassRef(refinementOK)
            case (tp: AnnotatedType): tp.parent.underlyingClassRef(refinementOK)
            case (tp: RefinedType):
                if (refinementOK): tp.underlying.underlyingClassRef(refinementOK) else: NoType
            case (tp: RecType): tp.underlying.underlyingClassRef(refinementOK)
            case _: NoType

        open def iterate(f: TypeProxy => Type): Iterator[Type] =
            """ The iterator of underlying types staring with `this` and followed by
                repeatedly applying `f` as long as type is a TypeProxy. Useful for diagnostics.
            """
            new Iterator[Type]:
                var current := self[Type]
                var hasNext := True

                def next() =
                    res = current
                    hasNext := current.isInstanceOf[TypeProxy]
                    if hasNext: current := f(current.asInstanceOf[TypeProxy])
                    res

        open def narrow(using Context)(owner: Symbol = defn.RootClass): TermRef =
            """ A prefix-less TermRef to a new skolem symbol that has this type as info."""
            TermRef(NoPrefix, newSkolem(owner, self))

        open def underlyingIfProxy(using Context): Type =
            """ Useful for diagnostics: The underlying type if this type is a type proxy,
                otherwise NoType
            """
            match self:
            case (this1: TypeProxy): this1.underlying
            case _: NoType

        open def repeatedToSingle(using Context): Type =
            """ If this is a repeated type, its element type, otherwise the type itself"""
            match self:
            case ExprType(tp1) as tp: tp.derivedExprType(tp1.repeatedToSingle)
            case _: if (isRepeatedParam): self.argTypesHi.head else: self

        # ----- Normalizing typerefs over refined types ----------------------------

        open def lookupRefined(name: Name)(using Context): Type =
            """ If this normalizes* to a refinement type that has a refinement for `name` (which might be followed
                by other refinements), and the refined info is a type alias, return the alias,
                otherwise return NoType. Used to reduce types of the form

                  P { ... type T = / += / -= U ... } # T

                to just U. Analogously, `P { val x: S} # x` is reduced to `S` if `S`
                is a singleton type.

                Does not perform the reduction if the resulting type would contain
                a reference to the "this" of the current refined type, except if the "this"
                reference can be avoided by following an alias. Example:

                    P { type T = String, type R = P{...}.T } # R  -->  String

                (*) normalizes means: follow instantiated typevars and aliases.
            """
            @tailrec def loop(pre: Type): Type =
                match pre:
                case (pre: RefinedType):
                    match pre.refinedInfo:
                    case (tp: AliasingBounds): if (pre.refinedName `ne` name): loop(pre.parent) else: tp.alias
                    case (tp: SingletonType): if pre.refinedName `ne` name: loop(pre.parent) else: tp
                    case _: loop(pre.parent)
                case (pre: RecType):
                    candidate = pre.parent.lookupRefined(name)
                    if (candidate.exists and not pre.isReferredToBy(candidate)):
                        #println(s"lookupRefined ${this.toString} . $name, pre: $pre ---> $candidate / ${candidate.toString}")
                        candidate
                    else: NoType
                case SkolemType(tp): loop(tp)
                case (pre: TypeRef):
                    match pre.info:
                    case TypeAlias(alias): loop(alias)
                    case _: NoType
                case (pre: (TypeVar | AnnotatedType)): loop(pre.underlying)
                case _: NoType

            loop(self)
        end lookupRefined

        open def select(name: Name)(using Context): Type =
            """ The type <this . name> , reduced if possible"""
            NamedType(self, name, member(name)).reduceProjection

        open def select(name: Name, denot: Denotation)(using Context): Type =
            """ The type <this . name> with given denotation, reduced if possible."""
            NamedType(self, name, denot).reduceProjection

        open def select(sym: Symbol)(using Context): Type =
            """ The type <this . sym>, reduced if possible"""
            NamedType(self, sym).reduceProjection

        open def select(name: TermName)(using Context): TermRef = TermRef(self, name, member(name))

        open def select(name: TermName, sig: Signature, target: Name)(using Context): TermRef =
            TermRef(self, name, member(name).atSignature(sig, target, relaxed = not ctx.erasedTypes))

        # ----- Access to parts --------------------------------------------

        @tailrec def normalizedPrefix(using Context): Type =
            """ The normalized prefix of this type is:
                For an alias type, the normalized prefix of its alias
                For all other named type and class infos: the prefix.
                Inherited by all other type proxies.
                `NoType` for all other types.
            """
            match self:
            case (tp: NamedType): if (tp.symbol.info.isTypeAlias): tp.info.normalizedPrefix else: tp.prefix
            case (tp: ClassInfo): tp.prefix
            case (tp: TypeProxy): tp.superType.normalizedPrefix
            case _: NoType

        open def parents(using Context): List[Type] =
            """ The full parent types, including all type arguments"""
            match self:
            case AppliedType(tycon, args) as tp if tycon.typeSymbol.isClass:
                tycon.parents.map(_.subst(tycon.typeSymbol.typeParams, args))
            case (tp: TypeRef):
                if (tp.info.isInstanceOf[TempClassInfo]): tp.recomputeDenot()
                # We usually should have `!tp.info.isInstanceOf[TempClassInfo]` here, but
                # this can be falsified for code with illegal cyclic references. See neg/i7107.scala.
                tp.info.parents
            case (tp: TypeProxy): tp.superType.parents
            case _: Nil

        open def firstParent(using Context): Type =
            """ The first parent of this type, AnyRef if list of parents is empty"""
            match parents:
            case p :: _: p
            case _: defn.AnyType

        def paramInfoss(using Context): List[List[Type]] =
            """ The parameter types of a PolyType or MethodType, Empty list for others"""
            match stripPoly:
            case (mt: MethodType): mt.paramInfos :: mt.resultType.paramInfoss
            case _: Nil

        def paramNamess(using Context): List[List[TermName]] =
            """ The parameter names of a PolyType or MethodType, Empty list for others"""
            match stripPoly:
            case (mt: MethodType): mt.paramNames :: mt.resultType.paramNamess
            case _: Nil

        def firstParamTypes(using Context): List[Type] =
            """ The parameter types in the first parameter section of a generic type or MethodType, Empty list for others"""
            match stripPoly:
            case (mt: MethodType): mt.paramInfos
            case _: Nil

        def firstParamNames(using Context): List[TermName] =
            """ The parameter names in the first parameter section of a generic type or MethodType, Empty list for others"""
            match stripPoly:
            case (mt: MethodType): mt.paramNames
            case _: Nil

        def isParameterless(using Context): Boolean =
            """ Is this either not a method at all, or a parameterless method?"""
            match stripPoly:
            case (mt: MethodType): False
            case _: True

        def isNullType(using Context) = isRef(defn.NullClass)
        """ Is this (an alias of) the `scala.Null` type?"""

        def isNothingType(using Context) = isRef(defn.NothingClass)
        """ Is this (an alias of) the `scala.Nothing` type?"""

        open def resultType(using Context): Type = self
        """ The resultType of a LambdaType, or ExprType, the type itself for others"""

        open def finalResultType(using Context): Type =
            """ The final result type of a PolyType, MethodType, or ExprType, after skipping
                all parameter sections, the type itself for all others.
            """
            match resultType.stripPoly:
            case (mt: MethodType): mt.resultType.finalResultType
            case _: resultType

        open def findFunctionType(using Context): Type =
            """ Determine the expected function type from the prototype.
                If no function type is found, NoType is returned. If multiple
                function types are found in an intersection, their intersection
                is returned. This works since `&` invokes `TypeComparer.distributeAnd`, which
                ensures that `(A1 => B1) & (A2 => B2)` simplifies to `(A1 | A2) => (B1 & B2)`,
                so the result is again a function type. An analogous distribution mechanism
                does not exist for `|`. Therefore, a union of function types also yields `NoType`,
                since we cannot determine a single expected function type.
            """
            match dealias:
            case (tp: AndType): tp.tp1.findFunctionType & tp.tp2.findFunctionType
            case (tp: OrType):
                tf1 = tp.tp1.findFunctionType
                tf2 = tp.tp2.findFunctionType
                if not tf1.exists: tf2
                else if not tf2.exists: tf1
                else: NoType
            case t if defn.isFunctionType(t): t
            case SAMType(_, _) as t: t
            case _: NoType

        def bounds(using Context): TypeBounds =
            """ This type seen as a TypeBounds"""
            match self:
            case (tp: TypeBounds): tp
            case (ci: ClassInfo): TypeAlias(ci.appliedRef)
            case (wc: WildcardType):
                match wc.optBounds:
                case (bounds: TypeBounds): bounds
                case NoType: TypeBounds.empty
            case _: TypeAlias(self)

        open def loBound: Type =
            """ The lower bound of a TypeBounds type, the type itself otherwise"""
            match self:
            case (tp: TypeBounds): tp.lo
            case _: self

        open def hiBound: Type =
            """ The upper bound of a TypeBounds type, the type itself otherwise"""
            match self:
            case (tp: TypeBounds): tp.hi
            case _: self

        open def typeParamNamed(name: TypeName)(using Context): Symbol =
            """ The type parameter with given `name`. This tries first `decls`
                in order not to provoke a cycle by forcing the info. If that yields
                no symbol it tries `member` as an alternative.
            """
            classSymbol.unforcedDecls.lookup(name).orElse(member(name).symbol)

        open def deepenProto(using Context): Type = self
        """ If this is a prototype with some ignored component, reveal one more
            layer of it. Otherwise the type itself.
        """

        open def deepenProtoTrans(using Context): Type = self
        """ If this is a prototype with some ignored component, reveal it, and
            deepen the result transitively. Otherwise the type itself.
        """

        open def revealIgnored: Type = self
        """ If this is an ignored proto type, its underlying type, otherwise the type itself"""

        open def dropIfProto: Type = self
        """ If this is a proto type, WildcardType, otherwise the type itself"""

        open def ignoreSelectionProto(using Context): Type = self
        """ If this is a (possibly applied) selection proto type, ignore the
            selection part
        """

        # ----- Substitutions -----------------------------------------------------

        def subst(`from`: List[Symbol], to: List[Type])(using Context): Type =
            """ Substitute all types that refer in their symbol attribute to
                one of the symbols in `from` by the corresponding types in `to`.
            """
            if (`from`.isEmpty): self
            else:
                from1 = `from`.tail
                if (from1.isEmpty): Substituters.subst1(self, `from`.head, to.head, None)
                else:
                    from2 = from1.tail
                    if (from2.isEmpty): Substituters.subst2(self, `from`.head, to.head, from1.head, to.tail.head, None)
                    else: Substituters.subst(self, `from`, to, None)

        def subst(`from`: BindingType, to: BindingType)(using Context): Type =
            """ Substitute all types of the form `TypeParamRef(from, N)` by
                `TypeParamRef(to, N)`.
            """
            Substituters.subst(self, `from`, to, None)

        def substThis(cls: ClassSymbol, tp: Type)(using Context): Type =
            """ Substitute all occurrences of `This(cls)` by `tp`"""
            Substituters.substThis(self, cls, tp, None)

        def substThisUnlessStatic(cls: ClassSymbol, tp: Type)(using Context): Type =
            """ As substThis, but only is class is a static owner (i.e. a globally accessible object)"""
            if (cls.isStaticOwner): self else: Substituters.substThis(self, cls, tp, None)

        def substRecThis(binder: RecType, tp: Type)(using Context): Type =
            """ Substitute all occurrences of `RecThis(binder)` by `tp`"""
            Substituters.substRecThis(self, binder, tp, None)

        def substParam(`from`: ParamRef, to: Type)(using Context): Type =
            """ Substitute a bound type by some other type"""
            Substituters.substParam(self, `from`, to, None)

        def substParams(`from`: BindingType, to: List[Type])(using Context): Type =
            """ Substitute bound types by some other types"""
            Substituters.substParams(self, `from`, to, None)

        def substSym(`from`: List[Symbol], to: List[Symbol])(using Context): Type =
            """ Substitute all occurrences of symbols in `from` by references to corresponding symbols in `to`"""
            Substituters.substSym(self, `from`, to, None)

        def substApprox(`from`: List[Symbol], to: List[Type])(using Context): Type =
            """ Substitute all occurrences of symbols in `from` by corresponding types in `to`.
                Unlike for `subst`, the `to` types can be type bounds. A TypeBounds target
                will be replaced by range that gets absorbed in an approximating type map.
            """
            new Substituters.SubstApproxMap(`from`, to).apply(self)

        # ----- misc -----------------------------------------------------------

        open def toFunctionType(isJava: Boolean = False, alwaysDependent: Boolean = False)(using Context): Type =
            """ Turn type into a function type.
                @pre this is a method type without parameter dependencies.
                @param isJava          translate repeated params as as java `Array`s?
                @param alwaysDependent if true, always create a dependent function type.
            """
            match self:
            case (mt: MethodType):
                def nonDependentFunType =
                    isContextual = mt.isContextualMethod and not ctx.erasedTypes

                    result1 =
                        match mt.nonDependentResultApprox:
                        case (res: MethodType): res.toFunctionType(isJava)
                        case res: res

                    defn.FunctionNOf(
                        mt.paramInfos.mapConserve(_.translateFromRepeated(toArray = isJava)),
                        result1,
                        isContextual
                    )

                if mt.hasErasedParams or mt.isParamDependent:
                    # Function types with erased parameters are represented with a PolyFunction
                    # parent. We do the same for parameter-dependent method types, since we
                    # don't know how to construct a parametric FunctionN parent for them.
                    # Such method types can only come from explicit `PolyFunction` refinements
                    # or from Tasty files of previous versions; a dependent function type
                    # in source cannot have inter-parameter dependencies.
                    defn.PolyFunctionOf(mt)
                else if alwaysDependent or mt.isResultDependent: RefinedType(nonDependentFunType, nme.apply, mt)
                else: nonDependentFunType
            case (poly: PolyType):
                # TODO: Move all dependent functions to PolyFunctionOf and drop the
                # no parameter dependencies restriction everywhere.
                defn.PolyFunctionOf(poly)

        open def signature(using Context): Signature = Signature.NotAMethod
        """ The signature of this type. This is by default NotAMethod,
            but is overridden for PolyTypes, MethodTypes, and TermRef types.
            (the reason why we deviate from the "final-method-with-pattern-match-in-base-class"
             pattern is that method signatures use caching, so encapsulation
             is improved using an OO scheme).
        """

        open def dropAnnot(cls: Symbol)(using Context): Type =
            """ Drop annotation of given `cls` from this type"""
            match stripTypeVar:
            case AnnotatedType(pre, annot) as _self_ :
                if (annot.symbol `eq` cls): pre else: _self_.derivedAnnotatedType(pre.dropAnnot(cls), annot)
            case _: self

        open def dropRepeatedAnnot(using Context): Type = dropAnnot(defn.RepeatedAnnot)

        open def annotatedToRepeated(using Context): Type =
            """ A translation from types of original parameter ValDefs to the types
                of parameters in MethodTypes.
                Translates `Seq[T] @repeated` or `Array[T] @repeated` to `<repeated>[T]`.
                That way, repeated arguments are made manifest without risk of dropped annotations.
            """
            match self:
            case ExprType(tp1) as tp: tp.derivedExprType(tp1.annotatedToRepeated)
            case AnnotatedType(tp, annot) as _self_ if annot.matches(defn.RetainsByNameAnnot):
                _self_.derivedAnnotatedType(tp.annotatedToRepeated, annot)
            case AnnotatedType(tp, annot) if annot.matches(defn.RepeatedAnnot):
                typeSym = tp.typeSymbol.asClass
                assert(typeSym == defn.SeqClass or typeSym == defn.ArrayClass)
                tp.translateParameterized(typeSym, defn.RepeatedParamClass)
            case _: self

        open def coveringSet(using Context): Set[Symbol] =
            """ The set of distinct symbols referred to by this type, after all aliases are expanded"""
            (new CoveringSetAccumulator).apply(Set.empty[Symbol], self)

        open def typeSize(using Context): Int =
            """ The number of applications and refinements in this type, after all aliases are expanded"""
            (new TypeSizeAccumulator).apply(0, self)

        open def toText(printer: Printer): Text = printer.toText(self)
        """ Convert to text"""

        open def showWithUnderlying(n: Int = 1)(using Context): String =
            """ Utility method to show the underlying type of a TypeProxy chain together
                with the proxy type itself.
            """
            match self:
            case (tp: TypeProxy) if n > 0: s"{show} with underlying {tp.underlying.showWithUnderlying(n - 1)}"
            case _: show

        open def simplified(using Context): Type =
            """ A simplified version of this type which is equivalent wrt =:= to this type.
                This applies a typemap to the type which (as all typemaps) follows type
                variable instances and reduces typerefs over refined types. It also

                 - re-evaluates all occurrences of And/OrType with &/| because
                   what was a union or intersection of type variables might be a simpler type
                   after the type variables are instantiated.
                 - maps poly params in the current constraint set back to their type vars.
                 - forces match types to be fully defined and tries to normalize them.

                NOTE: Simplifying an intersection type might change its erasure (for
                example, the Java erasure of `Object & Serializable` is `Object`,
                but its simplification is `Serializable`). This means that simplification
                should never be used in a `MethodicType`, because that could
                lead to a different `signature`. Since this isn't very useful anyway,
                this method handles this by never simplifying inside a `MethodicType`,
                except for replacing type parameters with associated type variables.
            """
            # A recursive match type will have the recursive call
            # wrapped in a LazyRef.  For example in i18175, the recursive calls
            # to IsPiped within the definition of IsPiped are all wrapped in LazyRefs.
            # In addition to that, TypeMaps, such as the one that backs TypeOps.simplify,
            # by default will rewrap a LazyRef when applying its function.
            # The result of those two things means that given a big enough input
            # that recurses enough times through one or multiple match types,
            # reducing and simplifying the result of the case bodies,
            # can end up with a large stack of directly-nested lazy refs.
            # And if that nesting level breaches `Config.LogPendingSubTypesThreshold`,
            # then TypeComparer will eventually start returning `false` for `isSubType`.
            # Or, under -Yno-deep-subtypes, start throwing AssertionErrors.
            # So, we eagerly strip that lazy ref here to avoid the stacking.
            tp = stripLazyRef
            TypeOps.simplify(tp, None)

        def equals(that: Any, bs: BinderPairs): Boolean =
            """ Compare `this == that`, assuming corresponding binders in `bs` are equal.
                The normal `equals` should be equivalent to `equals(that, null`)`.
                We usually override `equals` when we override `iso` except if the
                `equals` comes from a case class, so it already has the right definition anyway.
            """
            (self `eq` that.asInstanceOf[AnyRef]) or self.iso(that, bs)

        #[protected]# open def iso(that: Any, bs: BinderPairs): Boolean = self.equals(that)
        """ Is `this` isomorphic to `that`, assuming pairs of matching binders `bs`?
            It is assumed that `this.ne(that)`.
        """

        def hash: Int
        """ customized hash code of this type.
            NotCached for uncached types. Cached types
            compute hash and use it as the type's hashCode.
        """

        def computeHash(bs: Binders): Int
        """ Compute hashcode relative to enclosing binders `bs`"""

        open def hashIsStable: Boolean = True
        """ Is the `hash` of this type the same for all possible sequences of enclosing binders?"""

    # end Type

    # ----- Type categories ----------------------------------------------

    trait CachedType extends Type
    """ A marker trait for cached types"""

    abstract class TypeProxy extends Type:
        """ A marker trait for type proxies.
            Each implementation is expected to redefine the `underlying` method.
        """
        def underlying(using Context): Type
        """ The type to which this proxy forwards operations."""

        open def superType(using Context): Type =
            """ The closest supertype of this type. This is the same as `underlying`,
                except that
                  - instead of a TyperBounds type it returns its upper bound, and
                  - for applied types it returns the upper bound of the constructor re-applied to the arguments.
            """
            match underlying:
            case TypeBounds(_, hi): hi
            case st: st

        open def superTypeNormalized(using Context): Type = superType.normalized

        open def translucentSuperType(using Context): Type = superType
        """ Same as superType, except for two differences:
             - opaque types are treated as transparent aliases
             - applied type are matchtype-reduced if possible

            Note: the reason to reduce match type aliases here and not in `superType`
            is that `superType` is context-independent and cached, whereas matchtype
            reduction depends on context and should not be cached (at least not without
            the very specific cache invalidation condition for matchtypes).
        """

    # Every type has to inherit one of the following four abstract type classes.,
    # which determine whether the type is cached, and whether
    # it is a proxy of some other type. The duplication in their methods
    # is for efficiency.

    abstract class CachedGroundType extends Type, CachedType:
        """  Instances of this class are cached and are not proxies."""
        private var myHash := HashUnknown

        def hash: Int =
            if (myHash == HashUnknown):
                myHash := computeHash(None)
                assert(myHash != HashUnknown)
            myHash

        override def hashCode: Int = if (hash == NotCached): System.identityHashCode(self) else: hash

    abstract class CachedProxyType extends TypeProxy, CachedType:
        """  Instances of this class are cached and are proxies."""
        #[protected]# var myHash: Int := HashUnknown

        def hash: Int =
            if (myHash == HashUnknown):
                myHash := computeHash(None)
                assert(myHash != HashUnknown)
            myHash

        override def hashCode: Int = if (hash == NotCached): System.identityHashCode(self) else: hash

    abstract class UncachedGroundType extends Type:
        """  Instances of this class are uncached and are not proxies."""
        def hash: Int = NotCached
        def computeHash(bs: Binders): Int = NotCached
        if (monitored):
            record(s"uncachable")
            record(s"uncachable: {getClass}")

    abstract class UncachedProxyType extends TypeProxy:
        """  Instances of this class are uncached and are proxies."""
        def hash: Int = NotCached
        def computeHash(bs: Binders): Int = NotCached
        if (monitored):
            record(s"uncachable")
            record(s"uncachable: {getClass}")

    trait TypeType extends Type
    """ A marker trait for types that apply only to type symbols"""

    trait TermType extends Type
    """ A marker trait for types that apply only to term symbols or that
        represent higher-kinded types.
    """

    trait ValueTypeOrProto extends TermType
    """ A marker trait for types that can be types of values or prototypes of value types"""

    trait ValueType extends ValueTypeOrProto
    """ A marker trait for types that can be types of values or that are higher-kinded"""

    trait SingletonType extends TypeProxy, ValueType:
        """ A marker trait for types that are guaranteed to contain only a
            single non-null value (they might contain null in addition).
        """
        open def isOverloaded(using Context): Boolean = False

    trait BindingType extends Type:
        """ A trait for types that bind other types that refer to them.
            Instances are: LambdaType, RecType.
        """
        override open def identityHash(bs: Binders): Int =
            """ If this type is in `bs`, a hashcode based on its position in `bs`.
                Otherise the standard identity hash.
            """
            def recur(n: Int, tp: BindingType, rest: Binders): Int =
                if (self `eq` tp): finishHash(hashing.mix(hashSeed, n), 1)
                else if (rest == None): System.identityHashCode(self)
                else: recur(n + 1, rest.tp, rest.next)

            avoidSpecialHashes(if (bs == None): System.identityHashCode(self) else: recur(1, bs.tp, bs.next))

        open def equalBinder(that: BindingType, bs: BinderPairs): Boolean =
            (self `eq` that) or bs != None and bs.matches(self, that)

    trait ProtoType extends Type:
        """ A trait for proto-types, used as expected types in typer"""
        def isMatchedBy(tp: Type, keepConstraint: Boolean)(using Context): Boolean
        def fold[T](x: T, ta: TypeAccumulator[T])(using Context): T
        def map(tm: TypeMap)(using Context): ProtoType

        open def withContext(ctx: Context): ProtoType = self
        """ If this prototype captures a context, the same prototype except that the result
            captures the given context `ctx`.
        """

        override open def dropIfProto = WildcardType

    trait NarrowCached extends Type:
        """ Implementations of this trait cache the results of `narrow` if the owner is RootClass."""
        private var myNarrow: TermRef | Null := None

        override open def narrow(using Context)(owner: Symbol): TermRef =
            if owner == defn.RootClass:
                if myNarrow == None: myNarrow := super.narrow(owner)
                myNarrow.nn
            else: super.narrow(owner)

    # --- NamedTypes ------------------------------------------------------------------

    abstract class NamedType extends CachedProxyType, ValueType, Product:
        private val _self_ : {self} = self
        type ThisType >: {self} <: NamedType
        type ThisName <: Name
        val prefix: Type
        def designator: Designator
        #[protected]# def designator_=(d: Designator): Unit
        def _1: Type
        def _2: Designator
        if not NamedType.validPrefix(prefix): raise InvalidPrefix()
        private var myName: Name | Null := None
        private var lastDenotation: Denotation | Null := None
        private var lastSymbol: Symbol | Null := None
        private var checkedPeriod: Period := Nowhere
        private var myStableHash: Byte := 0
        private var mySignature: Signature := uninitialized
        private var mySignatureRunId: RunId := NoRunId
        # Invariants:
        # (1) checkedPeriod != Nowhere     =>  lastDenotation != null
        # (2) lastDenotation != null       =>  lastSymbol != null
        # (3) mySignatureRunId != NoRunId  =>  mySignature != null

        open def isType: Boolean = isInstanceOf[TypeRef]
        open def isTerm: Boolean = isInstanceOf[TermRef]

        def name(using Context): ThisName =
            """ If designator is a name, this name. Otherwise, the original name
                of the designator symbol.
            """
            if (myName == None): myName := computeName
            myName.asInstanceOf[ThisName]

        private def computeName: Name =
            match designator:
            case (name: Name): name
            case (sym: Symbol): sym.originDenotation.name

        override def signature(using Context): Signature =
            def computeSignature(using Context): Signature =
                """ The signature computed from the last known denotation with `sigFromDenot`,
                    or if there is none, the signature of the symbol. Signatures are always
                    computed before erasure, since some symbols change their signature at erasure.
                """
                lastd = lastDenotation
                if lastd != None: sigFromDenot(lastd)
                else if ctx.erasedTypes: atPhase(erasurePhase)(computeSignature)
                else: symbol.asSeenFrom(prefix).signature

            if ctx.runId != mySignatureRunId:
                mySignature := computeSignature
                if not mySignature.isUnderDefined and not isProvisional: mySignatureRunId := ctx.runId
            mySignature
        end signature

        private def currentSignature(using Context): Signature =
            """ The signature computed from the current denotation with `sigFromDenot` if it is
                known without forcing.
                Otherwise the signature of the current symbol if it is known without forcing.
                Otherwise NotAMethod. Signatures are always computed before erasure, since
                some symbols change their signature at erasure.
            """
            if ctx.runId == mySignatureRunId: mySignature
            else:
                lastd = lastDenotation
                if lastd != None: sigFromDenot(lastd)
                else if ctx.erasedTypes: atPhase(erasurePhase)(currentSignature)
                else:
                    sym = currentSymbol
                    if sym.exists: sym.asSeenFrom(prefix).signature else: Signature.NotAMethod

        private def sigFromDenot(lastd: Denotation)(using Context) =
            """ The signature of a pre-erasure version of denotation `lastd`."""
            if lastd.validFor.firstPhaseId <= erasurePhase.id: lastd.signature
            else:
                match lastd:
                case (lastd: SingleDenotation): lastd.initial.signature
                case _: Signature.OverloadedSignature

        def symbol(using Context): Symbol =
            # We can rely on checkedPeriod (unlike in the definition of `denot` below)
            # because SymDenotation#installAfter never changes the symbol
            if (checkedPeriod == ctx.period): lastSymbol.asInstanceOf[Symbol] else: computeSymbol

        private def computeSymbol(using Context): Symbol =
            result =
                match designator:
                case (sym: Symbol): if (sym.isValidInCurrentRun): sym else: denot.symbol
                case name: (if (denotationIsCurrent): lastDenotation.asInstanceOf[Denotation] else: denot).symbol

            if checkedPeriod != Nowhere: checkedPeriod := ctx.period
            result

        open def denotationIsCurrent(using Context): Boolean =
            """ There is a denotation computed which is valid (somewhere in) the
                current run.
            """
            match lastDenotation:
            case None: False
            case ld: ld.validFor.runId == ctx.runId

        def currentSymbol(using Context): Symbol =
            """ If the reference is symbolic or the denotation is current, its symbol, otherwise NoDenotation.

                Note: This operation does not force the denotation, and is therefore
                timing dependent. It should only be used if the outcome of the
                essential computation does not depend on the symbol being present or not.
                It's currently used to take an optimized path in substituters and
                type accumulators, as well as to be safe in diagnostic printing.
                Normally, it's better to use `symbol`, not `currentSymbol`.
            """
            match designator:
            case (sym: Symbol): sym
            case _: if (denotationIsCurrent): lastDenotation.nn.symbol else: NoSymbol

        private def currentValidSymbol(using Context): Symbol =
            """ Like `currentSymbol`, but force the denotation if the symbol isn't valid.
                Compared to `stableInRunSymbol`, this doesn't force the denotation for non-symbolic named types,
                because currentSymbol returns NoSymbol, which is `Permanent`, so always "isValidInCurrentRun".
                Forcing the denotation breaks tests/run/enrich-gentraversable.scala.
            """
            sym = currentSymbol
            if sym.isValidInCurrentRun: sym else: denot.symbol

        private[Types] def stableInRunSymbol(using Context): Symbol =
            """ Retrieves currently valid symbol without necessarily updating denotation.
                Assumes that symbols do not change between periods in the same run.
                Used to get the class underlying a ThisType.
            """
            if (checkedPeriod.runId == ctx.runId): lastSymbol.nn else: symbol

        open def info(using Context): Type = denot.info

        def denot(using Context): Denotation =
            """ The denotation currently denoted by this type. Extremely hot. Carefully optimized
                to be as small as possible.
            """
            util.Stats.record("NamedType.denot")
            lastd = lastDenotation.asInstanceOf[Denotation]
            # Even if checkedPeriod == now we still need to recheck lastDenotation.validFor
            # as it may have been mutated by SymDenotation#installAfter
            if checkedPeriod != Nowhere and lastd.validFor.contains(ctx.period): lastd else: computeDenot

        private def computeDenot(using Context): Denotation =
            util.Stats.record("NamedType.computeDenot")

            def finish(d: Denotation) =
                if d.exists:
                    # Avoid storing NoDenotations in the cache - we will not be able to recover from
                    # them. The situation might arise that a type has NoDenotation in some later
                    # phase but a defined denotation earlier (e.g. a TypeRef to an abstract type
                    # is undefined after erasure.) We need to be able to do time travel back and
                    # forth also in these cases.
                    setDenot(d)
                d

            def fromDesignator =
                match designator:
                case (name: Name):
                    sym = lastSymbol
                    allowPrivate = sym == None or (sym == NoSymbol) or sym.lastKnownDenotation.flagsUNSAFE.`is`(Private)
                    finish(memberDenot(name, allowPrivate))
                case (sym: Symbol):
                    symd = sym.lastKnownDenotation
                    if (symd.validFor.runId != ctx.runId and not stillValid(symd)):
                        finish(memberDenot(symd.initial.name, allowPrivate = False))
                    else if (prefix.isArgPrefixOf(symd)): finish(argDenot(sym.asType))
                    else if (infoDependsOnPrefix(symd, prefix)):
                        finish(memberDenot(symd.initial.name, allowPrivate = symd.`is`(Private)))
                    else: finish(symd.current)

            match lastDenotation:
            case (lastd0: SingleDenotation):
                lastd = lastd0.skipRemoved
                var needsRecompute := False
                if:
                    lastd.validFor.runId == ctx.runId and checkedPeriod != Nowhere and not:
                        ctx.isRechecking and:
                            needsRecompute := currentRechecker.needsRecompute(self, lastd)
                            needsRecompute
                : finish(lastd.current)
                else:
                    newd =
                        match lastd:
                        case (lastd: SymDenotation):
                            if stillValid(lastd) and checkedPeriod != Nowhere and not needsRecompute: finish(lastd.current)
                            else: finish(memberDenot(lastd.initial.name, allowPrivate = lastd.`is`(Private)))
                        case _: fromDesignator

                    if needsRecompute and (newd.info `ne` lastd.info):
                        # Record the previous denotation, so that it can be reset at the end
                        # of the rechecker phase
                        currentRechecker.prevSelDenots(self) := lastd
                    #println(i"NEW PATH $this: ${newd.info} at ${ctx.phase}, prefix = $prefix")
                    newd
            case _: fromDesignator

        private def disambiguate(d: Denotation)(using Context): Denotation =
            # this method might be triggered while the denotation is already being recomputed
            # in NamedType, so it's better to use lastKnownDenotation instead, as targetName
            # should not change between phases/runs
            disambiguate(d, currentSignature, currentSymbol.lastKnownDenotation.targetName)

        private def disambiguate(d: Denotation, sig: Signature | Null, target: Name)(using Context): Denotation =
            if (sig != None):
                match d.atSignature(sig, target, relaxed = not ctx.erasedTypes):
                case (d1: SingleDenotation): d1
                case d1:
                    match d1.atSignature(sig, target, relaxed = False):
                    case (d2: SingleDenotation): d2
                    case d2: d2.suchThat(currentSymbol.eq).orElse(d2)
            else: d

        private def memberDenot(name: Name, allowPrivate: Boolean)(using Context): Denotation =
            var d := memberDenot(prefix, name, allowPrivate)
            if (not d.exists and not allowPrivate and ctx.mode.`is`(Mode.Interactive)):
                # In the IDE we might change a public symbol to private, and would still expect to find it.
                d := memberDenot(prefix, name, True)
            if (not d.exists and ctx.isAfterTyper and lastDenotation.isInstanceOf[SymDenotation]):
                # name has changed; try load in earlier phase and make current
                d := atPhase(ctx.phaseId - 1)(memberDenot(name, allowPrivate)).current
            if (d.isOverloaded): d := disambiguate(d)
            d

        private def memberDenot(prefix: Type, name: Name, allowPrivate: Boolean)(using Context): Denotation =
            if (allowPrivate): prefix.member(name) else: prefix.nonPrivateMember(name)

        private def argDenot(param: TypeSymbol)(using Context): Denotation =
            cls = param.owner
            args = prefix.baseType(cls).argInfos
            typeParams = cls.typeParams

            def concretize(arg: Type, tparam: TypeSymbol) =
                match arg:
                case (arg: TypeBounds): TypeRef(prefix, tparam)
                case arg: arg

            concretized = args.zipWithConserve(typeParams)(concretize)
            def rebase(arg: Type) = arg.subst(typeParams, concretized)
            idx = typeParams.indexOf(param)
            if (0 <= idx and idx < args.length):
                argInfo =
                    match args(idx):
                    case (arg: TypeBounds):
                        v = param.paramVarianceSign
                        pbounds = param.paramInfo
                        if (v > 0 and pbounds.loBound.dealiasKeepAnnots.isExactlyNothing):
                            TypeAlias(arg.hiBound & rebase(pbounds.hiBound))
                        else if (v < 0 and pbounds.hiBound.dealiasKeepAnnots.isExactlyAny):
                            TypeAlias(arg.loBound | rebase(pbounds.loBound))
                        else: arg `recoverable_&` rebase(pbounds)
                    case arg: TypeAlias(arg)

                param.derivedSingleDenotation(param, argInfo)
            else:
                if (not ctx.reporter.errorsReported):
                    raise:
                        TypeError:
                            em"bad parameter reference {self} at {ctx.phase}\n                |the parameter is {param.showLocated} but the prefix {prefix}\n                |does not define any corresponding arguments.\n                |idx = {idx}, args = {args}%, %,\n                |constraint = {ctx.typerState.constraint}"
                NoDenotation

        open def recomputeDenot()(using Context): Unit =
            """ Reload denotation by computing the member with the reference's name as seen
                from the reference's prefix.
            """
            setDenot(memberDenot(name, allowPrivate = not symbol.exists or symbol.`is`(Private)))

        private def setDenot(denot: Denotation)(using Context): Unit =
            if ctx.base.checkNoDoubleBindings: checkSymAssign(denot.symbol)
            lastDenotation := denot
            lastSymbol := denot.symbol
            checkedPeriod := if (prefix.isProvisional): Nowhere else: ctx.period
            match designator:
            case (sym: Symbol) if designator `ne` lastSymbol.nn:
                designator := lastSymbol.asInstanceOf[{_: Designator with type ThisName = _self_.ThisName}]
            case _: ()
            checkDenot()

        private def checkDenot()(using Context) = ()

        #if name.toString == "getConstructor" then
        #  println(i"set denot of $this to ${denot.info}, ${denot.getClass}, ${Phases.phaseOf(denot.validFor.lastPhaseId)} at ${ctx.phase}")

        private def checkSymAssign(sym: Symbol)(using Context) =
            def selfTypeOf(sym: Symbol) = if (sym.isClass): sym.asClass.givenSelfType else: NoType
            lastSym = lastSymbol
            assert(  # package objects can be visited before we get around to index them
                (lastSym == None) or (lastSym `eq` sym) or not denotationIsCurrent or lastSym.infoOrCompleter.isInstanceOf[ErrorType] or not sym.exists or not lastSym.exists or sym.isPackageObject or sym.owner != lastSym.owner and (sym.owner.derivesFrom(lastSym.owner) or selfTypeOf(sym).derivesFrom(lastSym.owner) or selfTypeOf(lastSym).derivesFrom(sym.owner)) or sym == defn.AnyClass.primaryConstructor,
                if lastSym == None: s"data race? overwriting {lastSym} with {sym} in type {self},\n             |period = {ctx.phase} at run {ctx.runId}" else: s"data race? overwriting {lastSym} with {sym} in type {self},\n             |last sym id = {lastSym.id}, new sym id = {sym.id},\n             |last owner = {lastSym.owner}, new owner = {sym.owner},\n             |period = {ctx.phase} at run {ctx.runId}"
            )

        private def infoDependsOnPrefix(symd: SymDenotation, prefix: Type)(using Context): Boolean =
            """ A reference with the initial symbol in `symd` has an info that
                might depend on the given prefix.
                Note: If M is an abstract type or non-final term member in trait or class C,
                its info depends even on C.this if class C has a self type that refines
                the info of M.
            """
            def refines(tp: Type, name: Name): Boolean =
                match tp:
                case (tp: TypeRef):
                    match tp.symbol:
                    case (cls: ClassSymbol):
                        otherd = cls.nonPrivateMembersNamed(name)
                        otherd.exists and not otherd.containsSym(symd.symbol)
                    case tsym: refines(tsym.info.hiBound, name)
                # avoid going through tp.denot, since that might call infoDependsOnPrefix again
                case RefinedType(parent, rname, _): rname == name or refines(parent, name)
                case (tp: TypeProxy): refines(tp.underlying, name)
                case AndType(tp1, tp2): refines(tp1, name) or refines(tp2, name)
                case _: False

            def givenSelfTypeOrCompleter(cls: Symbol) =
                match cls.infoOrCompleter:
                case (cinfo: ClassInfo):
                    match cinfo.selfInfo:
                    case (sym: Symbol): sym.infoOrCompleter
                    case (tpe: Type): tpe
                case _: NoType

            symd.maybeOwner.membersNeedAsSeenFrom(prefix) and not symd.`is`(NonMember) or prefix.matchWith:
                case (prefix: Types.ThisType):
                    (symd.isAbstractOrParamType or symd.isTerm and not symd.flagsUNSAFE.isOneOf(Module | Final | Param) and not symd.isConstructor and not symd.maybeOwner.isEffectivelyFinal) and prefix.sameThis(symd.maybeOwner.thisType)
                    and refines(givenSelfTypeOrCompleter(prefix.cls), symd.name)
                case _: False
        end infoDependsOnPrefix

        open def isPrefixDependentMemberRef(using Context): Boolean =
            """ Is this a reference to a class or object member with an info that might depend
                on the prefix?
            """
            match designator:
            case (sym: Symbol): infoDependsOnPrefix(sym, prefix)
            case _: True

        open def reduceProjection(using Context): Type =
            """ Reduce a type ref P # X, where X is a type alias and P is a refined type or
                a class type. If P is a refined type `T { X = U; ... }`, reduce P to U,
                provided U does not refer with a RecThis to the same refined type. If P is a
                class type, reduce it to the dealiasd version of P # X. This means that at typer
                we create projections only for inner classes with class prefixes, since projections
                of P # X where X is an abstract type are handled by skolemization. At later phases
                these projections might arise, though.
            """
            reduced = prefix.lookupRefined(name)
            if reduced.exists: reduced
            else:
                match prefix.stripTypeVar:
                case (pre: (AppliedType | TypeRef)) if prefix.dealias.typeSymbol.isClass and self.symbol.isAliasType:
                    dealias
                case _: self

        def controlled[T](op: => T)(using Context): T =
            """ Guard against cycles that can arise if given `op`
                follows info. The problematic cases are a type alias to itself or
                bounded by itself or a val typed as itself:

                type T <: T
                val x: x.type

                These are errors but we have to make sure that operations do
                not loop before the error is detected.
            """
            try:
                ctx.base.underlyingRecursions += 1
                if ctx.base.underlyingRecursions < Config.LogPendingUnderlyingThreshold: op
                else if ctx.pendingUnderlying.contains(self): raise CyclicReference(symbol)
                else:
                    try:
                        ctx.pendingUnderlying += self
                        op
                    finally: ctx.pendingUnderlying -= self
            finally: ctx.base.underlyingRecursions -= 1

        open def argForParam(pre: Type, widenAbstract: Boolean = False)(using Context): Type =
            """ The argument corresponding to class type parameter `tparam` as seen from
                prefix `pre`. Can produce a TypeBounds type if `widenAbstract` is true,
                or prefix is an & or | type and parameter is non-variant.
                Otherwise, a typebounds argument is dropped and the original type parameter
                reference is returned.
            """
            tparam = symbol
            cls = tparam.owner
            base = pre.baseType(cls)
            match base.stripped:
            case AppliedType(tycon, allArgs):
                var tparams := cls.typeParams
                var args := allArgs
                var idx := 0
                while (tparams.nonEmpty and args.nonEmpty):
                    if (tparams.head.eq(tparam)):
                        return:
                            match args.head:
                            case (_: TypeBounds) if not widenAbstract: TypeRef(pre, tparam)
                            case arg: arg
                    tparams := tparams.tail
                    args := args.tail
                    idx += 1
                NoType
            case (base: AndOrType):
                var tp1 := argForParam(base.tp1)
                var tp2 := argForParam(base.tp2)
                variance = tparam.paramVarianceSign
                if (isBounds(tp1) or isBounds(tp2) or variance == 0):
                    # compute argument as a type bounds instead of a point type
                    tp1 := tp1.bounds
                    tp2 := tp2.bounds
                if (base.isAnd == (variance >= 0)): tp1 & tp2 else: tp1 | tp2
            case _:
                if (pre.termSymbol.`is`(Package)): argForParam(pre.select(nme.PACKAGE))
                else if (pre.isExactlyNothing): pre
                else: NoType

        open def derivedSelect(prefix: Type)(using Context): Type =
            """ A selection of the same kind, but with potentially a different prefix.
                The following normalizations are performed for type selections T#A:

                   T#A --> B                if A is bound to an alias `= B` in T

                If Config.splitProjections is set:

                   (S & T)#A --> S#A        if T does not have a member named A
                             --> T#A        if S does not have a member named A
                             --> S#A & T#A  otherwise
                   (S | T)#A --> S#A | T#A
            """
            if prefix `eq` self.prefix: self
            else if prefix.isExactlyNothing: prefix
            else:
                reduced =
                    if isType and currentValidSymbol.isAllOf(ClassTypeParam): argForParam(prefix)
                    else: prefix.lookupRefined(name)

                if reduced.exists: return reduced
                if Config.splitProjections and isType:
                    match prefix:
                    case (prefix: AndType):
                        def isMissing(tp: Type) =
                            match tp:
                            case (tp: TypeRef): not tp.info.exists
                            case _: False

                        derived1 = derivedSelect(prefix.tp1)
                        derived2 = derivedSelect(prefix.tp2)
                        return:
                            if isMissing(derived1): derived2
                            else if isMissing(derived2): derived1
                            else: prefix.derivedAndType(derived1, derived2)
                    case (prefix: OrType):
                        derived1 = derivedSelect(prefix.tp1)
                        derived2 = derivedSelect(prefix.tp2)
                        return prefix.derivedOrType(derived1, derived2)
                    case _: ()
                if prefix.isInstanceOf[WildcardType]: WildcardType.sameKindAs(self) else: withPrefix(prefix)

        private def withSym(sym: Symbol)(using Context): ThisType =
            """ A reference like this one, but with the given symbol, if it exists"""
            if designator `ne` sym: NamedType(prefix, sym).asInstanceOf[ThisType] else: self

        private def withName(name: Name)(using Context): ThisType =
            if designator `ne` name: NamedType(prefix, name).asInstanceOf[ThisType] else: self

        def withDenot(denot: Denotation)(using Context): ThisType =
            """ A reference like this one, but with the given denotation, if it exists.
                Returns a new named type with the denotation's symbol as designator
                if that symbol exists and it is different from the current designator.
                Returns a new named type with the denotations's name as designator
                if the denotation is overloaded and its name is different from the
                current designator.
            """
            if denot.exists:
                adapted =
                    if denot.symbol.exists: withSym(denot.symbol)
                    else if denot.isOverloaded: withName(denot.name)
                    else: self

                lastDenot = adapted.lastDenotation
                match denot:
                case (denot: SymDenotation) if lastDenot != None and not lastDenot.isInstanceOf[SymDenotation] and denot.validFor.firstPhaseId < lastDenot.validFor.lastPhaseId and denot.validFor.containsPhaseIdNotFirst(ctx.phaseId):
                    # In this case the new SymDenotation might be valid for all phases, which means
                    # we would not recompute the denotation when travelling to an earlier phase, maybe
                    # in the next run. We fix that problem by creating a UniqueRefDenotation instead.
                    core.println:
                        i"overwrite {adapted.toString} / {adapted.lastDenotation}, {adapted.lastDenotation.getClass} with {denot} at {ctx.phaseId}"
                    adapted.setDenot:
                        UniqueRefDenotation(
                            denot.symbol,
                            denot.info,
                            Period(ctx.runId, ctx.phaseId, denot.validFor.lastPhaseId),
                            self.prefix
                        )
                case _: adapted.setDenot(denot)
                adapted.asInstanceOf[ThisType]
            else: #[ don't assign NoDenotation, we might need to recover later. Test case is pos/avoid.scala. ]# self

        def withPrefix(prefix: Type)(using Context): Type =
            """ A reference like this one, but with the given prefix."""
            def reload(): NamedType =
                sym = stableInRunSymbol
                allowPrivate = not sym.exists or sym.`is`(Private)
                var d := memberDenot(prefix, name, allowPrivate)
                if (d.isOverloaded and sym.exists):
                    d :=
                        disambiguate(
                            d,
                            if (sym.signature == Signature.NotAMethod): Signature.NotAMethod else: sym.asSeenFrom(prefix).signature,
                            sym.targetName
                        )
                NamedType(prefix, name, d)

            if (prefix `eq` self.prefix): self
            else if not NamedType.validPrefix(prefix):
                raise TypeError(em"invalid new prefix {prefix} cannot replace {self.prefix} in type {self}")
            else if (lastDenotation == None): NamedType(prefix, designator)
            else:
                match designator:
                case (sym: Symbol):
                    if (infoDependsOnPrefix(sym, prefix) and not prefix.isArgPrefixOf(sym)):
                        candidate = reload()
                        falseOverride = sym.isClass and candidate.symbol.exists and candidate.symbol != symbol
                        # A false override happens if we rebind an inner class to another type with the same name
                        # in an outer subclass. This is wrong, since classes do not override. We need to
                        # return a type with the existing class info as seen from the new prefix instead.
                        if (falseOverride): NamedType(prefix, sym.name, denot.asSeenFrom(prefix)) else: candidate
                    else: NamedType(prefix, sym)
                case (name: Name): reload()

        override open def equals(that: Any): Boolean = equals(that, None)

        override open def iso(that: Any, bs: BinderPairs): Boolean =
            match that:
            case (that: NamedType):
                designator.equals(that.designator) and isTerm == that.isTerm and prefix.equals(that.prefix, bs)
            case _: False

        override open def computeHash(bs: Binders): Int = doHash(bs, designator, prefix)

        override open def hashIsStable: Boolean =
            if (myStableHash == 0): myStableHash := if (prefix.hashIsStable): 1 else: -1
            myStableHash > 0

    trait ImplicitRef:
        """ A reference to an implicit definition. This can be either a TermRef or a
            Implicits.RenamedImplicitRef.
        """
        def implicitName(using Context): TermName
        def underlyingRef: TermRef

    abstract case class TermRef(override prefix: Type, private var myDesignator: Designator) extends NamedType, ImplicitRef, SingletonType, ObjectCapability:
        """ The singleton type for path prefix#myDesignator."""
        type ThisType = TermRef
        type ThisName = TermName
        override def designator: Designator = myDesignator
        override #[protected]# def designator_=(d: Designator): Unit = myDesignator := d

        #assert(name.toString != "<local Coder>")
        override def underlying(using Context): Type =
            d = denot
            if (d.isOverloaded): NoType else: d.info

        override def isOverloaded(using Context): Boolean = denot.isOverloaded
        def alternatives(using Context): List[TermRef] = denot.alternatives.map(withDenot(_))

        def altsWith(p: Symbol => Boolean)(using Context): List[TermRef] =
            denot.altsWith(p).map(withDenot(_))

        def implicitName(using Context): TermName = name
        def underlyingRef: TermRef = self

    abstract case class TypeRef(override prefix: Type, private var myDesignator: Designator) extends NamedType, SetCapability:
        type ThisType = TypeRef
        type ThisName = TypeName
        private var myCanDropAliasPeriod: Period := Nowhere
        private var myCanDropAlias: Boolean := uninitialized

        def canDropAlias(using Context) =
            """ Given an alias type `type A = B` where a recursive comparison with `B` yields
                `false`, can we conclude that the comparison is definitely false?
                This could not be the case if `A` overrides some abstract type. Example:

                  class C { type A }
                  class D { type A = Int }
                  val c: C
                  val d: D & c.type
                  c.A <:< d.A   ?

                The test should return true, by performing the logic in the bottom half of
                firstTry (where we check the names of types). But just following the alias
                from d.A to Int reduces the problem to `c.A <:< Int`, which returns `false`.
                So we can't drop the alias here, we need to do the backtracking to the name-
                based tests.
            """
            if myCanDropAliasPeriod != ctx.period:
                myCanDropAlias :=
                    not symbol.canMatchInheritedSymbols
                    or not prefix.baseClasses.exists(_.info.decls.lookup(name).`is`(Deferred))
                myCanDropAliasPeriod := ctx.period
            myCanDropAlias

        override def designator: Designator = myDesignator
        override #[protected]# def designator_=(d: Designator): Unit = myDesignator := d
        override def underlying(using Context): Type = info

        override def translucentSuperType(using Context) =
            match info:
            case TypeAlias(aliased): aliased
            case TypeBounds(_, hi):  # orElse can happen for malformed input
                if (symbol.isOpaqueAlias): symbol.opaqueAlias.asSeenFrom(prefix, symbol.owner).orElse(hi) else: hi
            case _: underlying

        def validated(using Context): {self} =
            """ Hook that can be called from creation methods in TermRef and TypeRef"""
            self

    class CachedTermRef(prefix: Type, designator: Designator, hc: Int) extends TermRef(prefix, designator):
        assert((prefix `ne` NoPrefix) or designator.isInstanceOf[Symbol])
        myHash := hc

    class CachedTypeRef(prefix: Type, designator: Designator, hc: Int) extends TypeRef(prefix, designator):
        assert((prefix `ne` NoPrefix) or designator.isInstanceOf[Symbol])
        myHash := hc

    private def assertUnerased()(using Context) =
        """ Assert current phase does not have erasure semantics"""
        if (Config.checkUnerased): assert(not ctx.phase.erasedTypes)

    private def designatorFor(prefix: Type, name: Name, denot: Denotation)(using Context): Designator =
        """ The designator to be used for a named type creation with given prefix, name, and denotation.
            This is the denotation's symbol, if it exists and the prefix is not the this type
            of the class owning the symbol. The reason for the latter qualification is that
            when re-computing the denotation of a `this.<symbol>` reference we read the
            type directly off the symbol. But the given denotation might contain a more precise
            type than what can be computed from the symbol's info. We have to create in this case
            a reference with a name as designator so that the denotation will be correctly updated in
            the future. See also NamedType#withDenot. Test case is neg/opaque-self-encoding.scala.
        """
        def ownerIsPrefix(owner: Symbol) =
            match prefix:
            case (prefix: ThisType): prefix.sameThis(owner.thisType)
            case _: False

        sym = denot.symbol
        if (sym.exists and (prefix.eq(NoPrefix) or not ownerIsPrefix(sym.owner))): sym else: name

    object NamedType:
        def isType(desig: Designator)(using Context): Boolean =
            match desig:
            case (sym: Symbol): sym.isType
            case (name: Name): name.isTypeName

        def apply(prefix: Type, designator: Designator)(using Context): NamedType =
            if (isType(designator)): TypeRef.apply(prefix, designator) else: TermRef.apply(prefix, designator)

        def apply(prefix: Type, designator: Name, denot: Denotation)(using Context): NamedType =
            if (designator.isTermName): TermRef.apply(prefix, designator.asTermName, denot)
            else: TypeRef.apply(prefix, designator.asTypeName, denot)

        def unapply(tp: NamedType): NamedType = tp
        def validPrefix(prefix: Type): Boolean = prefix.isValueType or (prefix `eq` NoPrefix)

    object TermRef:
        def apply(prefix: Type, desig: Designator)(using Context): TermRef =
            """ Create a term ref with given designator"""
            ctx.uniqueNamedTypes.enterIfNew(prefix, desig, isTerm = True).asInstanceOf[TermRef]

        def apply(prefix: Type, name: TermName, denot: Denotation)(using Context): TermRef =
            """ Create a term ref with given initial denotation. The name of the reference is taken
                from the denotation's symbol if the latter exists, or else it is the given name.
            """
            apply(prefix, designatorFor(prefix, name, denot)).withDenot(denot)

    object TypeRef:
        def apply(prefix: Type, desig: Designator)(using Context): TypeRef =
            """ Create a type ref with given prefix and name"""
            ctx.uniqueNamedTypes.enterIfNew(prefix, desig, isTerm = False).asInstanceOf[TypeRef]

        def apply(prefix: Type, name: TypeName, denot: Denotation)(using Context): TypeRef =
            """ Create a type ref with given initial denotation. The name of the reference is taken
                from the denotation's symbol if the latter exists, or else it is the given name.
            """
            apply(prefix, designatorFor(prefix, name, denot)).withDenot(denot)

    open class InvalidPrefix extends Exception

    # --- Other SingletonTypes: ThisType/SuperType/ConstantType ---------------------------

    abstract case class ThisType(tref: TypeRef) extends CachedProxyType, SingletonType, ObjectCapability:
        """ The type cls.this
            @param tref    A type ref which indicates the class `cls`.
            Note: we do not pass a class symbol directly, because symbols
            do not survive runs whereas typerefs do.
        """
        def cls(using Context): ClassSymbol =
            match tref.stableInRunSymbol:
            case (cls: ClassSymbol): cls
            case _ if ctx.mode.`is`(Mode.Interactive): defn.AnyClass  # was observed to happen in IDE mode

        override def underlying(using Context): Type =
            if (ctx.erasedTypes): tref
            else:
                match cls.info:
                case (cinfo: ClassInfo): cinfo.selfType
                case (_: ErrorType) | NoType if ctx.mode.`is`(Mode.Interactive) or ctx.tolerateErrorsForBestEffort:
                    cls.info
                # can happen in IDE if `cls` is stale

        override def computeHash(bs: Binders): Int = doHash(bs, tref)

        def sameThis(that: Type)(using Context): Boolean =
            """ Check that the rhs is a ThisType that refers to the same class."""
            (that `eq` self) or that.matchWith:
                case (that: ThisType): self.cls `eq` that.cls
                case _: False

    class CachedThisType(tref: TypeRef) extends ThisType(tref)

    object ThisType:
        def raw(tref: TypeRef)(using Context): CachedThisType =
            """ Normally one should use ClassSymbol#thisType instead"""
            unique(new CachedThisType(tref))

    abstract case class SuperType(thistpe: Type, supertpe: Type) extends CachedProxyType, SingletonType:
        """ The type of a super reference cls.super where
            `thistpe` is cls.this and `supertpe` is the type of the value referenced
            by `super`.
        """
        override def underlying(using Context): Type = supertpe

        override def superType(using Context): Type =
            if supertpe.typeSymbol.exists: thistpe.baseType(supertpe.typeSymbol) else: super.superType

        def derivedSuperType(thistpe: Type, supertpe: Type)(using Context): Type =
            if ((thistpe `eq` self.thistpe) and (supertpe `eq` self.supertpe)): self
            else: SuperType(thistpe, supertpe)

        override def computeHash(bs: Binders): Int = doHash(bs, thistpe, supertpe)

    class CachedSuperType(thistpe: Type, supertpe: Type) extends SuperType(thistpe, supertpe)

    object SuperType:
        def apply(thistpe: Type, supertpe: Type)(using Context): SuperType =
            assert(thistpe != NoPrefix)
            unique(new CachedSuperType(thistpe, supertpe))

    abstract case class ConstantType(value: Constant) extends CachedProxyType, SingletonType:
        """ A constant type with single `value`."""
        override def underlying(using Context): Type = value.tpe
        override def computeHash(bs: Binders): Int = doHash(value)

    class CachedConstantType(value: Constant) extends ConstantType(value)

    object ConstantType:
        def apply(value: Constant)(using Context): ConstantType =
            assertUnerased()
            unique(new CachedConstantType(value))

    # `refFn` can be null only if `computed` is true.
    case class LazyRef(private var refFn: (Context => (Type | Null)) | Null) extends UncachedProxyType, ValueType:
        private var myRef: Type | Null := None
        private var computed := False

        def ref(using Context): Type =
            if computed:
                if myRef == None:
                    # if errors were reported previously handle this by throwing a CyclicReference
                    # instead of crashing immediately. A test case is neg/i6057.scala.
                    assert:
                        ctx.mode.`is`(Mode.CheckCyclic) or ctx.mode.`is`(Mode.Printing) or ctx.reporter.errorsReported
                    raise CyclicReference(NoDenotation)
            else:
                computed := True
                result = refFn.nn(ctx)
                refFn := None
                if result != None: myRef := result else: assert(myRef != None)  # must have been `update`d
            myRef.nn

        def update(tp: Type)(using Context) =
            """ Update the value of the lazyref, discarding the compute function `refFn`
                Can be called only as long as the ref is still undefined.
            """
            assert(myRef == None or ctx.reporter.errorsReported)
            myRef := tp
            computed := True
            refFn := None

        def evaluating: Boolean = computed and myRef == None
        def completed: Boolean = myRef != None
        override def underlying(using Context): Type = ref
        override def toString: String = s"LazyRef({if (computed): myRef else: "..."})"
        override def equals(other: Any): Boolean = self.eq(other.asInstanceOf[AnyRef])
        override def hashCode: Int = System.identityHashCode(self)

    object LazyRef:
        def of(refFn: Context ?=> (Type | Null)): LazyRef = LazyRef(refFn(using _))

    # --- Refined Type and RecType ------------------------------------------------

    abstract class RefinedOrRecType extends CachedProxyType, ValueType:
        def parent: Type

    abstract case class RefinedType(parent: Type, refinedName: Name, refinedInfo: Type) extends RefinedOrRecType:
        """ A refined type parent { refinement }
            @param parent      The type being refined
            @param refinedName The name of the refinement declaration
            @param refinedInfo The info of the refinement declaration
        """
        if (refinedName.isTermName): assert(refinedInfo.isInstanceOf[TermType])
        else: assert(refinedInfo.isInstanceOf[TypeType], self)
        assert(not refinedName.`is`(NameKinds.ExpandedName), self)

        def isPrecise: Boolean = False
        """ If true we know that refinedInfo is always more precise than the info for
            field `refinedName` in parent, so no type intersection needs to be computed
            for the type of this field.
        """

        override def underlying(using Context): Type = parent
        private def badInst = raise new AssertionError(s"bad instantiation: {self}")
        def checkInst(using Context): {self} = self  # debug hook

        def newLikeThis(parent: Type, refinedName: Name, refinedInfo: Type)(using Context): Type =
            RefinedType(parent, refinedName, refinedInfo)

        def derivedRefinedType(parent: Type = self.parent, refinedName: Name = self.refinedName, refinedInfo: Type = self.refinedInfo)(using Context): Type =
            if ((parent `eq` self.parent) and (refinedName `eq` self.refinedName) and (refinedInfo `eq` self.refinedInfo)):
                self
            else: newLikeThis(parent, refinedName, refinedInfo)

        def wrapIfMember(parent: Type)(using Context): Type =
            """ Add this refinement to `parent`, provided `refinedName` is a member of `parent`."""
            if (parent.member(refinedName).exists): derivedRefinedType(parent, refinedName, refinedInfo)
            else: parent

        override def computeHash(bs: Binders): Int = doHash(bs, refinedName, refinedInfo, parent)
        override def hashIsStable: Boolean = refinedInfo.hashIsStable and parent.hashIsStable

        # equals comes from case class; no matching override is needed

        override def iso(that: Any, bs: BinderPairs): Boolean =
            match that:
            case (that: RefinedType):
                refinedName.eq(that.refinedName) and refinedInfo.equals(that.refinedInfo, bs)
                and parent.equals(that.parent, bs)
            case _: False

    open class CachedRefinedType(parent: Type, refinedName: Name, refinedInfo: Type) extends RefinedType(parent, refinedName, refinedInfo)

    open class PreciseRefinedType(parent: Type, refinedName: Name, refinedInfo: Type) extends RefinedType(parent, refinedName, refinedInfo):
        override open def isPrecise = True

        override open def newLikeThis(parent: Type, refinedName: Name, refinedInfo: Type)(using Context): Type =
            PreciseRefinedType(parent, refinedName, refinedInfo)

    object RefinedType:
        @tailrec def make(parent: Type, names: List[Name], infos: List[Type])(using Context): Type =
            if (names.isEmpty): parent
            else: make(RefinedType(parent, names.head, infos.head), names.tail, infos.tail)

        def apply(parent: Type, name: Name, info: Type)(using Context): RefinedType =
            assert(not ctx.erasedTypes)
            unique(new CachedRefinedType(parent, name, info)).checkInst

        def precise(parent: Type, name: Name, info: Type)(using Context): RefinedType =
            assert(not ctx.erasedTypes)
            unique(new PreciseRefinedType(parent, name, info)).checkInst

    open class RecType(parentExp: RecType => Type) extends RefinedOrRecType, BindingType:
        """ A recursive type. Instances should be constructed via the companion object.

            @param parentExp A function that, given a recursive type R, produces a type
                             that can refer to R via a `RecThis(R)` node. This is used to
                             "tie the knot".

            For example, in
              class C { type T1; type T2 }
              type C2 = C { type T1; type T2 = T1  }

            The type of `C2` is a recursive type `{(x) => C{T1; T2 = x.T1}}`, written as

              RecType(
                RefinedType(
                  RefinedType(
                   TypeRef(...,class C),
                   T1,
                   TypeBounds(...)),
                  T2,
                  TypeBounds(
                    TypeRef(RecThis(...),T1),
                    TypeRef(RecThis(...),T1))))

            Where `RecThis(...)` points back to the enclosing `RecType`.
        """
        # See discussion in findMember#goRec why this field is needed
        private[Types] var openedWithPrefix: Type := NoType
        open val parent: Type = parentExp(self: @unchecked)
        private var myRecThis: RecThis | Null := None

        open def recThis: RecThis =
            if (myRecThis == None): myRecThis := new RecThisImpl(self)
            myRecThis.nn

        override open def underlying(using Context): Type = parent

        open def derivedRecType(parent: Type)(using Context): RecType =
            if (parent `eq` self.parent): self else: RecType(rt => parent.substRecThis(self, rt.recThis))

        open def rebind(parent: Type)(using Context): Type =
            if (parent `eq` self.parent): self
            else: RecType.closeOver(rt => parent.substRecThis(self, rt.recThis))

        open def isReferredToBy(tp: Type)(using Context): Boolean =
            refacc =
                new TypeAccumulator[Boolean]:
                    override def apply(x: Boolean, tp: Type) =
                        x or:
                            match tp:
                            case (tp: TypeRef): apply(x, tp.prefix)
                            case (tp: RecThis): self[RecType] `eq` tp.binder
                            case (tp: LazyRef): self(x, tp.ref)
                            case _: foldOver(x, tp)

            refacc.apply(False, tp)

        override open def computeHash(bs: Binders): Int = doHash(new SomeBinders(self, bs), parent)
        override open def hashIsStable: Boolean = False
        # this is a conservative observation. By construction RecTypes contain at least
        # one RecThis occurrence. Since `stableHash` does not keep track of enclosing
        # bound types, it will return "unstable" for this occurrence and this would propagate.

        override open def equals(that: Any): Boolean = equals(that, None)

        override open def iso(that: Any, bs: BinderPairs): Boolean =
            match that:
            case (that: RecType): parent.equals(that.parent, new SomeBinderPairs(self, that, bs))
            case _: False

        override open def toString: String = s"RecType({parent} | {hashCode})"
        private def checkInst(using Context): {self} = self  # debug hook

    object RecType:
        def apply(parentExp: RecType => Type)(using Context): RecType =
            """ Create a RecType, normalizing its contents. This means:

                 1. Nested Rec types on the type's spine are merged with the outer one.
                 2. Any refinement of the form `type T = z.T` on the spine of the type
                    where `z` refers to the created rec-type is replaced by
                    `type T`. This avoids infinite recursions later when we
                    try to follow these references.
                 TODO: Figure out how to guarantee absence of cycles
                       of length > 1
            """
            rt = new RecType(parentExp)

            def normalize(tp: Type): Type =
                match tp.stripTypeVar:
                case (tp: RecType): normalize(tp.parent.substRecThis(tp, rt.recThis))
                case RefinedType(parent, rname, rinfo) as tp:
                    rinfo1 =
                        match rinfo:
                        case TypeAlias(TypeRef(RecThis(`rt`), _) as ref) if ref.name == rname: TypeBounds.empty
                        case _: rinfo

                    tp.derivedRefinedType(normalize(parent), rname, rinfo1)
                case tp: tp

            unique(rt.derivedRecType(normalize(rt.parent))).checkInst

        def closeOver(parentExp: RecType => Type)(using Context): Type =
            """ Create a `RecType`, but only if the type generated by `parentExp` is indeed recursive."""
            rt = self(parentExp)
            if (rt.isReferredToBy(rt.parent)): rt else: rt.parent

    # --- FlexibleType -----------------------------------------------------------------

    #[ A flexible type is a type with a custom subtyping relationship.
     * It is used by explicit nulls to represent a type coming from Java which can be
     * considered as nullable or non-nullable depending on the context, in a similar way to Platform
     * Types in Kotlin. A `FlexibleType(T)` generally behaves like a type variable with special bounds
     * `T | Null .. T`, so that `T | Null <: FlexibleType(T) <: T`.
     * A flexible type will be erased to its original type `T`.
    ]#
    object FlexibleType:
        def apply(tp: Type)(using Context): Type =
            assert(tp.isValueType, s"Should not flexify {tp}")
            match tp:
            case FlexibleType(hi) as ft: ft
            case _: AppliedType(defn.FlexibleTypeType, tp :: Nil)

        def unapply(tp: AppliedType)(using Context): Option[Type] =
            if tp.tycon.isRef(defn.FlexibleTypeSymbol): Some(tp.args.head) else: `None`

        def isInstance(tp: Type)(using Context): Boolean =
            match tp:
            case FlexibleType(_): True
            case _: False

        def isTypeConstructor(tp: Type)(using Context): Boolean =
            """ Is `tp` the `<FlexibleType>` type constructor itself (possibly eta-expanded)?
                Such a type is an implementation device of explicit nulls; it must never be
                inferred as the instance of a higher-kinded type parameter.
            """
            match tp.stripTypeVar:
            case (tp: TypeRef): tp.symbol `eq` defn.FlexibleTypeSymbol
            case (tp: HKTypeLambda): isInstance(tp.resType) or isTypeConstructor(tp.resType)
            case _: False

        def make(tp: Type)(using Context): Type =
            match tp:
            case FlexibleType(hi) as tp: tp  # tp is already flexible
            case SimpleOrNull(_): tp  # tp is already nullable
            case TypeBounds(lo, hi): TypeBounds(FlexibleType.make(lo), FlexibleType.make(hi))
            case (wt: WildcardType):
                match wt.optBounds:
                case (tb: TypeBounds): WildcardType(FlexibleType.make(tb).asInstanceOf[TypeBounds])
                case _: wt
            case (tl: TypeLambda): tl
            case other: FlexibleType(tp)
    end FlexibleType

    # --- AndType/OrType ---------------------------------------------------------------

    abstract class AndOrType extends CachedGroundType, ValueType:
        def isAnd: Boolean
        def tp1: Type
        def tp2: Type

        open def derivedAndOrType(tp1: Type, tp2: Type)(using Context) =
            if ((tp1 `eq` self.tp1) and (tp2 `eq` self.tp2)): self
            else:
                match self:
                case (tp: OrType): OrType.make(tp1, tp2, tp.isSoft)
                case (tp: AndType): AndType.make(tp1, tp2, checkValid = True)

        override open def hashIsStable: Boolean = tp1.hashIsStable and tp2.hashIsStable

    abstract case class AndType(tp1: Type, tp2: Type) extends AndOrType:
        def isAnd: Boolean = True
        private var myBaseClassesPeriod: Period := Nowhere
        private var myBaseClasses: List[ClassSymbol] := uninitialized

        override def baseClasses(using Context): List[ClassSymbol] =
            """ Base classes are the merge of the operand base classes."""
            if (myBaseClassesPeriod != ctx.period):
                bcs1 = tp1.baseClasses
                bcs1set = BaseClassSet(bcs1)

                def recur(bcs2: List[ClassSymbol]): List[ClassSymbol] =
                    match bcs2:
                    case bc2 :: bcs2rest:  # common class, therefore rest is the same in both sequences
                        if bcs1set.contains(bc2): if bc2.`is`(Trait): recur(bcs2rest) else: bcs1
                        else: bc2 :: recur(bcs2rest)
                    case nil: bcs1

                myBaseClasses := recur(tp2.baseClasses)
                myBaseClassesPeriod := ctx.period
            myBaseClasses

        def derivedAndType(tp1: Type, tp2: Type)(using Context): Type =
            if ((tp1 `eq` self.tp1) and (tp2 `eq` self.tp2)): self
            else: AndType.make(tp1, tp2, checkValid = True)

        def derived_&(tp1: Type, tp2: Type)(using Context): Type =
            if ((tp1 `eq` self.tp1) and (tp2 `eq` self.tp2)): self else: tp1 & tp2

        override def computeHash(bs: Binders): Int = doHash(bs, tp1, tp2)

        override #[protected]# def iso(that: Any, bs: BinderPairs) =
            match that:
            case (that: AndType): tp1.equals(that.tp1, bs) and tp2.equals(that.tp2, bs)
            case _: False

    class CachedAndType(tp1: Type, tp2: Type) extends AndType(tp1, tp2)

    object AndType:
        def apply(tp1: Type, tp2: Type)(using Context): AndType =
            def where = i"in intersection {tp1} & {tp2}"
            expectValueTypeOrWildcard(tp1, where)
            expectValueTypeOrWildcard(tp2, where)
            unchecked(tp1, tp2)

        def balanced(tp1: Type, tp2: Type)(using Context): Type =
            def size(tp: Type): Int =
                match tp:
                case AndType(l, r): size(l) + size(r)
                case _: 1

            def iterator(tp: Type): Iterator[Type] =
                match tp:
                case AndType(l, r): iterator(l) ++ iterator(r)
                case _: Iterator.single(tp)

            def build(count: Int, it: Iterator[Type]): Type =
                if count == 1: it.next()
                else:
                    leftSize = count / 2
                    rightSize = count - leftSize
                    apply(build(leftSize, it), build(rightSize, it))

            size1 = size(tp1)
            size2 = size(tp2)
            if Math.abs(size1 - size2) <= 1: apply(tp1, tp2)
            else: build(size1 + size2, iterator(tp1) ++ iterator(tp2))

        def unchecked(tp1: Type, tp2: Type)(using Context): AndType =
            assertUnerased()
            unique(new CachedAndType(tp1, tp2))

        def make(tp1: Type, tp2: Type, checkValid: Boolean = False)(using Context): Type =
            """ Make an AndType using `op` unless clearly unnecessary (i.e. without
                going through `&`).
            """
            if ((tp1 `eq` tp2) or (tp2 `eq` defn.AnyType)): tp1
            else if (tp1 `eq` defn.AnyType): tp2
            else if (checkValid): apply(tp1, tp2)
            else: unchecked(tp1, tp2)

        def makeHk(tp1: Type, tp2: Type)(using Context): Type =
            """ Like `make`, but also supports higher-kinded types as argument"""
            TypeComparer.liftIfHK(tp1, tp2, AndType.make(_, _, checkValid = False), makeHk, _ | _)

    abstract case class OrType #[protected]# (tp1: Type, tp2: Type) extends AndOrType:
        def isAnd: Boolean = False
        def isSoft: Boolean
        private var myBaseClassesPeriod: Period := Nowhere
        private var myBaseClasses: List[ClassSymbol] := uninitialized

        override def baseClasses(using Context): List[ClassSymbol] =
            """ Base classes are the intersection of the operand base classes."""
            if (myBaseClassesPeriod != ctx.period):
                bcs1 = tp1.baseClasses
                bcs1set = BaseClassSet(bcs1)

                def recur(bcs2: List[ClassSymbol]): List[ClassSymbol] =
                    match bcs2:
                    case bc2 :: bcs2rest:
                        if bcs1set.contains(bc2): if bc2.`is`(Trait): bc2 :: recur(bcs2rest) else: bcs2
                        else: recur(bcs2rest)
                    case nil: bcs2

                myBaseClasses := recur(tp2.baseClasses)
                myBaseClassesPeriod := ctx.period
            myBaseClasses

        private var myJoin: Type := uninitialized
        private var myJoinPeriod: Period := Nowhere

        def join(using Context): Type =
            """ Replace or type by the closest non-or type above it"""
            if (myJoinPeriod != ctx.period):
                myJoin := TypeOps.orDominator(self)
                core.println(i"join of {self} == {myJoin}")
                assert(myJoin != self)
                myJoinPeriod := ctx.period
            myJoin

        private var myUnion: Type := uninitialized
        private var myUnionPeriod: Period := Nowhere

        override def widenUnionWithoutNull(using Context): Type =
            if myUnionPeriod != ctx.period:
                union =
                    TypeComparer.lub(
                        tp1.widenUnionWithoutNull,
                        tp2.widenUnionWithoutNull,
                        canConstrain = isSoft,
                        isSoft = isSoft
                    )

                myUnion :=
                    match union:
                    case (union: OrType) if isSoft: union.join
                    case _: union
                if not isProvisional: myUnionPeriod := ctx.period
            myUnion

        private var atomsRunId: RunId := NoRunId
        private var widenedRunId: RunId := NoRunId
        private var myAtoms: Atoms := uninitialized
        private var myWidened: Type := uninitialized

        private def computeAtoms()(using Context): Atoms =
            tp1n = tp1.normalized
            tp2n = tp2.normalized
            if tp1n.hasClassSymbol(defn.NothingClass): tp2.atoms
            else if tp2n.hasClassSymbol(defn.NothingClass): tp1.atoms
            else: tp1n.atoms | tp2n.atoms

        private def computeWidenSingletons()(using Context): Type =
            tp1w = tp1.widenSingletons()
            tp2w = tp2.widenSingletons()
            if ((tp1 `eq` tp1w) and (tp2 `eq` tp2w)): self else: TypeComparer.lub(tp1w, tp2w, isSoft = isSoft)

        override def atoms(using Context): Atoms =
            if atomsRunId != ctx.runId:
                myAtoms := computeAtoms()
                if not isProvisional: atomsRunId := ctx.runId
            myAtoms

        override def widenSingletons(skipSoftUnions: Boolean)(using Context): Type =
            if not isSoft or skipSoftUnions: self
            else:
                if widenedRunId != ctx.runId:
                    myWidened := computeWidenSingletons()
                    if not isProvisional: widenedRunId := ctx.runId
                myWidened

        def derivedOrType(tp1: Type, tp2: Type, soft: Boolean = isSoft)(using Context): Type =
            if ((tp1 `eq` self.tp1) and (tp2 `eq` self.tp2) and soft == isSoft): self
            else: OrType.make(tp1, tp2, soft)

        override def computeHash(bs: Binders): Int = doHash(bs, if isSoft: 0 else: 1, tp1, tp2)

        override #[protected]# def iso(that: Any, bs: BinderPairs) =
            match that:
            case (that: OrType): tp1.equals(that.tp1, bs) and tp2.equals(that.tp2, bs) and isSoft == that.isSoft
            case _: False

    class CachedOrType(tp1: Type, tp2: Type, override val isSoft: Boolean) extends OrType(tp1, tp2)

    object OrType:
        def apply(tp1: Type, tp2: Type, soft: Boolean)(using Context): OrType =
            def where = i"in union {tp1} | {tp2}"
            if not ctx.usedBestEffortTasty:
                expectValueTypeOrWildcard(tp1, where)
                expectValueTypeOrWildcard(tp2, where)
            assertUnerased()
            unique(new CachedOrType(tp1, tp2, soft))

        def balanced(tp1: Type, tp2: Type, soft: Boolean)(using Context): Type =
            def size(tp: Type): Int =
                match tp:
                case OrType(l, r) as o if o.isSoft == soft: size(l) + size(r)
                case _: 1

            def iterator(tp: Type): Iterator[Type] =
                match tp:
                case OrType(l, r) as o if o.isSoft == soft: iterator(l) ++ iterator(r)
                case _: Iterator.single(tp)

            def build(count: Int, it: Iterator[Type]): Type =
                if count == 1: it.next()
                else:
                    leftSize = count / 2
                    rightSize = count - leftSize
                    apply(build(leftSize, it), build(rightSize, it), soft)

            size1 = size(tp1)
            size2 = size(tp2)
            if Math.abs(size1 - size2) <= 1: apply(tp1, tp2, soft)
            else: build(size1 + size2, iterator(tp1) ++ iterator(tp2))

        def make(tp1: Type, tp2: Type, soft: Boolean)(using Context): Type =
            if (tp1 `eq` tp2): tp1 else: apply(tp1, tp2, soft)

        def makeHk(tp1: Type, tp2: Type)(using Context): Type =
            """ Like `make`, but also supports higher-kinded types as argument"""
            TypeComparer.liftIfHK(tp1, tp2, OrType(_, _, soft = True), makeHk, _ & _)

    def expectValueTypeOrWildcard(tp: Type, where: => String)(using Context): Unit =
        if not tp.isValueTypeOrWildcard:
            assert(not ctx.isAfterTyper, s"{tp} in {where}")  # we check correct kinds at PostTyper
            raise TypeError(em"{tp} is not a value type, cannot be used {where}")

    object OrNull:
        """ An extractor object to pattern match against a nullable union
            (including flexible types).
            e.g.

            (tp: Type) match
              case OrNull(tp1) => // tp had the form `tp1 | Null`
              case _ => // tp was not a nullable union
        """
        def apply(tp: Type)(using Context) =
            if tp.isNullType: tp else: OrType(tp, defn.NullType, soft = False)

        def unapply(tp: Type)(using Context): Option[Type] =
            tp1 = tp.stripNull()
            if tp1 `ne` tp: Some(tp1) else: `None`

    object SimpleOrNull:
        def unapply(tp: Type)(using Context): Option[Type] =
            match tp:
            case OrType(tp1, tp2) if tp1.isNullType: Some(tp2)
            case OrType(tp1, tp2) if tp2.isNullType: Some(tp1)
            case _: `None`

    # ----- ExprType and LambdaTypes -----------------------------------

    # Note: method types are cached whereas poly types are not. The reason
    # is that most poly types are cyclic via poly params,
    # and therefore two different poly types would never be equal.

    trait MethodicType extends TermType:
        """ Common base trait of MethodType, PolyType and ExprType"""
        def resType: Type

    abstract case class ExprType(resType: Type) extends CachedProxyType, MethodicType:
        """ A by-name parameter type of the form `=> T`, or the type of a method with no parameter list."""
        override def resultType(using Context): Type = resType
        override def underlying(using Context): Type = resType
        override def signature(using Context): Signature = Signature.NotAMethod

        def derivedExprType(resType: Type)(using Context): ExprType =
            if (resType `eq` self.resType): self else: ExprType(resType)

        override def computeHash(bs: Binders): Int = doHash(bs, resType)
        override def hashIsStable: Boolean = resType.hashIsStable

        # equals comes from case class; no matching override is needed

        override def iso(that: Any, bs: BinderPairs): Boolean =
            match that:
            case (that: ExprType): resType.equals(that.resType, bs)
            case _: False

    class CachedExprType(resultType: Type) extends ExprType(resultType)

    object ExprType:
        def apply(resultType: Type)(using Context): ExprType =
            assertUnerased()
            unique(new CachedExprType(resultType))

    trait LambdaType extends BindingType, TermType:
        """ The lambda type square:

              LambdaType   |   TermLambda      |   TypeLambda
              -------------+-------------------+------------------
              HKLambda     |   HKTermLambda    |   HKTypeLambda
              MethodOrPoly |   MethodType      |   PolyType
        """
        private val _self_ : {self} = self
        type ThisName <: Name
        type PInfo <: Type
        type This >: {self} <: {_: LambdaType with type PInfo = self[LambdaType].PInfo}
        type ParamRefType <: ParamRef
        def paramNames: List[ThisName]
        def paramInfos: List[PInfo]
        def resType: Type
        #[protected]# def newParamRef(n: Int): ParamRefType
        override open def resultType(using Context): Type = resType
        def isResultDependent(using Context): Boolean
        def isParamDependent(using Context): Boolean
        def isTermLambda: Boolean = isInstanceOf[TermLambda]
        def isTypeLambda: Boolean = isInstanceOf[TypeLambda]
        def isHigherKinded: Boolean = isInstanceOf[TypeProxy]
        private var myParamRefs: List[ParamRefType] | Null := None

        open def paramRefs: List[ParamRefType] =
            if myParamRefs == None:
                def recur(paramNames: List[ThisName], i: Int): List[ParamRefType] =
                    match paramNames:
                    case _ :: rest: newParamRef(i) :: recur(rest, i + 1)
                    case _: Nil

                myParamRefs := recur(paramNames, 0)
            myParamRefs.nn

        def instantiateParamInfos(argTypes: => List[Type])(using Context): List[Type] =
            """ Like `paramInfos` but substitute parameter references with the given arguments"""
            if (isParamDependent): paramInfos.mapConserve(_.substParams(self, argTypes)) else: paramInfos

        def instantiate(argTypes: => List[Type])(using Context): Type =
            """ Like `resultType` but substitute parameter references with the given arguments"""
            if (isResultDependent): resultType.substParams(self, argTypes) else: resultType

        def companion: LambdaTypeCompanion[ThisName, PInfo, This]

        open def integrate(tparams: List[ParamInfo], tp: Type)(using Context): Type =
            """ The type `[tparams := paramRefs] tp`, where `tparams` can be
                either a list of type parameter symbols or a list of lambda parameters

                @pre If `tparams` is a list of lambda parameters, then it must be the
                     full, in-order list of type parameters of some type constructor, as
                     can be obtained using `TypeApplications#typeParams`.
            """
            match (tparams: @unchecked):
            case LambdaParam(lam, _) :: _: tp.subst(lam, self)  # This is where the precondition is necessary.
            case (params: List[Symbol @unchecked]): IntegrateMap(params, paramRefs)(tp)

        private class IntegrateMap(`from`: List[Symbol], to: List[Type])(using Context) extends TypeMap:
            """ A map that replaces references to symbols in `params` by the types in
                `paramRefs`.

                It is similar to [[Substituters#subst]] but avoids reloading denotations
                of named types by overriding `derivedSelect`.

                This is needed because during integration, [[TermParamRef]]s refer to a
                [[LambdaType]] that is not yet fully constructed, in particular for wich
                `paramInfos` is `null`. In that case all [[TermParamRef]]s have
                [[NoType]] as underlying type. Reloading denotions of selections
                involving such [[TermParamRef]]s in [[NamedType#withPrefix]] could then
                result in a [[NoDenotation]], which would make later disambiguation of
                overloads impossible. See `tests/pos/annot-17242.scala` for example.
            """
            override def apply(tp: Type) =
                # Same implementation as in `SubstMap`, except the `derivedSelect` in
                # the `NamedType` case, and the default case that just calls `mapOver`.
                match tp:
                case (tp: NamedType):
                    sym = tp.symbol
                    var fs := `from`
                    var ts := to
                    while (fs.nonEmpty and ts.nonEmpty):
                        if (fs.head `eq` sym): return ts.head
                        fs := fs.tail
                        ts := ts.tail
                    if (tp.prefix `eq` NoPrefix): tp else: derivedSelect(tp, apply(tp.prefix))
                case (_: BoundType) | (_: ThisType): tp
                case _: mapOver(tp)

            override def derivedSelect(tp: NamedType, pre: Type): Type =
                if tp.prefix `eq` pre: tp
                else:
                    match pre:
                    case (ref: ParamRef) if (ref.binder `eq` _self_) and tp.symbol.exists and tp.symbol.`is`(Method):
                        NamedType(pre, tp.name, tp.denot.asSeenFrom(pre))
                    case _: tp.derivedSelect(pre)

        def derivedLambdaType(paramNames: List[ThisName] = self.paramNames, paramInfos: List[PInfo] = self.paramInfos, resType: Type = self.resType)(using Context): This =
            if ((paramNames `eq` self.paramNames) and (paramInfos `eq` self.paramInfos) and (resType `eq` self.resType)):
                self
            else: newLikeThis(paramNames, paramInfos, resType)

        open def newLikeThis(paramNames: List[ThisName], paramInfos: List[PInfo], resType: Type)(using Context): This =
            def substParams(pinfos: List[PInfo], to: This): List[PInfo] =
                match pinfos:
                case (pinfo :: rest) as pinfos:
                    pinfos.derivedCons(pinfo.subst(self, to).asInstanceOf[PInfo], substParams(rest, to))
                case nil: nil

            companion(paramNames)(x => substParams(paramInfos, x), x => resType.subst(self, x))

        #[protected]# def prefixString: String
        override open def toString: String = s"{prefixString}({paramNames}, {paramInfos}, {resType})"

    abstract class HKLambda extends CachedProxyType, LambdaType:
        override def underlying(using Context): Type = resType
        override def hashIsStable: Boolean = resType.hashIsStable and paramInfos.hashIsStable
        override def equals(that: Any): Boolean = equals(that, None)

    sealed abstract class MethodOrPoly extends UncachedGroundType, LambdaType, MethodicType:
        """ The superclass of MethodType and PolyType."""
        # Invariants:
        # (1) mySignatureRunId != NoRunId      =>  mySignature != null
        # (2) myJavaSignatureRunId != NoRunId  =>  myJavaSignature != null

        private var mySignature: Signature := uninitialized
        private var mySignatureRunId: RunId := NoRunId
        private var myJavaSignature: Signature := uninitialized
        private var myJavaSignatureRunId: RunId := NoRunId
        private var myScala2Signature: Signature := uninitialized
        private var myScala2SignatureRunId: RunId := NoRunId

        def signature(sourceLanguage: SourceLanguage)(using Context): Signature =
            """ If `isJava` is false, the Scala signature of this method. Otherwise, its Java signature.

                This distinction is needed because the same method type
                might be part of both a Java and Scala class and each language has
                different type erasure rules.

                Invariants:
                - Two distinct method overloads defined in the same _Scala_ class will
                  have distinct _Scala_ signatures.
                - Two distinct methods overloads defined in the same _Java_ class will
                  have distinct _Java_ signatures.

                @see SingleDenotation#signature
            """
            def computeSignature(using Context): Signature =
                resultSignature =
                    match resultType:
                    case (tp: MethodOrPoly): tp.signature(sourceLanguage)
                    case (tp: ExprType): tp.signature
                    case tp:
                        if tp.isRef(defn.UnitClass): Signature(Nil, defn.UnitClass.fullName.asTypeName)
                        else: Signature(tp, sourceLanguage)

                match self:
                case (tp: MethodType):
                    params =
                        if (hasErasedParams):
                            tp.paramInfos.zip(tp.paramErasureStatuses).collect:
                                case (param, isErased) if not isErased: param
                        else: tp.paramInfos

                    resultSignature.prependTermParams(params, sourceLanguage)
                case (tp: PolyType): resultSignature.prependTypeParams(tp.paramNames.length)

            match sourceLanguage:
            case SourceLanguage.Java:
                if ctx.runId != myJavaSignatureRunId:
                    myJavaSignature := computeSignature
                    if not myJavaSignature.isUnderDefined and not isProvisional: myJavaSignatureRunId := ctx.runId
                myJavaSignature
            case SourceLanguage.Scala2:
                if ctx.runId != myScala2SignatureRunId:
                    myScala2Signature := computeSignature
                    if not myScala2Signature.isUnderDefined and not isProvisional: myScala2SignatureRunId := ctx.runId
                myScala2Signature
            case SourceLanguage.Scala3:
                if ctx.runId != mySignatureRunId:
                    mySignature := computeSignature
                    if not mySignature.isUnderDefined and not isProvisional: mySignatureRunId := ctx.runId
                mySignature
        end signature

        override def signature(using Context): Signature =
            """ The Scala signature of this method. Note that two distinct Java method
                overloads may have the same Scala signature, the other overload of
                `signature` can be used to avoid ambiguity if necessary.
            """
            signature(sourceLanguage = SourceLanguage.Scala3)

        override def hashCode: Int = System.identityHashCode(self)
        override def equals(that: Any): Boolean = equals(that, None)

        override def iso(that: Any, bs: BinderPairs): Boolean =
            match that:
            case (that: MethodOrPoly):
                paramNames.eqElements(that.paramNames) and companion.eq(that.companion) and:
                    bs1 = new SomeBinderPairs(self, that, bs)
                    paramInfos.equalElements(that.paramInfos, bs1) and resType.equals(that.resType, bs1)
            case _: False

    trait TermLambda extends LambdaType:
        private val thisLambdaType: {self} = self
        from .DepStatus import *
        type ThisName = TermName
        type PInfo = Type
        type This >: {self} <: TermLambda
        type ParamRefType = TermParamRef

        override open def resultType(using Context): Type =  # dealias all false dependencies
            if (dependencyStatus == FalseDeps):
                object dealiasMap extends TypeMap, IdentityCaptRefMap:
                    def apply(tp: Type) =
                        match tp:
                        case TypeRef(pre, _) as tp:
                            match tp.info:
                            case TypeAlias(alias) if depStatus(NoDeps, pre, forParams = False) == TrueDeps: apply(alias)
                            case _: mapOver(tp)
                        case _: mapOver(tp)

                dealiasMap(resType)
            else: resType

        private var myDependencyStatus: DependencyStatus := Unknown
        private var myParamDependencyStatus: DependencyStatus := Unknown

        private def depStatus(initial: DependencyStatus, tp: Type, forParams: Boolean)(using Context): DependencyStatus =
            class DepAcc extends TypeAccumulator[DependencyStatus]:
                def apply(status: DependencyStatus, tp: Type) = compute(status, tp, self)

            def combine(x: DependencyStatus, y: DependencyStatus) =
                status = (x & StatusMask) `max` (y & StatusMask)
                provisional = (x | y) & Provisional
                (if status == TrueDeps: status else: status | provisional).toByte

            def compute(status: DependencyStatus, tp: Type, theAcc: TypeAccumulator[DependencyStatus] | Null): DependencyStatus =
                def applyPrefix(tp: NamedType) =  # Note: a type ref with static symbol can still be dependent since the symbol might be refined in the enclosing type. See pos/15331.scala.
                    if tp.isInstanceOf[SingletonType] and tp.currentSymbol.isStatic: status
                    else: compute(status, tp.prefix, theAcc)

                if status == TrueDeps: status
                else:
                    match tp:
                    case (tp: TypeRef):
                        status1 = applyPrefix(tp)
                        match tp.info:  # follow type alias to avoid dependency
                        case TypeAlias(alias) if status1 == TrueDeps: combine(compute(status, alias, theAcc), FalseDeps)
                        case _: status1
                    case (tp: TermRef): applyPrefix(tp)
                    case (tp: AppliedType): tp.fold(status, compute(_, _, theAcc))
                    case (tp: TypeVar) if not tp.isInstantiated: combine(status, Provisional)
                    case (tp: TermParamRef) if tp.binder `eq` thisLambdaType: TrueDeps
                    case (tp: AnnotatedType):
                        match tp:
                        case CapturingType(parent, refs):
                            status1 =
                                (compute(status, parent, theAcc) /: refs.elems): (s, ref) =>
                                    match ref:
                                    case (tp: TermParamRef) if tp.binder `eq` thisLambdaType: combine(s, TrueDeps)
                                    case tp: combine(s, compute(status, tp.coreType, theAcc))

                            if refs.isConst or forParams: status1 else: combine(status1, Provisional)  # We assume capture set variables in parameters don't generate param dependencies
                        case _:
                            if tp.annot.refersToParamOf(thisLambdaType): TrueDeps else: compute(status, tp.parent, theAcc)
                    case (_: ThisType) | (_: BoundType) | NoPrefix: status
                    case (t: LazyRef): if t.completed: compute(status, t.ref, theAcc) else: Unknown
                    case _: (if theAcc != None: theAcc else: DepAcc()).foldOver(status, tp)

            compute(initial, tp, None)
        end depStatus

        private def dependencyStatus(using Context): DependencyStatus =
            """ The dependency status of this method. Some examples:

                  class C extends { type S; type T = String }
                  def f(x: C)(y: Boolean)   // dependencyStatus = NoDeps
                  def f(x: C)(y: x.S)       // dependencyStatus = TrueDeps
                  def f(x: C)(y: x.T)       // dependencyStatus = FalseDeps, i.e.
                                            // dependency can be eliminated by dealiasing.
            """
            if (myDependencyStatus != Unknown): myDependencyStatus
            else:
                result = depStatus(NoDeps, resType, forParams = False)
                if ((result & Provisional) == 0): myDependencyStatus := result
                (result & StatusMask).toByte

        private def paramDependencyStatus(using Context): DependencyStatus =
            """ The parameter dependency status of this method. Analogous to `dependencyStatus`,
                but tracking dependencies in same parameter list.
            """
            if (myParamDependencyStatus != Unknown): myParamDependencyStatus
            else:
                result =
                    if (paramInfos.isEmpty): NoDeps
                    else: paramInfos.tail.foldLeft(NoDeps)(depStatus(_, _, forParams = True))

                if ((result & Provisional) == 0): myParamDependencyStatus := result
                (result & StatusMask).toByte

        open def isResultDependent(using Context): Boolean =
            """ Does result type contain references to parameters of this method type,
                which cannot be eliminated by de-aliasing?
            """
            dependencyStatus == TrueDeps

        open def isParamDependent(using Context): Boolean =
            """ Does one of the parameter types contain references to earlier parameters
                of this method type which cannot be eliminated by de-aliasing?
            """
            paramDependencyStatus == TrueDeps

        open def looksResultDependent(using Context): Boolean =
            """ Like isResultDependent, but without attempt to eliminate dependencies with de-aliasing"""
            (dependencyStatus & StatusMask) != NoDeps

        open def looksParamDependent(using Context): Boolean =
            """ Like isParamDependent, but without attempt to eliminate dependencies with de-aliasing"""
            (paramDependencyStatus & StatusMask) != NoDeps

        open def newParamRef(n: Int): TermParamRef = new TermParamRefImpl(self, n)

        open def nonDependentResultApprox(using Context): Type =
            """ The least supertype of `resultType` that does not contain parameter dependencies"""
            if isResultDependent:
                object dropDependencies extends ApproximatingTypeMap:
                    def apply(tp: Type) =
                        match tp:
                        case TermParamRef(`thisLambdaType`, _) as tp:
                            range(defn.NothingType, atVariance(1)(apply(tp.underlying)))
                        case CapturingType(_, _): mapOver(tp)
                        case AnnotatedType(parent, ann) if ann.refersToParamOf(thisLambdaType):
                            parent1 = mapOver(parent)
                            if ann.symbol.isRetainsLike:
                                range(
                                    AnnotatedType(parent1, RetainingAnnotation(defn.RetainsAnnot, defn.NothingType)),
                                    AnnotatedType(parent1, RetainingAnnotation(defn.RetainsCapAnnot))
                                )
                            else: parent1
                        case _: mapOver(tp)

                dropDependencies(resultType)
            else: resultType

        open def allParamNamesSynthetic =
            """ Are all parameter names synthetic?"""
            paramNames.zipWithIndex.forall((name, i) => name == nme.syntheticParamName(i))

    abstract case class MethodType(paramNames: List[TermName])(paramInfosExp: MethodType => List[Type], resultTypeExp: MethodType => Type) extends MethodOrPoly, TermLambda, NarrowCached:
        private val thisMethodType: {self} = self
        type This = MethodType
        val paramInfos: List[Type] = paramInfosExp(self: @unchecked)
        val resType: Type = resultTypeExp(self: @unchecked)
        assert(resType.exists)
        def companion: MethodTypeCompanion
        override def isImplicitMethod: Boolean = companion.eq(ImplicitMethodType) or isContextualMethod

        override def hasErasedParams(using Context): Boolean =
            paramInfos.exists(p => p.hasAnnotation(defn.ErasedParamAnnot))

        override def isContextualMethod: Boolean = companion.eq(ContextualMethodType)

        def paramErasureStatuses(using Context): List[Boolean] =
            paramInfos.map(p => p.hasAnnotation(defn.ErasedParamAnnot))

        def nonErasedParamCount(using Context): Int =
            paramInfos.count(p => not p.hasAnnotation(defn.ErasedParamAnnot))

        #[protected]# def prefixString: String = companion.prefixString

    # Actually.. not cached.  MethodOrPoly are `UncachedGroundType`s.
    class CachedMethodType(paramNames: List[TermName])(paramInfosExp: MethodType => List[Type], resultTypeExp: MethodType => Type, val companion: MethodTypeCompanion) extends MethodType(paramNames)(paramInfosExp, resultTypeExp)

    abstract class LambdaTypeCompanion[N <: Name, PInfo <: Type, LT <: LambdaType]:
        def syntheticParamName(n: Int): N
        @sharable private val memoizedNames = mutable.Map.empty[Int, List[N]]

        open def syntheticParamNames(n: Int): List[N] =
            synchronized(memoizedNames.getOrElseUpdate(n, (0 `until` n).map(syntheticParamName).toList))

        def apply(paramNames: List[N])(paramInfosExp: LT => List[PInfo], resultTypeExp: LT => Type)(using Context): LT

        open def apply(paramNames: List[N], paramInfos: List[PInfo], resultType: Type)(using Context): LT =
            apply(paramNames)(_ => paramInfos, _ => resultType)

        open def apply(paramInfos: List[PInfo])(resultTypeExp: LT => Type)(using Context): LT =
            apply(syntheticParamNames(paramInfos.length))(_ => paramInfos, resultTypeExp)

        open def apply(paramInfos: List[PInfo], resultType: Type)(using Context): LT =
            apply(syntheticParamNames(paramInfos.length), paramInfos, resultType)

        #[protected]# def toPInfo(tp: Type)(using Context): PInfo

        open def fromParams[PI <: ParamInfo.Of[N]](params: List[PI], resultType: Type)(using Context): Type =
            if (params.isEmpty): resultType
            else:
                apply(params.map(_.paramName))(
                    tl => params.map(param => toPInfo(tl.integrate(params, param.paramInfo))),
                    tl => tl.integrate(params, resultType)
                )

    abstract class TermLambdaCompanion[LT <: TermLambda] extends LambdaTypeCompanion[TermName, Type, LT]:
        open def toPInfo(tp: Type)(using Context): Type = tp
        open def syntheticParamName(n: Int): TermName = nme.syntheticParamName(n)

    abstract class TypeLambdaCompanion[LT <: TypeLambda] extends LambdaTypeCompanion[TypeName, TypeBounds, LT]:
        open def toPInfo(tp: Type)(using Context): TypeBounds =
            match (tp: @unchecked):
            case (tp: TypeBounds): tp
            case (tp: ErrorType): TypeAlias(tp)

        open def syntheticParamName(n: Int): TypeName = tpnme.syntheticTypeParamName(n)

    abstract class MethodTypeCompanion(open val prefixString: String) extends TermLambdaCompanion[MethodType]:
        private val _self_ : {self} = self

        open def fromSymbols(params: List[Symbol], resultType: Type)(using Context): MethodType =
            " Produce method type from parameter symbols, with special mappings for repeated\n and inline parameters:\n  - replace `@repeated` annotations on Seq or Array types by <repeated> types\n  - map into annotations to \\$into annotations\n  - add `@inlineParam` to inline parameters\n  - add `@erasedParam` to erased parameters\n  - map `T @\\$into` types to `into[T]`"
            apply(params.map(_.name.asTermName))(
                tl => params.map(p => tl.integrate(params, adaptParamInfo(p))),
                tl => tl.integrate(params, resultType)
            )

        open def adaptParamInfo(param: Symbol, pinfo: Type)(using Context): Type =
            """ Adapt info of parameter symbol to be integrated into corresponding MethodType
                using the scheme described in `fromSymbols`.
            """
            def addAnnotation(tp: Type, cls: ClassSymbol, param: Symbol): Type =
                match tp:
                case ExprType(resType): ExprType(addAnnotation(resType, cls, param))
                case _: AnnotatedType(tp, Annotation(cls, param.span))

            var paramType := TypeOps.revealInto(pinfo).annotatedToRepeated
            if param.`is`(Inline): paramType := addAnnotation(paramType, defn.InlineParamAnnot, param)
            if param.`is`(Erased): paramType := addAnnotation(paramType, defn.ErasedParamAnnot, param)
            # Copy `@use` and `@consume` annotations from parameter symbols to the type.
            if param.hasAnnotation(defn.ConsumeAnnot):
                paramType := addAnnotation(paramType, defn.ConsumeAnnot, param)
            paramType

        open def adaptParamInfo(param: Symbol)(using Context): Type = adaptParamInfo(param, param.info)

        open def apply(paramNames: List[TermName])(paramInfosExp: MethodType => List[Type], resultTypeExp: MethodType => Type)(using Context): MethodType =
            checkValid(unique(new CachedMethodType(paramNames)(paramInfosExp, resultTypeExp, _self_)))

        open def checkValid(mt: MethodType)(using Context): {mt} =
            if (Config.checkMethodTypes):
                for (paramInfo, idx) in mt.paramInfos.zipWithIndex:
                    paramInfo.foreachPart:
                        case TermParamRef(`mt`, j): assert(j < idx, mt)
                        case _: ()
            mt

        open def checkValid2(mt: MethodType)(using Context): {mt} =
            """ Not safe to use in general: Check that all references to an enclosing
                TermParamRef name point to that TermParamRef
            """
            var t :=
                new TypeTraverser:
                    val ps = mt.paramNames.zip(mt.paramRefs).toMap

                    def traverse(t: Type) =
                        match t:
                        case CapturingType(p, refs):
                            def checkRefs(refs: CaptureSet) =
                                for elem in refs.elems:
                                    match elem:
                                    case (elem: TermParamRef):
                                        elemName = elem.binder.paramNames(elem.paramNum)
                                        #assert(elemName.toString != "f")
                                        match ps.get(elemName):
                                        case Some(elemRef): assert(elemRef `eq` elem, i"bad {mt}")
                                        case _: ()
                                    case ResultCap(binder: MethodType) if binder `ne` mt:
                                        assert(binder.paramNames.toList != mt.paramNames.toList, i"bad {mt}")
                                    case _: ()

                            checkRefs(refs)
                            traverse(p)
                        case _: traverseChildren(t)

            t.traverse(mt.resType)
            mt

    object MethodType extends MethodTypeCompanion("MethodType"):
        def companion(isContextual: Boolean = False, isImplicit: Boolean = False): MethodTypeCompanion =
            if (isContextual): ContextualMethodType
            else if (isImplicit): ImplicitMethodType
            else: MethodType

    object ContextualMethodType extends MethodTypeCompanion("ContextualMethodType")
    object ImplicitMethodType extends MethodTypeCompanion("ImplicitMethodType")

    object MethodTpe:
        """ A ternary extractor for MethodType"""
        def unapply(mt: MethodType)(using Context): Some[(List[TermName], List[Type], Type)] =
            Some((mt.paramNames, mt.paramInfos, mt.resultType))

    trait TypeLambda extends LambdaType:
        type ThisName = TypeName
        type PInfo = TypeBounds
        type This >: {self} <: TypeLambda
        type ParamRefType = TypeParamRef
        open def isResultDependent(using Context): Boolean = True
        open def isParamDependent(using Context): Boolean = True
        open def newParamRef(n: Int): TypeParamRef = new TypeParamRefImpl(self, n)

        @threadUnsafe open lazy val typeParams: List[LambdaParam] =
            paramNames.indices.toList.map(new LambdaParam(self, _))

        open def derivedLambdaAbstraction(paramNames: List[TypeName], paramInfos: List[TypeBounds], resType: Type)(using Context): Type =
            match resType:
            case (resType: AliasingBounds):
                resType.derivedAlias(newLikeThis(paramNames, paramInfos, resType.alias))
            case TypeBounds(lo, hi) as resType:
                resType.derivedTypeBounds(
                    if (lo.isRef(defn.NothingClass)): lo else: newLikeThis(paramNames, paramInfos, lo),
                    newLikeThis(paramNames, paramInfos, hi)
                )
            case _: derivedLambdaType(paramNames, paramInfos, resType)

    open class HKTypeLambda(open val paramNames: List[TypeName], @constructorOnly variances: List[Variance])(paramInfosExp: HKTypeLambda => List[TypeBounds], resultTypeExp: HKTypeLambda => Type) extends HKLambda, TypeLambda:
        """ A type lambda of the form `[X_0 B_0, ..., X_n B_n] => T`

            @param  paramNames      The names `X_0`, ..., `X_n`
            @param  paramInfosExp  A function that, given the polytype itself, returns the
                                    parameter bounds `B_1`, ..., `B_n`
            @param  resultTypeExp   A function that, given the polytype itself, returns the
                                    result type `T`.
            @param  variances       The variances of the type parameters, if the type lambda
                                    carries variances, i.e. it is a bound of an abstract type
                                    or the rhs of a match alias or opaque alias. The parameter
                                    is Nil for all other lambdas.

            Variances are stored in the `typeParams` list of the lambda.
        """
        type This = HKTypeLambda
        open def companion: {HKTypeLambda} = HKTypeLambda
        open val paramInfos: List[TypeBounds] = paramInfosExp(self: @unchecked)
        open val resType: Type = resultTypeExp(self: @unchecked)

        private def setVariances(tparams: List[LambdaParam], vs: List[Variance]): Unit =
            if tparams.nonEmpty:
                tparams.head.declaredVariance := vs.head
                setVariances(tparams.tail, vs.tail)

        override open val isDeclaredVarianceLambda = variances.nonEmpty
        if isDeclaredVarianceLambda: setVariances(typeParams, variances)

        open def declaredVariances =
            if isDeclaredVarianceLambda: typeParams.map(_.declaredVariance) else: Nil

        override open def computeHash(bs: Binders): Int =
            doHash(new SomeBinders(self, bs), declaredVariances ::: paramNames, resType, paramInfos)

        override def iso(that: Any, bs: BinderPairs): Boolean =
            match that:
            case (that: HKTypeLambda):
                paramNames.eqElements(that.paramNames) and isDeclaredVarianceLambda == that.isDeclaredVarianceLambda and (not isDeclaredVarianceLambda or typeParams.corresponds(that.typeParams)((x, y) => x.declaredVariance == y.declaredVariance)) and:
                    bs1 = new SomeBinderPairs(self, that, bs)
                    # `paramInfos` and `resType` might still be uninstantiated at this point
                    (paramInfos: List[TypeBounds] | Null) != None and (resType: Type | Null) != None and paramInfos.equalElements(that.paramInfos, bs1)
                    and resType.equals(that.resType, bs1)
            case _: False

        override open def newLikeThis(paramNames: List[ThisName], paramInfos: List[PInfo], resType: Type)(using Context): This =
            newLikeThis(paramNames, declaredVariances, paramInfos, resType)

        open def newLikeThis(paramNames: List[ThisName], variances: List[Variance], paramInfos: List[PInfo], resType: Type)(using Context): This =
            HKTypeLambda(paramNames, variances)(
                x => paramInfos.mapConserve(_.subst(self, x).asInstanceOf[PInfo]),
                x => resType.subst(self, x)
            )

        open def withVariances(variances: List[Variance])(using Context): This =
            newLikeThis(paramNames, variances, paramInfos, resType)

        #[protected]# open def prefixString: String = "HKTypeLambda"

        override def toString: String =
            if isDeclaredVarianceLambda:
                s"HKTypeLambda({paramNames}, {paramInfos}, {resType}, {declaredVariances.map(_.flagsString)})"
            else: super.toString

        assert(resType.isInstanceOf[TermType], self)
        assert(paramNames.nonEmpty)

    open class PolyType(open val paramNames: List[TypeName])(paramInfosExp: PolyType => List[TypeBounds], resultTypeExp: PolyType => Type) extends MethodOrPoly, TypeLambda:
        """ The type of a polymorphic method. It has the same form as HKTypeLambda,
            except it applies to terms and parameters do not have variances.
        """
        type This = PolyType
        open def companion: {PolyType} = PolyType
        open val paramInfos: List[TypeBounds] = paramInfosExp(self: @unchecked)
        open val resType: Type = resultTypeExp(self: @unchecked)
        assert(resType.isInstanceOf[TermType], self)
        assert(paramNames.nonEmpty)
        override open def isContextualMethod = resType.isContextualMethod
        override open def isImplicitMethod = resType.isImplicitMethod

        open def flatten(using Context): PolyType =
            """ Merge nested polytypes into one polytype. nested polytypes are normally not supported
                but can arise as temporary data structures.
            """
            match resType:
            case (that: PolyType):
                shiftedSubst =
                    (x: PolyType) =>
                        new TypeMap:
                            def apply(t: Type) =
                                match t:
                                case TypeParamRef(`that`, n): x.paramRefs(n + paramNames.length)
                                case t: mapOver(t)

                PolyType(paramNames ++ that.paramNames)(
                    x => self.paramInfos.mapConserve(_.subst(self, x).bounds) ++ that.paramInfos.mapConserve(shiftedSubst(x)(_).bounds),
                    x => shiftedSubst(x)(that.resultType).subst(self, x)
                )
            case _: self

        #[protected]# open def prefixString: String = "PolyType"

    object HKTypeLambda extends TypeLambdaCompanion[HKTypeLambda]:
        def apply(paramNames: List[TypeName])(paramInfosExp: HKTypeLambda => List[TypeBounds], resultTypeExp: HKTypeLambda => Type)(using Context): HKTypeLambda =
            apply(paramNames, Nil)(paramInfosExp, resultTypeExp)

        def apply(paramNames: List[TypeName], variances: List[Variance])(paramInfosExp: HKTypeLambda => List[TypeBounds], resultTypeExp: HKTypeLambda => Type)(using Context): HKTypeLambda =
            unique(new HKTypeLambda(paramNames, variances)(paramInfosExp, resultTypeExp))

        def unapply(tl: HKTypeLambda): Some[(List[LambdaParam], Type)] = Some((tl.typeParams, tl.resType))

        def any(n: Int)(using Context): HKTypeLambda =
            apply(syntheticParamNames(n))(pt => List.fill(n)(TypeBounds.empty), pt => defn.AnyType)

        override def fromParams[PI <: ParamInfo.Of[TypeName]](params: List[PI], resultType: Type)(using Context): Type =
            match resultType:
            case (bounds: TypeBounds): boundsFromParams(params, bounds)
            case _: super.fromParams(params, resultType)

        def boundsFromParams[PI <: ParamInfo.Of[TypeName]](params: List[PI], bounds: TypeBounds)(using Context): TypeBounds =
            """ Distributes Lambda inside type bounds. Examples:

                {{{
                    type T[X] = U        becomes    type T = [X] =>> U
                    type T[X] <: U       becomes    type T >: Nothing <: ([X] =>> U)
                    type T[X] >: L <: U  becomes    type T >: ([X] =>> L) <: ([X] =>> U)
                }}}

                The variances of regular TypeBounds types, as well as of match aliases
                and of opaque aliases are always determined from the given parameters
                `params`. The variances of other type aliases are determined from
                the given parameters only if one of these parameters carries a `+`
                or `-` variance annotation. Type aliases without variance annotation
                are treated structurally. That is, their parameter variances are
                determined by how the parameter(s) appear in the result type.

                Examples:

                {{{
                  type T[X] >: A              // X is invariant
                  type T[X] <: List[X]        // X is invariant
                  type T[X] = List[X]         // X is covariant (determined structurally)
                  opaque type T[X] = List[X]  // X is invariant
                  opaque type T[+X] = List[X] // X is covariant
                  type T[A, B] = A => B       // A is contravariant, B is covariant (determined structurally)
                  type T[A, +B] = A => B      // A is invariant, B is covariant
                }}}
            """
            def expand(tp: Type, useVariances: Boolean) =
                if params.nonEmpty and useVariances:
                    apply(params.map(_.paramName), params.map(_.paramVariance))(
                        tl => params.map(param => toPInfo(tl.integrate(params, param.paramInfo))),
                        tl => tl.integrate(params, tp)
                    )
                else: super.fromParams(params, tp)

            def isOpaqueAlias =
                match params:
                case (param: Symbol) :: _: param.owner.`is`(Opaque)
                case _: False

            match bounds:
            case (bounds: MatchAlias): bounds.derivedAlias(expand(bounds.alias, True))
            case (bounds: TypeAlias):
                bounds.derivedAlias:
                    expand(bounds.alias, isOpaqueAlias or params.exists(not _.paramVariance.isEmpty))
            case TypeBounds(lo, hi):
                bounds.derivedTypeBounds(
                    if lo.isRef(defn.NothingClass): lo else: expand(lo, True),
                    expand(hi, True)
                )

    object PolyType extends TypeLambdaCompanion[PolyType]:
        def apply(paramNames: List[TypeName])(paramInfosExp: PolyType => List[TypeBounds], resultTypeExp: PolyType => Type)(using Context): PolyType =
            unique(new PolyType(paramNames)(paramInfosExp, resultTypeExp))

        def unapply(tl: PolyType): Some[(List[LambdaParam], Type)] = Some((tl.typeParams, tl.resType))

    private object DepStatus:
        type DependencyStatus = Byte
        val Unknown: DependencyStatus = 0  # not yet computed
        val NoDeps: DependencyStatus = 1  # no dependent parameters found
        val FalseDeps: DependencyStatus = 2  # all dependent parameters are prefixes of non-depended alias types
        val TrueDeps: DependencyStatus = 3  # some truly dependent parameters exist
        val StatusMask: DependencyStatus = 7  # the bits indicating actual dependency status
        val Provisional: DependencyStatus = 8  # set if dependency status can still change due to type variable instantiations

    # ----- Type application: LambdaParam, AppliedType ---------------------

    case class LambdaParam(tl: TypeLambda, n: Int) extends ParamInfo, printing.Showable:
        """ The parameter of a type lambda"""
        type ThisName = TypeName
        def isTypeParam(using Context): Boolean = tl.paramNames.head.isTypeName
        def paramName(using Context): tl.ThisName = tl.paramNames(n)
        def paramInfo(using Context): tl.PInfo = tl.paramInfos(n)
        def paramInfoAsSeenFrom(pre: Type)(using Context): tl.PInfo = paramInfo
        def paramInfoOrCompleter(using Context): Type = paramInfo
        def paramRef(using Context): Type = tl.paramRefs(n)
        private var myVariance: FlagSet := UndefinedFlags

        def storedVariance_=(v: Variance): Unit =
            """ Low level setter, only called from Variances.setStructuralVariances"""
            myVariance := v

        def storedVariance: Variance =
            """ Low level getter, only called from Variances.setStructuralVariances"""
            myVariance

        def declaredVariance_=(v: Variance): Unit =
            """ Set the declared variance of this parameter.
                @pre the containing lambda is a isDeclaredVarianceLambda
            """
            assert(tl.isDeclaredVarianceLambda)
            assert(myVariance == UndefinedFlags)
            myVariance := v

        def declaredVariance: Variance =
            """ The declared variance of this parameter.
                @pre the containing lambda is a isDeclaredVarianceLambda
            """
            assert(tl.isDeclaredVarianceLambda)
            assert(myVariance != UndefinedFlags)
            myVariance

        def paramVariance(using Context): Variance =
            """ The declared or structural variance of this parameter."""
            if myVariance == UndefinedFlags:
                match tl:
                case (tl: HKTypeLambda): setStructuralVariances(tl)
                case _: myVariance := Invariant
            myVariance

        def toText(printer: Printer): Text = printer.toText(self)

    abstract case class AppliedType(tycon: Type, args: List[Type]) extends CachedProxyType, ValueType:
        """ A type application `C[T_1, ..., T_n]`"""
        private var validSuper: Period := Nowhere
        private var cachedSuper: Type := uninitialized
        # Boolean caches: 0 = uninitialized, -1 = false, 1 = true
        private var myStableHash: Byte := 0
        private var myGround: Byte := 0
        private var myisStableRunId: RunId := NoRunId
        private var myIsStable: Boolean := uninitialized
        private var myEvalRunId: RunId := NoRunId
        private var myEvalued: Type := uninitialized
        private var validUnderlyingNormalizable: Period := Nowhere
        private var cachedUnderlyingNormalizable: Type := uninitialized

        def isGround(acc: TypeAccumulator[Boolean])(using Context): Boolean =
            if myGround == 0: myGround := if acc.foldOver(True, self): 1 else: -1
            myGround > 0

        private[Types] def cachedIsStable(using Context): Boolean =
            # We need to invalidate the cache when the run changes because the case
            # `TermRef` of `Type#isStable` reads denotations, which depend on the
            # run. See docs/_docs/internals/periods.md for more information. We do
            # not need to check the phase because once a type is not provisional, its
            # stability should not change anymore.
            if myisStableRunId != ctx.runId:
                val res: Boolean = computeIsStable
                # We don't cache if the type is provisional because `Type#isStable`
                # calls `Type#stripTypeVar` which might return different results later.
                if not isProvisional:
                    myisStableRunId := ctx.runId
                    myIsStable := res
                res
            else: myIsStable

        private def computeIsStable(using Context): Boolean =
            match tycon:
            case (tycon: TypeRef) if defn.isCompiletimeAppliedType(tycon.symbol) and args.forall(_.isStable):
                True
            case _: False

        override def underlying(using Context): Type = tycon

        override def superType(using Context): Type =
            if ctx.period != validSuper:
                var superIsProvisional := tycon.isProvisional
                cachedSuper :=
                    match tycon:
                    case (tycon: HKTypeLambda): defn.AnyType
                    case (tycon: TypeRef) if tycon.symbol.isClass: tycon
                    case (tycon: TypeProxy):
                        superIsProvisional ||= args.exists(_.isProvisional)
                        # applyIfParameterized may perform eta-reduction leading to different
                        # variance annotations depending on the instantiation of type params
                        # see tests/pos/typeclass-encoding3b.scala:348 for an example
                        tycon.superType.applyIfParameterized(args)
                    case _: defn.AnyType
                validSuper := if superIsProvisional: Nowhere else: ctx.period
            cachedSuper

        override def translucentSuperType(using Context): Type =
            match tycon:
            case (tycon: TypeRef) if tycon.symbol.isOpaqueAlias:
                tycon.translucentSuperType.applyIfParameterized(args)
            case _: tryNormalize.orElse(superType)

        inline def map(inline op: Type => Type)(using Context) =
            def mapArgs(args: List[Type]): List[Type] =
                match args:
                case (arg :: rest) as args: args.derivedCons(op(arg), mapArgs(rest))
                case nil: nil

            derivedAppliedType(op(tycon), mapArgs(args))

        inline def fold[T](x: T, inline op: (T, Type) => T)(using Context): T =
            def foldArgs(x: T, args: List[Type]): T =
                match args:
                case arg :: rest: foldArgs(op(x, arg), rest)
                case nil: x

            foldArgs(op(x, tycon), args)

        override def underlyingNormalizable(using Context): Type =
            """ Exists if the tycon is a TypeRef of an alias with an underlying match type,
                or a compiletime applied type. Anything else should have already been
                reduced in `appliedTo` by the TypeAssigner. This may reduce several
                HKTypeLambda applications before the underlying normalizable type is reached.
            """
            if ctx.period != validUnderlyingNormalizable:
                match tycon:
                case (tycon: TypeRef) if defn.isCompiletimeAppliedType(tycon.symbol):
                    cachedUnderlyingNormalizable := self
                    validUnderlyingNormalizable := ctx.period
                case _:
                    cachedUnderlyingNormalizable := superType.underlyingNormalizable
                    validUnderlyingNormalizable := validSuper
            cachedUnderlyingNormalizable

        override def tryNormalize(using Context): Type =
            if isMatchAlias and MatchTypeTrace.isRecording:
                ctx.handleRecursive("try to normalize", superType):
                    MatchTypeTrace.recurseWith(self)(superType.tryNormalize)
            else: super.tryNormalize

        def isUnreducibleWild(using Context): Boolean =
            """ Is this an unreducible application to wildcard arguments?
                This is the case if tycon is higher-kinded. This means
                it is a subtype of a hk-lambda, but not a match alias.
                (normal parameterized aliases are removed in `appliedTo`).
                Applications of higher-kinded type constructors to wildcard arguments
                are equivalent to existential types, which are not supported.
            """
            tycon.isLambdaSub and hasWildcardArg and not isMatchAlias
            and not (args.sizeIs == 1 and defn.isCompiletime_S(tycon.typeSymbol))
        # S is a pseudo Match Alias

        def tryCompiletimeConstantFold(using Context): Type =
            if myEvalRunId == ctx.runId: myEvalued
            else:
                res = TypeEval.tryCompiletimeConstantFold(self)
                if not isProvisional:
                    myEvalRunId := ctx.runId
                    myEvalued := res
                res

        def lowerBound(using Context): Type =
            match tycon.stripTypeVar:
            case (tycon: TypeRef):
                match tycon.info:
                case TypeBounds(lo, hi): if (lo `eq` hi): superType else: lo.applyIfParameterized(args)  # optimization, can profit from caching in this case
                case _: NoType
            case (tycon: AppliedType): tycon.lowerBound.applyIfParameterized(args)
            case _: NoType

        def tyconTypeParams(using Context): List[ParamInfo] =
            tparams = tycon.typeParams
            if (tparams.isEmpty): HKTypeLambda.any(args.length).typeParams else: tparams

        def hasWildcardArg(using Context): Boolean = args.exists(isBounds)

        def derivedAppliedType(tycon: Type, args: List[Type])(using Context): Type =
            if ((tycon `eq` self.tycon) and (args `eq` self.args)): self else: tycon.appliedTo(args)

        override def computeHash(bs: Binders): Int = doHash(bs, tycon, args)

        override def hashIsStable: Boolean =
            if (myStableHash == 0): myStableHash := if (tycon.hashIsStable and args.hashIsStable): 1 else: -1
            myStableHash > 0

        override def iso(that: Any, bs: BinderPairs): Boolean =
            match that:
            case (that: AppliedType): tycon.equals(that.tycon, bs) and args.equalElements(that.args, bs)
            case _: False

    class CachedAppliedType(tycon: Type, args: List[Type], hc: Int) extends AppliedType(tycon, args):
        myHash := hc

    object AppliedType:
        def apply(tycon: Type, args: List[Type])(using Context): AppliedType =
            assertUnerased()
            ctx.base.uniqueAppliedTypes.enterIfNew(tycon, args)

    # ----- BoundTypes: ParamRef, RecThis ----------------------------------------

    abstract class BoundType extends CachedProxyType, ValueType:
        type BT <: Type
        val binder: BT
        def copyBoundType(bt: BT): Type
        override open def hashIsStable: Boolean = False

    abstract class ParamRef extends BoundType, CoreCapability:
        type BT <: LambdaType
        def paramNum: Int
        open def paramName: binder.ThisName = binder.paramNames(paramNum)
        open def paramInfo: binder.PInfo = binder.paramInfos(paramNum)

        override open def underlying(using Context): Type =
            # This can be called while we're initializing `binder.paramInfos`, at which point it's null
            val infos: List[Type] | Null = binder.paramInfos
            if (infos == None): NoType else: infos(paramNum)

        override open def computeHash(bs: Binders): Int = doHash(paramNum, binder.identityHash(bs))
        override open def equals(that: Any): Boolean = equals(that, None)

        override open def iso(that: Any, bs: BinderPairs): Boolean =
            match that:
            case (that: ParamRef): paramNum == that.paramNum and binder.equalBinder(that.binder, bs)
            case _: False

        #[protected]# def kindString: String

        override open def toString: String =
            try: s"{kindString}ParamRef({paramName})"
            except IndexOutOfBoundsException as ex: s"ParamRef(<bad index: {paramNum}>)"

    abstract case class TermParamRef(binder: TermLambda, paramNum: Int) extends ParamRef, SingletonType, ObjectCapability:
        """ Only created in `binder.paramRefs`. Use `binder.paramRefs(paramNum)` to
            refer to `TermParamRef(binder, paramNum)`.
        """
        type BT = TermLambda
        def kindString: String = "Term"
        def copyBoundType(bt: BT): Type = bt.paramRefs(paramNum)

    private class TermParamRefImpl(binder: TermLambda, paramNum: Int) extends TermParamRef(binder, paramNum)

    abstract case class TypeParamRef(binder: TypeLambda, paramNum: Int) extends ParamRef, SetCapability:
        """ Only created in `binder.paramRefs`. Use `binder.paramRefs(paramNum)` to
            refer to `TypeParamRef(binder, paramNum)`.
        """
        type BT = TypeLambda
        def kindString: String = "Type"
        def copyBoundType(bt: BT): Type = bt.paramRefs(paramNum)

        override def occursIn(that: Type)(using Context): Boolean =
            not that.isGround and super.occursIn(that)
        """ Optimized version of occursIn, avoid quadratic blowup when solving
            constraints over large ground types.
        """

        def occursIn(bound: Type, fromBelow: Boolean)(using Context): Boolean =
            """ Looking only at the structure of `bound`, is one of the following true?
                   - fromBelow and param <:< bound
                   - !fromBelow and param >:> bound
            """
            match bound.stripTypeVar:
            case (bound: ParamRef): bound == self
            case (bound: AndType): occursIn(bound.tp1, fromBelow) and occursIn(bound.tp2, fromBelow)
            case (bound: OrType): occursIn(bound.tp1, fromBelow) or occursIn(bound.tp2, fromBelow)
            case _: False

    private class TypeParamRefImpl(binder: TypeLambda, paramNum: Int) extends TypeParamRef(binder, paramNum)

    abstract case class RecThis(binder: RecType) extends BoundType, SingletonType:
        """ a self-reference to an enclosing recursive type. The only creation method is
            `binder.recThis`, returning `RecThis(binder)`.
        """
        type BT = RecType
        override def underlying(using Context): RecType = binder
        def copyBoundType(bt: BT): RecThis = bt.recThis
        # need to customize hashCode and equals to prevent infinite recursion
        # between RecTypes and RecRefs.
        override def computeHash(bs: Binders): Int = addDelta(binder.identityHash(bs), 41)
        override def equals(that: Any): Boolean = equals(that, None)

        override def iso(that: Any, bs: BinderPairs): Boolean =
            match that:
            case (that: RecThis): binder.equalBinder(that.binder, bs)
            case _: False

        override def toString: String = s"RecThis({binder.hashCode})"

    private class RecThisImpl(binder: RecType) extends RecThis(binder)

    # @sharable private var skid: Int = 0

    # ----- Skolem types -----------------------------------------------

    case class SkolemType(info: Type) extends CachedProxyType, ValueType, SingletonType:
        """ A skolem type reference with underlying type `info`.

           For Dotty, a skolem type is a singleton type of some unknown value of type `info`.
           Note that care is needed when creating them, since not all types need to be inhabited.
           A skolem is equal to itself and no other type.
        """
        override def underlying(using Context): Type = info

        def derivedSkolemType(info: Type)(using Context): SkolemType =
            if (info `eq` self.info): self else: SkolemType(info)

        override def computeHash(bs: Binders): Int = identityHash(bs)
        override def equals(that: Any): Boolean = self.eq(that.asInstanceOf[AnyRef])

        def withName(name: Name): {self} =
            myRepr := name
            self

        #skid += 1
        #val id = skid
        #assert(id != 10)

        private var myRepr: Name | Null := None

        def repr(using Context): Name =
            if (myRepr == None): myRepr := SkolemName.fresh()
            myRepr.nn

        override def toString: String = s"SkolemType({hashCode})"

    open class QualSkolemType(info: Type) extends SkolemType(info):
        """ A skolem type used to wrap the type of the qualifier of a selection.

            When typing a selection `e.f`, if `e` is unstable then we unconditionally
            skolemize it. We use a subclass of `SkolemType` for this so that
            [[TypeOps#asSeenFrom]] may treat it specially for optimization purposes,
            see its implementation for more details.
        """
        override open def derivedSkolemType(info: Type)(using Context): SkolemType =
            if (info `eq` self.info): self else: QualSkolemType(info)

    object QualSkolemType:
        def apply(info: Type): QualSkolemType = new QualSkolemType(info)

    # ------------ Type variables ----------------------------------------

    class TypeVar #[private]# (initOrigin: TypeParamRef, creatorState: TyperState | Null, val initNestingLevel: Int, val precise: Boolean) extends CachedProxyType, ValueType:
        """ In a TypeApply tree, a TypeVar is created for each argument type to be inferred.
            Every type variable is referred to by exactly one inferred type parameter of some
            TypeApply tree.

            A type variable is essentially a switch that models some part of a substitution.
            It is first linked to `origin`, a poly param that's in the current constraint set.
            It can then be (once) instantiated to some other type. The instantiation is
            recorded in the type variable itself, or else, if the current type state
            is different from the variable's creation state (meaning unrolls are possible)
            in the current typer state.

            FIXME: the "once" in the statement above is not true anymore now that `resetInst`
                   exists, this is problematic for caching (see `Type#isProvisional`),
                   we should try getting rid of this method.

            @param  origin           the parameter that's tracked by the type variable.
            @param  creatorState     the typer state in which the variable was created.
            @param  initNestingLevel the initial nesting level of the type variable. (c.f. nestingLevel)
            @param  precise          whether we should use instantiation without widening for this TypeVar.
        """
        private var currentOrigin := initOrigin
        def origin: TypeParamRef = currentOrigin

        def setOrigin(p: TypeParamRef) = currentOrigin := p
        """ Set origin to new parameter. Called if we merge two conflicting constraints.
            See OrderingConstraint#merge
        """

        private var inst: Type := NoType
        """ The permanent instance type of the variable, or NoType is none is given yet"""

        private[core] def permanentInst = inst
        """ The permanent instance type that's stored in the type variable, so it cannot be retracted
            anymore, or NoType if the variable can still be further constrained or a provisional
            instance type in the constraint can be retracted.
        """

        private[core] def setPermanentInst(tp: Type): Unit =
            inst := tp
            match owningState:
            case (os: WeakReference[TyperState]) if tp.exists:
                owningState1 = os.get
                if owningState1 != None:
                    owningState1.ownedVars -= self
                    owningState := None  # no longer needed; null out to avoid a memory leak
            case _: ()

        private[core] def resetInst(ts: TyperState): Unit =
            assert(inst.exists)
            inst := NoType
            owningState := new WeakReference(ts)

        private[core] var owningState: WeakReference[TyperState] | Null :=
            """ The state owning the variable. This is at first `creatorState`, but it can
                be changed to an enclosing state on a commit.
            """
            if (creatorState == None): None else: new WeakReference(creatorState)

        def nestingLevel(using Context): Int = ctx.typerState.nestingLevel(self)
        """ The nesting level of this type variable in the current typer state. This is usually
            the same as `initNestingLevel`, but can be decremented by calling `TyperState#setNestingLevel`.
            Symbols with a nestingLevel strictly greater than this level will not appear in the
            instantiation of this type variable. This is enforced in `ConstraintHandling`,
            dependig on the Config flags setting `checkLevelsOnConstraints` and `checkLevelsOnInstantiation`.

            Under `checkLevelsOnConstraints` we maintain the invariant that
            the `nonParamBounds` of a type variable never refer to a type with a
            greater `nestingLevel` (see `legalBound` for the reason why this
            cannot be delayed until instantiation). Then, on instantiation,
            we replace any param in the param bound with a level greater than
            nestingLevel (see `fullLowerBound`).

            Under `checkLevelsOnInstantiation`, we avoid incorrect levels only
            when a type variable is instantiated, see `ConstraintHandling$fixLevels`.
            Under this mode, the `nestingLevel` of a type variable can be made
            smaller when fixing the levels for some other type variable instance.
        """

        def instanceOpt(using Context): Type =
            """ The instance type of this variable, or NoType if the variable is currently
                uninstantiated
            """
            if (inst.exists): inst else: ctx.typerState.constraint.instType(self)

        def isInstantiated(using Context): Boolean = instanceOpt.exists
        """ Is the variable already instantiated?"""

        def isPermanentlyInstantiated: Boolean = inst.exists
        """ Is the variable already instantiated so that the instance cannot be
            retracted anymore?
        """

        def instantiateWith(tp: Type)(using Context): Type =
            """ Instantiate variable with given type"""
            assert(tp `ne` self, i"self instantiation of {origin}, constraint = {ctx.typerState.constraint}")
            assert(
                not inst.exists,
                i"{origin} is already instantiated to {inst} but we attempted to instantiate it to {tp}"
            )
            typr.println(i"instantiating {self} with {tp}")
            if Config.checkConstraintsSatisfiable:
                assert(
                    currentEntry.bounds.contains(tp),
                    i"{origin} is constrained to be {currentEntry} but attempted to instantiate it to {tp}"
                )
            if ((ctx.typerState `eq` owningState.nn.get) and not TypeComparer.subtypeCheckInProgress):
                setPermanentInst(tp)
            ctx.typerState.constraint := ctx.typerState.constraint.replace(origin, tp)
            tp

        def typeToInstantiateWith(fromBelow: Boolean)(using Context): Type =
            TypeComparer.instanceType(origin, fromBelow, widenPolicy, nestingLevel)

        def instantiate(fromBelow: Boolean)(using Context): Type =
            """ Instantiate variable from the constraints over its `origin`.
                If `fromBelow` is true, the variable is instantiated to the lub
                of its lower bounds in the current constraint; otherwise it is
                instantiated to the glb of its upper bounds. However, a lower bound
                instantiation can be a singleton type only if the upper bound
                is also a singleton type.
            """
            tp = typeToInstantiateWith(fromBelow)
            if inst.exists: #[ The line above might have triggered instantiation of the current type variable ]# inst else: instantiateWith(tp)

        def isPrecise(using Context) =
            """ Should we suppress widening? True if this TypeVar is precise
                or if it has as an upper bound a precise TypeVar.
            """
            precise or hasPreciseUpperBound

        private def hasPreciseUpperBound(using Context) =
            constr = ctx.typerState.constraint
            constr.upper(origin).exists: tparam =>
                match constr.typeVarOfParam(tparam):
                case (tvar: TypeVar): tvar.precise
                case _: False

        def widenPolicy(using Context): Widen =
            """ The policy used for widening singletons or unions when instantiating
                this variable in the current context.
            """
            if isPrecise: Widen.`None`
            else if ctx.typerState.constraint.isHard(self): Widen.Singletons
            else: Widen.Unions

        private def currentEntry(using Context): Type = ctx.typerState.constraint.entry(origin)
        """ For uninstantiated type variables: the entry in the constraint (either bounds or
            provisional instance value)
        """

        def hasLowerBound(using Context): Boolean = not currentEntry.loBound.isExactlyNothing
        """ For uninstantiated type variables: Is the lower bound different from Nothing?"""

        def hasUpperBound(using Context): Boolean = not currentEntry.hiBound.isTopOfSomeKind
        """ For uninstantiated type variables: Is the upper bound different from Any?"""

        override def stripTypeVar(using Context): Type =
            """ Unwrap to instance (if instantiated) or origin (if not), until result
                is no longer a TypeVar
            """
            inst = instanceOpt
            if (inst.exists): inst.stripTypeVar else: origin

        override def stripped(using Context): Type = stripTypeVar.stripped

        override def underlying(using Context): Type =
            """ If the variable is instantiated, its instance, otherwise its origin"""
            inst = instanceOpt
            if (inst.exists): inst else: origin

        def wrapInTypeTree(owningTree: Tree)(using Context): InferredTypeTree =
            (new InferredTypeTree).withSpan(owningTree.span).withType(self)

        override def computeHash(bs: Binders): Int = identityHash(bs)
        override def equals(that: Any): Boolean = self.eq(that.asInstanceOf[AnyRef])

        override def toString: String =
            def instStr = if (inst.exists): s" -> {inst}" else: ""
            s"TypeVar({origin}{instStr})"

    object TypeVar:
        def apply(using Context)(initOrigin: TypeParamRef, creatorState: TyperState | Null, nestingLevel: Int = ctx.nestingLevel, precise: Boolean = False) =
            new TypeVar(initOrigin, creatorState, nestingLevel, precise)

    enum Widen:
        """ The three possible widening policies"""
        case `None`  # no widening
        case Singletons  # widen singletons but not unions
        case Unions  # widen singletons and unions

    type TypeVars = SimpleIdentitySet[TypeVar]

    # ------ MatchType ---------------------------------------------------------------

    abstract case class MatchType(bound: Type, scrutinee: Type, cases: List[Type]) extends CachedProxyType, ValueType:
        """    scrutinee match { case_1 ... case_n }

            where

               case_i  =   [X1, ..., Xn] patternType => resultType

            and `X_1,...X_n` are the type variables bound in `patternType`
        """
        def derivedMatchType(bound: Type, scrutinee: Type, cases: List[Type])(using Context): MatchType =
            if (bound.eq(self.bound) and scrutinee.eq(self.scrutinee) and cases.eqElements(self.cases)): self
            else: MatchType(bound, scrutinee, cases)

        def caseType(tp: Type)(using Context): Type =
            match tp:
            case (tp: HKTypeLambda): caseType(tp.resType)
            case defn.MatchCase(_, body): body

        def alternatives(using Context): List[Type] = cases.map(caseType)
        def underlying(using Context): Type = bound
        private var myReduced: Type | Null := None
        private var reductionContext: mutable.Map[Type, Type] | Null := None
        private def thisMatchType = self

        def reduced(using Context): Type =
            atPhaseNoLater(elimOpaquePhase):
                def contextInfo(tp: Type): Type =
                    match tp:
                    case (tp: TypeParamRef):
                        constraint = ctx.typerState.constraint
                        if (constraint.entry(tp).exists): TypeComparer.fullBounds(tp) else: NoType
                    case (tp: TypeRef):
                        bounds = ctx.gadt.fullBounds(tp.symbol)
                        if (bounds == None): NoType else: bounds
                    case (tp: TypeVar): tp.underlying

                def setReductionContext(): Unit =
                    new TypeTraverser:
                        var footprint: Set[Type] := Set.empty
                        var deep: Boolean := True
                        val seen = mutable.Set.empty[Type]

                        def traverse(tp: Type) =
                            if not seen.contains(tp):
                                seen += tp
                                match tp:
                                case (tp: NamedType):
                                    if tp.symbol.`is`(TypeParam): footprint += tp
                                    traverseChildren(tp)
                                case (_: AppliedType) | (_: RefinedType): if deep: traverseChildren(tp)
                                case TypeBounds(lo, hi): traverse(hi)
                                case (tp: TypeVar):
                                    footprint += tp
                                    traverse(tp.underlying)
                                case (tp: TypeParamRef): footprint += tp
                                case _: traverseChildren(tp)
                        end traverse

                        traverse(scrutinee)
                        deep := False
                        cases.foreach(traverse)
                        reductionContext := mutable.Map.empty
                        for tp in footprint: reductionContext.nn(tp) := contextInfo(tp)
                        matchTypes.println:
                            i"footprint for {thisMatchType} {hashCode}: {footprint.toList.map(x => (x, contextInfo(x)))}%, %"
                end setReductionContext

                def changedReductionContext(): Boolean =
                    isUpToDate = reductionContext != None and reductionContext.nn.iterator.forall(contextInfo(_) `eq` _)
                    if not isUpToDate: setReductionContext()
                    not isUpToDate

                record("MatchType.reduce called")
                if not Config.cacheMatchReduced or myReduced == None or changedReductionContext() or MatchTypeTrace.isRecording:
                    record("MatchType.reduce computed")
                    if (myReduced != None): record("MatchType.reduce cache miss")
                    saved = ctx.typerState.snapshot()
                    try:
                        myReduced :=
                            ctx.handleRecursive("reduce match type for scrutinee", scrutinee):
                                trace(i"reduce match type {self} {hashCode}", matchTypes, show = True):
                                    withMode(Mode.Type):
                                        TypeComparer.reduceMatchWith: cmp =>
                                            cmp.matchCases(scrutinee.normalized, cases.map(MatchTypeCaseSpec.analyze))
                    except Throwable as _ex_ :
                        match _ex_ :
                        case NonFatal(t):
                            myReduced := NoType
                            raise t
                        case _: raise
                    finally: ctx.typerState.resetTo(saved)
                # this drops caseLambdas in constraint and undoes any typevar
                # instantiations during matchtype reduction

                #else println(i"no change for $this $hashCode / $myReduced")
                myReduced.nn

        def reducesUsingGadt(using Context): Boolean =
            """ True if the reduction uses GADT constraints."""
            reductionContext != None and reductionContext.nn.iterator.exists:
                case (tp: TypeRef, tpCtx): tpCtx.exists
                case _: False

        override def computeHash(bs: Binders): Int = doHash(bs, scrutinee, bound :: cases)

    open class CachedMatchType(bound: Type, scrutinee: Type, cases: List[Type]) extends MatchType(bound, scrutinee, cases)

    object MatchType:
        def apply(bound: Type, scrutinee: Type, cases: List[Type])(using Context): MatchType =
            unique(new CachedMatchType(bound, scrutinee, cases))

        def thatReducesUsingGadt(tp: Type)(using Context): Boolean =
            match tp.underlyingNormalizable:
            case (mt: MatchType): mt.reducesUsingGadt
            case _: False

        object Normalizing:
            def unapply(tp: Type)(using Context): Option[Type] = Some(tp.tryNormalize).filter(_.exists)

    enum MatchTypeCasePattern:
        case Capture(num: Int, isWildcard: Boolean)
        case TypeTest(tpe: Type)
        case BaseTypeTest(classType: TypeRef, argPatterns: List[MatchTypeCasePattern], needsConcreteScrut: Boolean)
        case CompileTimeS(argPattern: MatchTypeCasePattern)
        case AbstractTypeConstructor(tycon: Type, argPatterns: List[MatchTypeCasePattern])
        case TypeMemberExtractor(typeMemberName: TypeName, capture: Capture)
        def isTypeTest: Boolean = self.isInstanceOf[TypeTest]

        def needsConcreteScrutInVariantPos: Boolean =
            match self:
            case Capture(_, isWildcard): not isWildcard
            case TypeTest(_): False
            case _: True
    end MatchTypeCasePattern

    enum MatchTypeCaseError:
        case Alias(sym: Symbol)
        case RefiningBounds(name: TypeName)
        case StructuralType(name: TypeName)
        case UnaccountedTypeParam(name: TypeName)

        def explanation(using Context) =
            match self:
            case Alias(sym): i"a type alias `{sym.name}`"
            case RefiningBounds(name): i"an abstract type member `{name}` with bounds that need verification"
            case StructuralType(name):
                i"an abstract type member `{name}` that does not refine a member in its parent"
            case UnaccountedTypeParam(name): i"an unaccounted type parameter `{name}`"
    end MatchTypeCaseError

    type MatchTypeCaseResult = MatchTypeCasePattern | MatchTypeCaseError

    enum MatchTypeCaseSpec:
        case SubTypeTest(origMatchCase: Type, pattern: Type, body: Type)
        case SpeccedPatMat(origMatchCase: HKTypeLambda, captureCount: Int, pattern: MatchTypeCasePattern, body: Type)
        case LegacyPatMat(origMatchCase: HKTypeLambda, err: MatchTypeCaseError | Null)
        case MissingCaptures(origMatchCase: HKTypeLambda, missing: collection.BitSet)
        def origMatchCase: Type
    end MatchTypeCaseSpec

    object MatchTypeCaseSpec:
        def analyze(cas: Type)(using Context): MatchTypeCaseSpec =
            match cas:
            case (cas: HKTypeLambda) if not sourceVersion.isAtLeast(SourceVersion.`3.4`):
                # Always apply the legacy algorithm under -source:3.3 and below
                LegacyPatMat(cas, None)
            case (cas: HKTypeLambda):
                val defn.MatchCase(pat, body) = (cas.resultType: @unchecked)
                missing = checkCapturesPresent(cas, pat)
                if not missing.isEmpty: MissingCaptures(cas, missing)
                else:
                    match tryConvertToSpecPattern(cas, pat):
                    case (specPattern: MatchTypeCasePattern): SpeccedPatMat(cas, cas.paramNames.size, specPattern, body)
                    case (err: MatchTypeCaseError): LegacyPatMat(cas, err)
            case _:
                val defn.MatchCase(pat, body) = (cas: @unchecked)
                SubTypeTest(cas, pat, body)
        end analyze

        def checkCapturesPresent(cas: HKTypeLambda, pat: Type)(using Context): collection.BitSet =
            """ Checks that all the captures of the case are present in the case.

                Sometimes, because of earlier substitutions of an abstract type constructor,
                we can end up with patterns that do not mention all their captures anymore.
                This can happen even when the body still refers to these missing captures.
                In that case, we must always consider the case to be unmatchable, i.e., to
                become `Stuck`.

                See pos/i12127.scala for an example.
            """
            captureCount = cas.paramNames.size
            missing = new mutable.BitSet(captureCount)
            missing ++= 0 `until` captureCount
            new CheckCapturesPresent(cas).apply(missing, pat)

        private class CheckCapturesPresent(cas: HKTypeLambda)(using Context) extends TypeAccumulator[mutable.BitSet]:
            def apply(missing: mutable.BitSet, tp: Type): mutable.BitSet =
                match tp:
                case TypeParamRef(binder, num) if binder `eq` cas: missing -= num
                case _: foldOver(missing, tp)
        end CheckCapturesPresent

        private def tryConvertToSpecPattern(caseLambda: HKTypeLambda, pat: Type)(using Context): MatchTypeCaseResult =
            """ Tries to convert a match type case pattern in HKTypeLambda form into a spec'ed `MatchTypeCasePattern`.

                This method recovers the structure of *legal patterns* as defined in SIP-56
                from the unstructured `HKTypeLambda` coming from the typer.

                It must adhere to the specification of legal patterns defined at
                https://docs.scala-lang.org/sips/match-types-spec.html#legal-patterns

                Returns a MatchTypeCaseError if the pattern in `caseLambda` is a not a legal pattern.
            """
            var typeParamRefsUnaccountedFor := (0 `until` caseLambda.paramNames.length).to(mutable.BitSet)

            def rec(pat: Type, variance: Int): MatchTypeCaseResult =
                match pat:
                case TypeParamRef(binder, num) as pat if binder `eq` caseLambda:
                    typeParamRefsUnaccountedFor -= num
                    MatchTypeCasePattern.Capture(num, isWildcard = pat.paramName.`is`(WildcardParamName))
                case AppliedType(tycon: TypeRef, args) as pat if variance == 1:
                    tyconSym = tycon.symbol
                    if tyconSym.isClass:
                        if tyconSym.name.startsWith("Tuple") and defn.isTupleNType(pat): rec(pat.toNestedPairs, variance)
                        else:
                            recArgPatterns(pat): argPatterns =>
                                needsConcreteScrut =
                                    argPatterns.zip(tycon.typeParams).exists: (argPattern, tparam) =>
                                        tparam.paramVarianceSign != 0 and argPattern.needsConcreteScrutInVariantPos

                                MatchTypeCasePattern.BaseTypeTest(tycon, argPatterns, needsConcreteScrut)
                    else if defn.isCompiletime_S(tyconSym) and args.sizeIs == 1:
                        match rec(args.head, variance):
                        case (err: MatchTypeCaseError): err
                        case (argPattern: MatchTypeCasePattern):
                            if argPattern.isTypeTest: MatchTypeCasePattern.TypeTest(pat)
                            else: MatchTypeCasePattern.CompileTimeS(argPattern)
                    else:
                        match tycon.info:
                        case (_: RealTypeBounds): recAbstractTypeConstructor(pat)
                        case TypeAlias(HKTypeLambda(onlyParam :: Nil, resType: RefinedType) as tl):
                            #[ Unlike for eta-expanded classes, the typer does not automatically
                             * dealias poly type aliases to refined types. So we have to give them
                             * a chance here.
                             * We are quite specific about the shape of type aliases that we are willing
                             * to dealias this way, because we must not dealias arbitrary type constructors
                             * that could refine the bounds of the captures; those would amount of
                             * type-test + capture combos, which are out of the specced match types.
                            ]#
                            rec(pat.superType, variance)
                        case _: MatchTypeCaseError.Alias(tyconSym)
                case AppliedType(tycon: TypeParamRef, _) as pat if variance == 1: recAbstractTypeConstructor(pat)
                case RefinedType(parent, refinedName: TypeName, TypeAlias(TypeParamRef(binder, num) as alias)) as pat if variance == 1 and (binder `eq` caseLambda):
                    match parent.member(refinedName):
                    case (refinedMember: SingleDenotation) if refinedMember.exists:
                        # Check that the bounds of the capture contain the bounds of the inherited member
                        refinedMemberBounds = refinedMember.info
                        captureBounds = caseLambda.paramInfos(num)
                        if captureBounds.contains(refinedMemberBounds):
                            #[ In this case, we know that any member we eventually find during reduction
                             * will have bounds that fit in the bounds of the capture. Therefore, no
                             * type-test + capture combo is necessary, and we can apply the specced match types.
                            ]#
                            capture = rec(alias, variance = 0).asInstanceOf[MatchTypeCasePattern.Capture]
                            MatchTypeCasePattern.TypeMemberExtractor(refinedName, capture)
                        else:
                            # Otherwise, a type-test + capture combo might be necessary, and we are out of spec
                            MatchTypeCaseError.RefiningBounds(refinedName)
                    case _:
                        # If the member does not refine a member of the `parent`, we are out of spec
                        MatchTypeCaseError.StructuralType(refinedName)
                case _: MatchTypeCasePattern.TypeTest(pat)
            end rec

            def recAbstractTypeConstructor(pat: AppliedType): MatchTypeCaseResult =
                recArgPatterns(pat): argPatterns =>
                    MatchTypeCasePattern.AbstractTypeConstructor(pat.tycon, argPatterns)
            end recAbstractTypeConstructor

            def recArgPatterns(pat: AppliedType)(whenNotTypeTest: List[MatchTypeCasePattern] => MatchTypeCaseResult): MatchTypeCaseResult =
                val AppliedType(tycon, args) = pat
                tparams = tycon.typeParams
                argPatterns = args.zip(tparams).map((arg, tparam) => rec(arg, tparam.paramVarianceSign))
                argPatterns.find(_.isInstanceOf[MatchTypeCaseError]).getOrElse:
                    argPatterns1 = argPatterns.asInstanceOf[List[MatchTypeCasePattern]]  # they are not errors
                    if argPatterns1.forall(_.isTypeTest): MatchTypeCasePattern.TypeTest(pat)
                    else: whenNotTypeTest(argPatterns1)
            end recArgPatterns

            match rec(pat, variance = 1):
            case (err: MatchTypeCaseError): err
            case ok if typeParamRefsUnaccountedFor.isEmpty: ok
            case _:
                MatchTypeCaseError.UnaccountedTypeParam(caseLambda.paramNames(typeParamRefsUnaccountedFor.head))
        end tryConvertToSpecPattern
    end MatchTypeCaseSpec

    # ------ ClassInfo, Type Bounds --------------------------------------------------

    type TypeOrSymbol = Type | Symbol

    abstract case class ClassInfo(prefix: Type, cls: ClassSymbol, declaredParents: List[Type], decls: Scope, selfInfo: TypeOrSymbol) extends CachedGroundType, TypeType:
        """ Roughly: the info of a class during a period.
            @param prefix           The prefix on which parents, decls, and selfType need to be rebased.
            @param cls              The class symbol.
            @param declaredParents  The parent types of this class.
                                    These are all normalized to be TypeRefs by moving any refinements
                                    to be member definitions of the class itself.
                                    Unlike `parents`, the types are not seen as seen from `prefix`.
            @param decls            The symbols defined directly in this class.
            @param selfInfo         The type of `this` in this class, if explicitly given,
                                    NoType otherwise. If class is compiled from source, can also
                                    be a reference to the self symbol containing the type.
        """
        private var selfTypeCache: Type | Null := None
        private var appliedRefCache: Type | Null := None

        def selfType(using Context): Type =
            """ The self type of a class is the conjunction of
                 - the explicit self type if given (or the info of a given self symbol), and
                 - the fully applied reference to the class itself.
            """
            clsd = cls.classDenot
            if (selfTypeCache == None):
                selfTypeCache :=
                    givenSelf = clsd.givenSelfType
                    if (not givenSelf.isValueType): appliedRef
                    else if (clsd.`is`(Module)): givenSelf
                    else if (ctx.erasedTypes): appliedRef
                    else:
                        match givenSelf.dealiasKeepAnnots:
                        case AnnotatedType(tp, ann) as givenSelf1 if ann.symbol.isRetains:
                            givenSelf1.derivedAnnotatedType(AndType.make(tp, appliedRef), ann)
                        case _: AndType.make(givenSelf, appliedRef)
            selfTypeCache.nn

        def appliedRef(using Context): Type =
            if (appliedRefCache == None):
                appliedRefCache := TypeRef(prefix, cls).appliedTo(cls.classDenot.typeParams.map(_.typeRef))
            appliedRefCache.nn

        # cached because baseType needs parents
        private var parentsCache: List[Type] | Null := None

        override def parents(using Context): List[Type] =
            if (parentsCache == None):
                parentsCache := declaredParents.mapConserve(_.asSeenFrom(prefix, cls.owner))
            parentsCache.nn

        #[protected]# def newLikeThis(prefix: Type, declaredParents: List[Type], decls: Scope, selfInfo: TypeOrSymbol)(using Context): ClassInfo =
            ClassInfo(prefix, cls, declaredParents, decls, selfInfo)

        def derivedClassInfo(prefix: Type)(using Context): ClassInfo =
            if (prefix `eq` self.prefix): self else: newLikeThis(prefix, declaredParents, decls, selfInfo)

        def derivedClassInfo(prefix: Type = self.prefix, declaredParents: List[Type] = self.declaredParents, decls: Scope = self.decls, selfInfo: TypeOrSymbol = self.selfInfo)(using Context): ClassInfo =
            if ((prefix `eq` self.prefix) and (declaredParents `eq` self.declaredParents) and (decls `eq` self.decls) and (selfInfo `eq` self.selfInfo)):
                self
            else: newLikeThis(prefix, declaredParents, decls, selfInfo)

        def integrateOpaqueMembers(using Context): ClassInfo =
            """ If this class has opaque type alias members, a new class info
                with their aliases added as refinements to the self type of the class.
                Otherwise, this classInfo.
                If there are opaque alias members, updates `cls` to have `Opaque` flag as a side effect.
            """
            decls.toList.foldLeft(self): (cinfo, sym) =>
                if sym.isOpaqueAlias:
                    cls.setFlag(Opaque)

                    def force(using Context) =
                        if sym.isOpaqueAlias:
                            #[ could have been reset because of a syntax error ]# match sym.infoOrCompleter:
                            case (completer: LazyType):
                                completer.complete(sym)  # will update the LazyRef
                                None  # tells the LazyRef to use the updated value
                            case info: #[ can occur under cyclic references, e.g. i6225.scala ]# defn.AnyType
                        else: defn.AnyType
                    # dummy type in case of errors

                    def refineSelfType(selfType: Type) =
                        RefinedType(selfType, sym.name, TypeAlias(withMode(Mode.CheckCyclic)(LazyRef.of(force))))

                    match cinfo.selfInfo:
                    case (_self_ : Type): cinfo.derivedClassInfo(selfInfo = refineSelfType(_self_.orElse(defn.AnyType)))
                    case (_self_ : Symbol):
                        _self_.info := refineSelfType(_self_.info)
                        cinfo
                else: cinfo

        override def computeHash(bs: Binders | Null): Int = doHash(bs, cls, prefix)
        override def hashIsStable: Boolean = prefix.hashIsStable and declaredParents.hashIsStable
        override def equals(that: Any): Boolean = equals(that, None)

        override def iso(that: Any, bs: BinderPairs): Boolean =
            match that:
            case (that: ClassInfo):
                prefix.equals(that.prefix, bs) and cls.eq(that.cls) and declaredParents.equalElements(that.declaredParents, bs) and decls.eq(that.decls)
                and selfInfo.eq(that.selfInfo)
            case _: False

        override def toString: String = s"ClassInfo({prefix}, {cls}, {declaredParents})"

    open class CachedClassInfo(prefix: Type, cls: ClassSymbol, declaredParents: List[Type], decls: Scope, selfInfo: TypeOrSymbol) extends ClassInfo(prefix, cls, declaredParents, decls, selfInfo)

    class TempClassInfo(prefix: Type, cls: ClassSymbol, decls: Scope, selfInfo: TypeOrSymbol) extends CachedClassInfo(prefix, cls, Nil, decls, selfInfo):
        """ A class for temporary class infos where `parents` are not yet known"""
        def finalized(parents: List[Type])(using Context): ClassInfo =
            """ Convert to classinfo with known parents"""
            ClassInfo(prefix, cls, parents, decls, selfInfo)

        override def newLikeThis(prefix: Type, declaredParents: List[Type], decls: Scope, selfInfo: TypeOrSymbol)(using Context): ClassInfo =
            TempClassInfo(prefix, cls, decls, selfInfo)

        override def toString: String = s"TempClassInfo({prefix}, {cls})"

    object ClassInfo:
        def apply(prefix: Type, cls: ClassSymbol, declaredParents: List[Type], decls: Scope, selfInfo: TypeOrSymbol = NoType)(using Context): ClassInfo =
            unique(new CachedClassInfo(prefix, cls, declaredParents, decls, selfInfo))

    abstract case class TypeBounds(lo: Type, hi: Type) extends CachedProxyType, TypeType:
        """ Type bounds >: lo <: hi"""
        assert(lo.isInstanceOf[TermType], lo)
        assert(hi.isInstanceOf[TermType], hi)
        override def underlying(using Context): Type = hi

        def derivedTypeBounds(lo: Type, hi: Type)(using Context): TypeBounds =
            """ The non-alias type bounds type with given bounds"""
            if ((lo `eq` self.lo) and (hi `eq` self.hi)): self else: TypeBounds(lo, hi)

        def contains(tp: Type)(using Context): Boolean =
            match tp:
            case (tp: TypeBounds): lo <:< tp.lo and tp.hi <:< hi
            case (tp: ClassInfo):
                cls = tp.cls
                # Note: Taking a normal typeRef does not work here. A normal ref might contain
                # also other information about the named type (e.g. bounds).
                contains:
                    TypeRef(tp.prefix, cls).withDenot(new UniqueRefDenotation(cls, tp, cls.validFor, tp.prefix))
            case _: lo <:< tp and tp <:< hi

        def &(that: TypeBounds)(using Context): TypeBounds =
            lo1 = self.lo.stripLazyRef
            lo2 = that.lo.stripLazyRef
            hi1 = self.hi.stripLazyRef
            hi2 = that.hi.stripLazyRef
            # This will try to preserve the FromJavaObjects type in upper bounds.
            # For example, (? <: FromJavaObjects | Null) & (? <: Any),
            # we want to get (? <: FromJavaObjects | Null) intead of (? <: Any),
            # because we may check the result <:< (? <: Object | Null) later.
            if hi1.containsFromJavaObject and (hi1 `frozen_<:<` hi2) and (lo2 `frozen_<:<` lo1):
                # FromJavaObject in tp1.hi guarantees tp2.hi <:< tp1.hi
                # prefer tp1 if FromJavaObject is in its hi
                self
            else if hi2.containsFromJavaObject and (hi2 `frozen_<:<` hi1) and (lo1 `frozen_<:<` lo2):
                # Similarly, prefer tp2 if FromJavaObject is in its hi
                that
            else if (lo1 `frozen_<:<` lo2) and (hi2 `frozen_<:<` hi1): that
            else if (lo2 `frozen_<:<` lo1) and (hi1 `frozen_<:<` hi2): self
            else: TypeBounds(lo1 | lo2, hi1 & hi2)

        def |(that: TypeBounds)(using Context): TypeBounds =
            if ((self.lo `frozen_<:<` that.lo) and (that.hi `frozen_<:<` self.hi)): self
            else if ((that.lo `frozen_<:<` self.lo) and (self.hi `frozen_<:<` that.hi)): that
            else: TypeBounds(self.lo & that.lo, self.hi | that.hi)

        override def &(that: Type)(using Context): Type =
            match that:
            case (that: TypeBounds): self & that
            case _: super.&(that)

        override def |(that: Type)(using Context): Type =
            match that:
            case (that: TypeBounds): self | that
            case _: super.|(that)

        override def computeHash(bs: Binders): Int = doHash(bs, lo, hi)
        override def hashIsStable: Boolean = lo.hashIsStable and hi.hashIsStable
        override def equals(that: Any): Boolean = equals(that, None)

        override def iso(that: Any, bs: BinderPairs): Boolean =
            match that:
            case (that: AliasingBounds): False
            case (that: TypeBounds): lo.equals(that.lo, bs) and hi.equals(that.hi, bs)
            case _: False

    open class RealTypeBounds(lo: Type, hi: Type) extends TypeBounds(lo, hi)

    abstract class AliasingBounds(open val alias: Type) extends TypeBounds(alias, alias):
        """ Common supertype of `TypeAlias` and `MatchAlias`"""
        open def derivedAlias(alias: Type)(using Context): AliasingBounds =
            if alias `eq` self.alias: self else: AliasingBounds(alias)

        override open def computeHash(bs: Binders): Int = doHash(bs, alias)
        override open def hashIsStable: Boolean = alias.hashIsStable

        override open def iso(that: Any, bs: BinderPairs): Boolean =
            match that:
            case (that: AliasingBounds): self.isTypeAlias == that.isTypeAlias and alias.equals(that.alias, bs)
            case _: False

        override open def toString = s"{getClass.getSimpleName}({alias})"

    open class TypeAlias(alias: Type) extends AliasingBounds(alias)
    """    = T"""

    open class MatchAlias(alias: Type) extends AliasingBounds(alias):
        """    = T     where `T` is a `MatchType`

            Match aliases are treated differently from type aliases. Their sides are mutually
            subtypes of each other but one side is not generally substitutable for the other.
            If we assumed full substitutivity, we would have to reject all recursive match
            aliases (or else take the jump and allow full recursive types).
        """
        override open def isMatchAlias(using Context): Boolean = True

    object TypeBounds:
        def apply(lo: Type, hi: Type)(using Context): TypeBounds = unique(new RealTypeBounds(lo, hi))

        def empty(using Context): TypeBounds =
            result = ctx.base.emptyTypeBounds
            if result == None:
                ctx.base.emptyTypeBounds := apply(defn.NothingType, defn.AnyType)
                empty
            else: result

        def emptyPolyKind(using Context): TypeBounds = apply(defn.NothingType, defn.AnyKindType)

        def emptySameKindAs(tp: Type)(using Context): TypeBounds =
            """ An interval covering all types of the same kind as `tp`."""
            top = tp.topType
            if top.isExactlyAny: empty else: apply(defn.NothingType, top)

        def upper(hi: Type)(using Context): TypeBounds = apply(defn.NothingType, hi)
        def lower(lo: Type)(using Context): TypeBounds = apply(lo, defn.AnyType)

    object AliasingBounds:
        def apply(alias: Type)(using Context): AliasingBounds =
            """ A MatchAlias if alias is a match type and a TypeAlias o.w.
                Note that aliasing a MatchAlias returns a normal TypeAlias.
            """
            if alias.isMatch: MatchAlias(alias) else: TypeAlias(alias)

        def unapply(tp: AliasingBounds): Option[Type] = Some(tp.alias)

    object TypeAlias:
        def apply(alias: Type)(using Context): TypeAlias = unique(new TypeAlias(alias))
        def unapply(tp: TypeAlias): Option[Type] = Some(tp.alias)

    object MatchAlias:
        def apply(alias: Type)(using Context): MatchAlias = unique(new MatchAlias(alias))
        def unapply(tp: MatchAlias): Option[Type] = Some(tp.alias)

    # ----- Annotated and Import types -----------------------------------------------

    abstract case class AnnotatedType(parent: Type, annot: Annotation) extends CachedProxyType, ValueType:
        """ An annotated type tpe @ annot"""
        override def underlying(using Context): Type = parent

        def derivedAnnotatedType(parent: Type, annot: Annotation)(using Context): Type =
            if ((parent `eq` self.parent) and (annot `eq` self.annot)): self
            else if annot == EmptyAnnotation: parent
            else: AnnotatedType(parent, annot)

        override def stripTypeVar(using Context): Type = derivedAnnotatedType(parent.stripTypeVar, annot)

        override def stripAnnots(keep: Annotation => Context ?=> Boolean)(using Context): Type =
            p = parent.stripAnnots(keep)
            if keep(annot): derivedAnnotatedType(p, annot) else: p

        override def stripped(using Context): Type = parent.stripped
        private var isRefiningKnown := False
        private var isRefiningCache: Boolean := uninitialized

        def isRefining(using Context): Boolean =
            if (not isRefiningKnown):
                isRefiningCache := annot.symbol.derivesFrom(defn.RefiningAnnotationClass)
                isRefiningKnown := True
            isRefiningCache

        # equals comes from case class; no matching override is needed

        override def computeHash(bs: Binders): Int = doHash(bs, annot, parent)
        override def hashIsStable: Boolean = parent.hashIsStable

        override def iso(that: Any, bs: BinderPairs): Boolean =
            match that:
            case (that: AnnotatedType): parent.equals(that.parent, bs) and annot.equals(that.annot)
            case _: False

    open class CachedAnnotatedType(parent: Type, annot: Annotation) extends AnnotatedType(parent, annot)

    object AnnotatedType:
        def make(underlying: Type, annots: List[Annotation])(using Context): Type =
            annots.foldLeft(underlying)(apply(_, _))

        def apply(parent: Type, annot: Annotation)(using Context): AnnotatedType =
            unique(CachedAnnotatedType(parent, annot))
    end AnnotatedType

    # Special type objects and classes -----------------------------------------------------

    abstract case class JavaArrayType(elemType: Type) extends CachedGroundType, ValueType:
        """ The type of an erased array"""
        def derivedJavaArrayType(elemtp: Type)(using Context): JavaArrayType =
            if (elemtp `eq` self.elemType): self else: JavaArrayType(elemtp)

        override def computeHash(bs: Binders): Int = doHash(bs, elemType)
        override def hashIsStable: Boolean = elemType.hashIsStable

    class CachedJavaArrayType(elemType: Type) extends JavaArrayType(elemType)

    object JavaArrayType:
        def apply(elemType: Type)(using Context): JavaArrayType = unique(new CachedJavaArrayType(elemType))

    case class ImportType(expr: Tree) extends UncachedGroundType
    """ The type of an import clause tree"""

    @sharable case object NoType extends CachedGroundType:
        " Sentinel for \"missing type\""
        override def computeHash(bs: Binders): Int = hashSeed

    @sharable case object NoPrefix extends CachedGroundType:
        """ Missing prefix"""
        override def computeHash(bs: Binders): Int = hashSeed

    abstract class FlexType extends UncachedGroundType, ValueType
    """ A common superclass of `ErrorType` and `TryDynamicCallSite`. Instances of this
        class are at the same time subtypes and supertypes of every other type.
    """

    abstract class ErrorType extends FlexType:
        def msg(using Context): Message
        """ An explanation of the cause of the failure"""

        open def explanation(using Context): String = msg.message
        """ An explanation of the cause of the failure as a string"""

    object ErrorType:
        """ Note: Make sure an errors is reported before construtcing this
            as the type of a tree.
        """
        def apply(m: Message)(using Context): ErrorType =
            et = new PreviousErrorType
            ctx.base.errorTypeMsg(et) := m
            et
    end ErrorType

    open class PreviousErrorType extends ErrorType:
        open def msg(using Context): Message =
            match ctx.base.errorTypeMsg.get(self):
            case Some(m): m
            case `None`: em"error message from previous run no longer available"

    object UnspecifiedErrorType extends ErrorType:
        override def msg(using Context): Message = em"unspecified error"

    #[ Type used to track Select nodes that could not resolve a member and their qualifier is a scala.Dynamic. ]#
    object TryDynamicCallType extends FlexType

    abstract case class WildcardType(optBounds: Type) extends CachedGroundType, TermType:
        """ Wildcard type, possibly with bounds"""
        def effectiveBounds(using Context): TypeBounds =
            match optBounds:
            case (bounds: TypeBounds): bounds
            case _: TypeBounds.empty

        def derivedWildcardType(optBounds: Type)(using Context): WildcardType =
            if (optBounds `eq` self.optBounds): self
            else if (not optBounds.exists): WildcardType
            else: WildcardType(optBounds.asInstanceOf[TypeBounds])

        override def computeHash(bs: Binders): Int = doHash(bs, optBounds)
        override def hashIsStable: Boolean = optBounds.hashIsStable

        override def iso(that: Any, bs: BinderPairs): Boolean =
            match that:
            case (that: WildcardType): optBounds.equals(that.optBounds, bs)
            case _: False

    class CachedWildcardType(optBounds: Type) extends WildcardType(optBounds)

    @sharable object WildcardType extends WildcardType(NoType):
        def apply(bounds: TypeBounds)(using Context): WildcardType =
            if bounds `eq` TypeBounds.empty:
                result = ctx.base.emptyWildcardBounds
                if result == None:
                    ctx.base.emptyWildcardBounds := unique(CachedWildcardType(bounds))
                    apply(bounds)
                else: result
            else: unique(CachedWildcardType(bounds))

        def sameKindAs(tp: Type)(using Context): WildcardType =
            """ A wildcard matching any type of the same kind as `tp`."""
            apply(TypeBounds.emptySameKindAs(tp))

    object SAMType:
        """ An extractor for single abstract method types.
            A type is a SAM type if it is a reference to a class or trait, which

             - has a single abstract method with a method type (ExprType
               and PolyType not allowed!) according to `possibleSamMethods`.
             - can be instantiated without arguments or with just () as argument.

            Additionally, a SAM type may contain type aliases refinements if they refine
            an existing type member.

            The pattern `SAMType(samMethod, samParent)` matches a SAM type, where `samMethod` is the
            type of the single abstract method and `samParent` is a subtype of the matched
            SAM type which has been stripped of wildcards to turn it into a valid parent
            type.
        """
        def samParent(origTp: Type, samClass: Symbol, samMeth: Symbol)(using Context): Type =
            """ If possible, return a type which is both a subtype of `origTp` and a (possibly refined) type
                application of `samClass` where none of the type arguments are
                wildcards (thus making it a valid parent type), otherwise return
                NoType.

                A wildcard in the original type will be replaced by its upper or lower bound in a way
                that maximizes the number of possible implementations of `samMeth`. For example,
                java.util.function defines an interface equivalent to:

                    trait Function[T, R]:
                      def apply(t: T): R

                and it usually appears with wildcards to compensate for the lack of
                definition-site variance in Java:

                    (x => x.toInt): Function[? >: String, ? <: Int]

                When typechecking this lambda, we need to approximate the wildcards to find
                a valid parent type for our lambda to extend. We can see that in `apply`,
                `T` only appears contravariantly and `R` only appears covariantly, so by
                minimizing the first parameter and maximizing the second, we maximize the
                number of valid implementations of `apply` which lets us implement the lambda
                with a closure equivalent to:

                    new Function[String, Int] { def apply(x: String): Int = x.toInt }

                If a type parameter appears invariantly or does not appear at all in `samMeth`, then
                we arbitrarily pick the upper-bound.
            """
            tp0 = origTp.baseType(samClass)

            def withRefinements(toType: Type, fromTp: Type): Type =
                """ Copy type aliases refinements to `toTp` from `fromTp`"""
                match fromTp.dealias:
                case RefinedType(fromParent, name, info: AliasingBounds) if tp0.member(name).exists:
                    parent1 = withRefinements(toType, fromParent)
                    RefinedType(parent1, name, info)
                case _: toType

            tp = withRefinements(tp0, origTp)
            if not (tp <:< origTp): NoType
            else:
                def approxWildcardArgs(tp: Type): Type =
                    match tp:
                    case AppliedType(tycon, args) as tp if tp.hasWildcardArg:
                        accu =
                            new TypeAccumulator[VarianceMap[Symbol]]:
                                def apply(vmap: VarianceMap[Symbol], t: Type): VarianceMap[Symbol] =
                                    match t:
                                    case (tp: TypeRef) if tp.symbol.isAllOf(ClassTypeParam):
                                        vmap.recordLocalVariance(tp.symbol, variance)
                                    case _: foldOver(vmap, t)

                        vmap = accu(VarianceMap.empty, samMeth.info)
                        tparams = tycon.typeParamSymbols

                        args1 =
                            args.zipWithConserve(tparams):
                                case (TypeBounds(lo, hi) as arg, tparam):
                                    v = vmap.computedVariance(tparam)
                                    if v != None and v < 0: lo else: hi
                                case (arg, _): arg

                        tp.derivedAppliedType(tycon, args1)
                    case (tp: RefinedType): tp.derivedRefinedType(approxWildcardArgs(tp.parent))
                    case _: tp

                approxWildcardArgs(tp)
        end samParent

        def unapply(tp: Type)(using Context): Option[(MethodType, Type)] = deconstruct(tp, False)

        def deconstruct(tp: Type, ignoreFinalOrSealed: Boolean)(using Context): Option[(MethodType, Type)] =
            """ Optionally ignores `final` and `sealed`, so that error messages can point to this specific problem."""
            def samClass(tp: Type)(using Context): Symbol =
                match tp:
                case (tp: ClassInfo):
                    cls = tp.cls

                    # e.g. `ContextFunctionN` does not have constructors
                    def takesNoArgs(tp: Type) =
                        not tp.classSymbol.primaryConstructor.exists
                        or tp.applicableConstructors(argTypes = Nil, adaptVarargs = True).lengthCompare(1) == 0

                    # we require a unique constructor so that SAM expansion is deterministic
                    val noArgsNeeded: Boolean =
                        takesNoArgs(tp) and (not cls.`is`(Trait) or takesNoArgs(tp.parents.head))

                    def isInstantiable =
                        (ignoreFinalOrSealed or not cls.isOneOf(FinalOrSealed)) and (tp.appliedRef <:< tp.selfType)

                    if noArgsNeeded and isInstantiable: cls else: NoSymbol
                case (tp: AppliedType): samClass(tp.superType)
                case (tp: TypeRef): samClass(tp.underlying)
                case (tp: RefinedType): samClass(tp.underlying)
                case (tp: TypeBounds): samClass(tp.underlying)
                case (tp: TypeVar): samClass(tp.underlying)
                case (tp: AnnotatedType): samClass(tp.underlying)
                case _: NoSymbol

            cls = samClass(tp)
            if cls.exists:
                absMems =
                    if tp.isRef(defn.PartialFunctionClass):
                        # To maintain compatibility with 2.x, we treat PartialFunction specially,
                        # pretending it is a SAM type. In the future it would be better to merge
                        # Function and PartialFunction, have Function1 contain a isDefinedAt method
                        #     def isDefinedAt(x: T) = true
                        # and overwrite that method whenever the function body is a sequence of
                        # case clauses.
                        List(defn.PartialFunction_apply)
                    else: tp.possibleSamMethods.map(_.symbol)

                if absMems.lengthCompare(1) == 0:
                    samMethSym = absMems.head
                    parent = samParent(tp, cls, samMethSym)
                    match samMethSym.asSeenFrom(parent).info:
                    case (mt: MethodType) if not mt.isParamDependent and mt.resultType.isValueTypeOrWildcard:
                        Some(mt, parent)
                    case _: `None`
                else: `None`
            else: `None`

    # ----- TypeMaps --------------------------------------------------------------------

    enum StopAt:
        """ Where a traversal should stop"""
        case `None`  # traverse everything
        case Package  # stop at package references
        case Static  # stop at static references

    abstract class VariantTraversal:
        """ Common base class of TypeMap and TypeAccumulator"""
        #[protected[dotc]]# var variance: Int := 1

        inline #[protected]# def atVariance[T](v: Int)(op: => T): T =
            saved = variance
            variance := v
            res = op
            variance := saved
            res

        #[protected]# open def stopAt: StopAt = StopAt.Static

        #[protected]# open def isStaticPrefix(pre: Type)(using Context): Boolean = True
        """ Can the prefix of this static reference be omitted if the reference
            itself can be omitted? Overridden in TypeOps#avoid.
        """

        #[protected]# open def stopBecauseStaticOrLocal(tp: NamedType)(using Context): Boolean =
            (tp.prefix `eq` NoPrefix) or:
                stop = stopAt
                stop == StopAt.Static and tp.currentSymbol.isStatic and isStaticPrefix(tp.prefix)
                or stop == StopAt.Package and tp.currentSymbol.`is`(Package)

        #[protected]# open def tyconTypeParams(tp: AppliedType)(using Context): List[ParamInfo] =
            """ The type parameters of the constructor of this applied type.
                Overridden in OrderingConstraint's ConstraintAwareTraversal to take account
                of instantiations in the constraint that are not yet propagated to the
                instance types of type variables.
            """
            tp.tyconTypeParams
    end VariantTraversal

    trait BiTypeMap extends TypeMap:
        """ A supertrait for some typemaps that are bijections. Used for capture checking.
            BiTypeMaps should map capture references to capture references.
        """
        private val thisMap: {self} = self

        open def mapFutureElements: Boolean = True
        """ Hook to control behavior on capture set variables.
            If true, install the map on capture set variables so that future elements are also mapped.
            If false, just map the elements currently present in the capture set variable.
        """

        def inverse: BiTypeMap
        """ The inverse of the type map"""

        override open def mapCapability(c: Capability): Capability =
            """ A restriction of this map to a function on tracked Capabilities"""
            match super.mapCapability(c):
            case (c1: Capability): c1
            case (cs, _): assert(False, i"bimap {toString} should map {c} to a capability, but result = {cs}")

        open def fuse(next: BiTypeMap)(using Context): Option[TypeMap] = `None`
        """ Fuse with another map"""

        open def summarize(using Context): String = getClass.toString
        """ A summarization to be used to describe capture sets resulting from this map
            in cc diagnostics.
        """
    end BiTypeMap

    trait FollowAliasesMap(using Context) extends TypeMap:
        """ A typemap that follows non-opaque aliases and keeps their transformed
            results if there is a change.
        """
        open def mapFollowingAliases(t: Type): Type =
            t1 = t.dealiasKeepAnnotsAndOpaques
            if t1 `ne` t:
                t2 = apply(t1)
                if t2 `ne` t1: t2 else: t
            else: mapOver(t)

    abstract class TypeMap()(using #[protected]# var mapCtx: Context) extends VariantTraversal, (Type => Type):
        private val thisMap: {self} = self
        def apply(tp: Type): Type
        #[protected]# open def derivedSelect(tp: NamedType, pre: Type): Type = tp.derivedSelect(pre)

        #[protected]# open def derivedRefinedType(tp: RefinedType, parent: Type, info: Type): Type =
            tp.derivedRefinedType(parent, tp.refinedName, info)

        #[protected]# open def derivedRecType(tp: RecType, parent: Type): Type = tp.rebind(parent)
        #[protected]# open def derivedAlias(tp: AliasingBounds, alias: Type): Type = tp.derivedAlias(alias)

        #[protected]# open def derivedTypeBounds(tp: TypeBounds, lo: Type, hi: Type): Type =
            tp.derivedTypeBounds(lo, hi)

        #[protected]# open def derivedSuperType(tp: SuperType, thistp: Type, supertp: Type): Type =
            tp.derivedSuperType(thistp, supertp)

        #[protected]# open def derivedAppliedType(tp: AppliedType, tycon: Type, args: List[Type]): Type =
            tp.derivedAppliedType(tycon, args)

        #[protected]# open def derivedAndType(tp: AndType, tp1: Type, tp2: Type): Type =
            tp.derivedAndType(tp1, tp2)

        #[protected]# open def derivedOrType(tp: OrType, tp1: Type, tp2: Type): Type =
            tp.derivedOrType(tp1, tp2)

        #[protected]# open def derivedAndOrType(tp: AndOrType, tp1: Type, tp2: Type): Type =
            tp.derivedAndOrType(tp1, tp2)

        #[protected]# open def derivedMatchType(tp: MatchType, bound: Type, scrutinee: Type, cases: List[Type]): Type =
            tp.derivedMatchType(bound, scrutinee, cases)

        #[protected]# open def derivedAnnotatedType(tp: AnnotatedType, underlying: Type, annot: Annotation): Type =
            tp.derivedAnnotatedType(underlying, annot)

        #[protected]# open def derivedCapturingType(tp: Type, parent: Type, refs: CaptureSet): Type =
            tp.derivedCapturingType(parent, refs)

        #[protected]# open def derivedWildcardType(tp: WildcardType, bounds: Type): Type =
            tp.derivedWildcardType(bounds)

        #[protected]# open def derivedSkolemType(tp: SkolemType, info: Type): Type =
            tp.derivedSkolemType(info)

        #[protected]# open def derivedClassInfo(tp: ClassInfo, pre: Type): Type = tp.derivedClassInfo(pre)

        #[protected]# open def derivedJavaArrayType(tp: JavaArrayType, elemtp: Type): Type =
            tp.derivedJavaArrayType(elemtp)

        #[protected]# open def derivedExprType(tp: ExprType, restpe: Type): Type =
            tp.derivedExprType(restpe)

        # note: currying needed  because Scala2 does not support param-dependencies
        #[protected]# open def derivedLambdaType(tp: LambdaType)(formals: List[tp.PInfo], restpe: Type): Type =
            tp.derivedLambdaType(tp.paramNames, formals, restpe)

        #[protected]# open def mapArg(arg: Type, tparam: ParamInfo): Type =
            match arg:
            case (arg: TypeBounds): self(arg)
            case arg: atVariance(variance * tparam.paramVarianceSign)(self(arg))

        #[protected]# open def mapArgs(args: List[Type], tparams: List[ParamInfo]): List[Type] =
            match args:
            case arg :: otherArgs if tparams.nonEmpty:
                arg1 = mapArg(arg, tparams.head)
                otherArgs1 = mapArgs(otherArgs, tparams.tail)
                if ((arg1 `eq` arg) and (otherArgs1 `eq` otherArgs)): args else: arg1 :: otherArgs1
            case nil: nil

        #[protected]# open def mapOverLambda(tp: LambdaType) =
            restpe = tp.resultType
            saved = variance
            variance := if (defn.MatchCase.isInstance(restpe)): 0 else: -variance
            ptypes1 = tp.paramInfos.mapConserve(self).asInstanceOf[List[tp.PInfo]]
            variance := saved
            derivedLambdaType(tp)(ptypes1, self(restpe))

        #[protected]# open def mapOverTypeVar(tp: TypeVar) =
            inst = tp.instanceOpt
            if (inst.exists): apply(inst) else: tp

        open def isRange(tp: Type): Boolean = tp.isInstanceOf[Range]

        #[protected]# open def mapCapturingType(tp: Type, parent: Type, refs: CaptureSet, v: Int): Type =
            saved = variance
            variance := v
            try: derivedCapturingType(tp, self(parent), refs.map(self))
            finally: variance := saved

        open def toTrackableRef(tp: Type): Capability | Null =
            match tp:
            case CapturingType(_): None
            case (tp: CoreCapability): if tp.isTrackableRef: tp else: toTrackableRef(tp.underlying)
            case (tp: TypeAlias): toTrackableRef(tp.alias)
            case _: None

        open def mapCapability(c: Capability): Capability | (CaptureSet, Boolean) =
            """ Map capability `c` with this type map.
                @return  Either the mapped capability, or a captureset containing mapped capabilities,
                         together with a boolean indicating whether the map is exact, rather than approximated.
            """
            match c:
            case LocalCap(prefix) as c:
                # If `pre` is not a path, transform it to a path starting with a skolem TermRef.
                # We create at most one such skolem per LocalCap/context owner pair.
                # This approximates towards creating fewer skolems than otherwise needed,
                # which means we might get more separation conflicts than otherwise. But
                # it's not clear we will get such conflicts anyway.
                def ensurePath(pre: Type)(using Context): Type =
                    match pre:
                    case TermRef(pre1, _) as pre: pre.withPrefix(ensurePath(pre1))
                    case NoPrefix | (_: SingletonType): pre
                    case pre:
                        match c.skolems.get(ctx.owner):
                        case Some(skolem): skolem
                        case `None`:
                            skolem = pre.narrow(ctx.owner)
                            c.skolems := c.skolems.updated(ctx.owner, skolem)
                            skolem

                c.derivedLocalCap(ensurePath(apply(prefix)))
            case (c: RootCapability): c
            case Classified(c1, only, _ as `except`):
                match mapCapability(c1):
                case (c2: Capability): `except`.foldLeft(c2.restrict(only))((c, e) => c.exclude(e))
                case (cs: CaptureSet, exact): (`except`.foldLeft(cs.restrict(only))((s, e) => s.exclude(e)), exact)
            case ReadOnly(c1):
                match mapCapability(c1):
                case (c2: Capability): c2.readOnly
                case (cs: CaptureSet, exact): (cs.readOnly, exact)
            case Maybe(c1):
                match mapCapability(c1):
                case (c2: Capability): c2.maybe
                case (cs: CaptureSet, exact): (cs.maybe, exact)
            case (ref: CoreCapability):
                tp1 = apply(ref)
                ref1 = toTrackableRef(tp1)
                if ref1 != None: ref1
                else:
                    isLiteral = tp1.typeSymbol == defn.Caps_CapSet
                    cs = CaptureSet.ofType(tp1, followResult = False)
                    (cs, isLiteral)

        #[protected]# open def mapConserveSuper(t: TypeProxy): Type =
            """ Utility method. Maps the supertype of a type proxy. Returns the
                type proxy itself if the mapping leaves the supertype unchanged.
                This avoids needless changes in mapped types.
            """
            t1 = t.superType
            t2 = apply(t1)
            if t2 `ne` t1: t2 else: t

        open def mapOver(tp: Type): Type =
            """ Map this function over given type"""
            record(s"TypeMap mapOver {getClass}")
            record("TypeMap mapOver total")
            ctx = self.mapCtx  # optimization for performance
            witness val given_Context: Context = ctx
            match tp:
            case (tp: TermRef) if tp.symbol.isImport:
                # see tests/pos/i19493.scala for examples requiring mapping over imports
                val ImportType(e) = (tp.info: @unchecked)
                e1 = singleton(apply(e.tpe))
                newImportSymbol(tp.symbol.owner, e1).termRef
            case (tp: NamedType):
                if stopBecauseStaticOrLocal(tp): tp
                else:
                    prefix1 = atVariance(variance `max` 0)(self(tp.prefix))  # see comment of TypeAccumulator's applyToPrefix
                    derivedSelect(tp, prefix1)
            case (tp: AppliedType):
                derivedAppliedType(tp, self(tp.tycon), mapArgs(tp.args, tyconTypeParams(tp)))
            case (tp: LambdaType): mapOverLambda(tp)
            case (tp: AliasingBounds): derivedAlias(tp, atVariance(0)(self(tp.alias)))
            case (tp: TypeBounds):
                variance := -variance
                lo1 = self(tp.lo)
                variance := -variance
                derivedTypeBounds(tp, lo1, self(tp.hi))
            case (tp: TypeVar): mapOverTypeVar(tp)
            case (tp: ExprType): derivedExprType(tp, self(tp.resultType))
            case CapturingType(parent, refs): mapCapturingType(tp, parent, refs, variance)
            case AnnotatedType(underlying, annot) as tp:
                derivedAnnotatedType(tp, self(underlying), annot.mapWith(self))
            case (_: ThisType) | (_: BoundType) | NoPrefix: tp
            case (tp: ProtoType): tp.map(self)
            case (tp: RefinedType): derivedRefinedType(tp, self(tp.parent), self(tp.refinedInfo))
            case (tp: RecType):
                record("TypeMap.RecType")
                derivedRecType(tp, self(tp.parent))
            case SuperType(thistp, supertp) as tp: derivedSuperType(tp, self(thistp), self(supertp))
            case ConstantType(Constant(_: Type) as const) as tp:
                classType = const.tpe
                classType1 = self(classType)
                if classType `eq` classType1: tp else: classType1
            case (tp: LazyRef):
                LazyRef: refCtx =>
                    witness val given_Context: Context = refCtx
                    ref1 = tp.ref
                    if refCtx.runId == mapCtx.runId: self(ref1)  # splice in new run into map context
                    else:
                        saved = mapCtx
                        mapCtx := mapCtx.fresh.setPeriod(Period(refCtx.runId, mapCtx.phaseId)).setRun(refCtx.run)
                        try: self(ref1)
                        finally: mapCtx := saved
            case (tp: ClassInfo): mapClassInfo(tp)
            case (tp: AndType): derivedAndType(tp, self(tp.tp1), self(tp.tp2))
            case (tp: OrType): derivedOrType(tp, self(tp.tp1), self(tp.tp2))
            case (tp: MatchType):
                bound1 = self(tp.bound)
                scrut1 = atVariance(0)(self(tp.scrutinee))
                derivedMatchType(tp, bound1, scrut1, tp.cases.mapConserve(self))
            case (tp: SkolemType): derivedSkolemType(tp, self(tp.info))
            case (tp: WildcardType): derivedWildcardType(tp, mapOver(tp.optBounds))
            case (tp: JavaArrayType): derivedJavaArrayType(tp, self(tp.elemType))
            case _: tp

        private def treeTypeMap = new TreeTypeMap(typeMap = self)
        open def mapOver(syms: List[Symbol]): List[Symbol] = mapSymbols(syms, treeTypeMap)

        open def mapOver(scope: Scope): Scope =
            elems = scope.toList
            elems1 = mapOver(elems)
            if (elems1 `eq` elems): scope else: newScopeWith(*elems1)

        open def mapOver(tree: Tree): Tree = treeTypeMap(tree)

        #[protected]# open def mapClassInfo(tp: ClassInfo): Type =
            """ Can be overridden. By default, only the prefix is mapped."""
            derivedClassInfo(tp, self(tp.prefix))

        open def andThen(f: Type => Type): TypeMap =
            new TypeMap:
                override def stopAt = thisMap.stopAt
                def apply(tp: Type) = f(thisMap(tp))

        override open def toString = s"{getClass.getSimpleName}@{hashCode}"  # otherwise would print as <function1>

    abstract class DeepTypeMap(using Context) extends TypeMap:
        """ A type map that maps also parents and self type of a ClassInfo"""
        override open def mapClassInfo(tp: ClassInfo): ClassInfo =
            prefix1 = self(tp.prefix)
            inContext(ctx.withOwner(tp.cls)):
                parents1 = tp.declaredParents.mapConserve(self)

                val selfInfo1: TypeOrSymbol =
                    match tp.selfInfo:
                    case (selfInfo: Type): inContext(ctx.withOwner(tp.cls))(self(selfInfo))
                    case selfInfo: selfInfo

                tp.derivedClassInfo(prefix1, parents1, tp.decls, selfInfo1)
    end DeepTypeMap

    @sharable object IdentityTypeMap extends TypeMap()(using NoContext):
        def apply(tp: Type): Type = tp

    abstract class ApproximatingTypeMap(using Context) extends TypeMap:
        """ A type map that approximates TypeBounds types depending on
            variance.

            if variance > 0 : approximate by upper bound
               variance < 0 : approximate by lower bound
               variance = 0 : propagate bounds to next outer level
        """
        private val thisMap: {self} = self

        #[protected]# open def range(lo: Type, hi: Type): Type =
            if variance > 0: hi
            else if variance < 0:
                if (lo `eq` defn.NothingType):
                    # Approximate by Nothing & hi instead of just Nothing, in case the
                    # approximated type is used as the prefix of another type (this would
                    # lead to a type with a `NoDenotation` denot and a possible
                    # MissingType in `TypeErasure#sigName`).
                    #
                    # Note that we cannot simply check for a `Nothing` prefix in
                    # `derivedSelect`, because the substitution might be done lazily (for
                    # example if Nothing is the type of a parameter being depended on in
                    # a MethodType)
                    #
                    # Test case in tests/pos/i23530.scala (and tests/pos/i23627.scala for
                    # the higher-kinded case which requires eta-expansion)
                    match hi.etaExpand:
                    case (expandedHi: HKTypeLambda):
                        expandedHi.derivedLambdaType(resType = AndType(lo, expandedHi.resType))
                    case _:
                        # simple-kinded case
                        AndType(lo, hi)
                else: lo
            else if lo `eq` hi: lo
            else: Range(lower(lo), upper(hi))

        #[protected]# open def emptyRange = range(defn.NothingType, defn.AnyType)

        #[protected]# open def lower(tp: Type): Type =
            match tp:
            case (tp: Range): tp.lo
            case _: tp

        #[protected]# open def upper(tp: Type): Type =
            match tp:
            case (tp: Range): tp.hi
            case _: tp

        #[protected]# open def rangeToBounds(tp: Type): Type =
            match tp:
            case Range(lo, hi): TypeBounds(lo, hi)
            case _: tp

        private var expandingBounds: Boolean := False

        #[protected]# open def useAlternate(tp: Type): Type = reapply(tp)
        """ Use an alterate type `tp` that replaces a range. This can happen if the
            prefix of a Select is a range and the selected symbol is an alias type
            or a value with a singleton type. In both cases we can forget the prefix
            and use the symbol's type.
        """

        open def isExpandingBounds: Boolean = expandingBounds
        """ Whether it is currently expanding bounds

            It is used to avoid following LazyRef in F-Bounds
        """

        #[protected]# open def expandBounds(tp: TypeBounds): Type =
            saved = expandingBounds
            expandingBounds := True
            res = range(atVariance(-variance)(reapply(tp.lo)), reapply(tp.hi))
            expandingBounds := saved
            res

        open def tryWiden(tp: NamedType, pre: Type): Type =
            """ Try to widen a named type to its info relative to given prefix `pre`, where possible.
                The possible cases are listed inline in the code.
            """
            match pre.member(tp.name):
            case (d: SingleDenotation):
                tp1 = d.info.dealiasKeepAnnots
                match tp1.stripAnnots:
                case TypeAlias(alias):
                    # if H#T = U, then for any x in L..H, x.T =:= U,
                    # hence we can replace with U under all variances
                    useAlternate(alias.rewrapAnnots(tp1))
                case (bounds: TypeBounds):
                    # If H#T = ? >: S <: U, then for any x in L..H, S <: x.T <: U,
                    # hence we can replace with S..U under all variances
                    expandBounds(bounds)
                case (info: SingletonType):
                    # if H#x: y.type, then for any x in L..H, x.type =:= y.type,
                    # hence we can replace with y.type under all variances
                    useAlternate(info)
                case _: NoType
            case _: NoType

        open def expandParam(tp: NamedType, pre: Type): Type =
            """ Expand parameter reference corresponding to prefix `pre`;
                If the expansion is a wildcard parameter reference, convert its
                underlying bounds to a range, otherwise return the expansion.
            """
            match tp.argForParam(pre):
            case TypeRef(`pre`, _) as arg if pre.isArgPrefixOf(arg.symbol):
                match arg.info:
                case (argInfo: TypeBounds): expandBounds(argInfo)
                case argInfo: useAlternate(arg)
            case (arg: TypeBounds): expandBounds(arg)
            case arg: useAlternate(arg)

        override #[protected]# open def derivedSelect(tp: NamedType, pre: Type): Type =
            """ Derived selection.
                @pre   the (upper bound of) prefix `pre` has a member named `tp.name`.
            """
            ctx.handleRecursive("derived select for approximation of", tp):
                if (pre `eq` tp.prefix): tp
                else:
                    match pre:
                    case Range(preLo, preHi):
                        forwarded = if (tp.symbol.isAllOf(ClassTypeParam)): expandParam(tp, preHi) else: tryWiden(tp, preHi)
                        forwarded.orElse:
                            range(super.derivedSelect(tp, preLo).loBound, super.derivedSelect(tp, preHi).hiBound)
                    case _:
                        match super.derivedSelect(tp, pre):
                        case TypeBounds(lo, hi): range(lo, hi)
                        case tp: tp

        override #[protected]# open def derivedRefinedType(tp: RefinedType, parent: Type, info: Type): Type =
            if ((parent `eq` tp.parent) and (info `eq` tp.refinedInfo)): tp
            else:
                match parent:
                case Range(parentLo, parentHi):
                    range(derivedRefinedType(tp, parentLo, info), derivedRefinedType(tp, parentHi, info))
                case _:
                    def propagate(lo: Type, hi: Type) =
                        range(derivedRefinedType(tp, parent, lo), derivedRefinedType(tp, parent, hi))

                    if (parent.isExactlyNothing): parent
                    else:
                        match info:
                        case Range(infoLo: TypeBounds, infoHi: TypeBounds):
                            assert(variance == 0)
                            if (not infoLo.isTypeAlias and not infoHi.isTypeAlias): propagate(infoLo, infoHi)
                            else: range(defn.NothingType, parent)
                        case Range(infoLo, infoHi): propagate(infoLo, infoHi)
                        case _: tp.derivedRefinedType(parent, tp.refinedName, info)

        override #[protected]# open def derivedRecType(tp: RecType, parent: Type): Type =
            if (parent `eq` tp.parent): tp
            else:
                match parent:
                case Range(lo, hi): range(tp.rebind(lo), tp.rebind(hi))
                case _: tp.rebind(parent)

        override #[protected]# open def derivedAlias(tp: AliasingBounds, alias: Type): Type =
            if (alias `eq` tp.alias): tp
            else:
                match alias:
                case Range(lo, hi):
                    if (variance > 0): TypeBounds(lo, hi) else: range(tp.derivedAlias(lo), tp.derivedAlias(hi))
                case _: tp.derivedAlias(alias)

        override #[protected]# open def derivedTypeBounds(tp: TypeBounds, lo: Type, hi: Type): Type =
            if ((lo `eq` tp.lo) and (hi `eq` tp.hi)): tp
            else if (isRange(lo) or isRange(hi)):
                if (variance > 0): TypeBounds(lower(lo), upper(hi))
                else: range(TypeBounds(upper(lo), lower(hi)), TypeBounds(lower(lo), upper(hi)))
            else: tp.derivedTypeBounds(lo, hi)

        override #[protected]# open def derivedSuperType(tp: SuperType, thistp: Type, supertp: Type): Type =
            if (isRange(thistp) or isRange(supertp)): emptyRange else: tp.derivedSuperType(thistp, supertp)

        override #[protected]# open def derivedAppliedType(tp: AppliedType, tycon: Type, args: List[Type]): Type =
            match tycon:
            case tr if tr.isRef(defn.FlexibleTypeSymbol):
                hi = args.head
                match hi:
                case Range(lo, hi):
                    # We know FlexibleType(t).hi = t and FlexibleType(t).lo = OrNull(t)
                    range(OrNull(lo), hi)
                case _: if (hi.isExactlyNothing): hi else: tp.derivedFlexibleType(hi)
            case Range(tyconLo, tyconHi):
                range(derivedAppliedType(tp, tyconLo, args), derivedAppliedType(tp, tyconHi, args))
            case _:
                if args.exists(isRange):
                    if variance > 0:
                        match tp.derivedAppliedType(tycon, args.map(rangeToBounds)):
                        case (tp1: AppliedType) if tp1.isUnreducibleWild and ctx.phase != checkCapturesPhase: ()
                        # don't infer a type that would trigger an error later in
                        # Checking.checkAppliedType; fall through to default handling instead
                        case tp1: return tp1
                    loBuf = new mutable.ListBuffer[Type]
                    hiBuf = new mutable.ListBuffer[Type]

                    # Given `C[A1, ..., An]` where some A's are ranges, try to find
                    # non-range arguments L1, ..., Ln and H1, ..., Hn such that
                    # C[L1, ..., Ln] <: C[H1, ..., Hn] by taking the right limits of
                    # ranges that appear in as co- or contravariant arguments.
                    # Fail for non-variant argument ranges (see use-site else branch below).
                    # If successful, the L-arguments are in loBut, the H-arguments in hiBuf.
                    # @return  operation succeeded for all arguments.
                    def distributeArgs(args: List[Type], tparams: List[ParamInfo]): Boolean =
                        match args:
                        case Range(lo, hi) :: args1:
                            v = tparams.head.paramVarianceSign
                            if (v == 0): False
                            else:
                                if (v > 0):
                                    loBuf += lo
                                    hiBuf += hi
                                else:
                                    loBuf += hi
                                    hiBuf += lo
                                distributeArgs(args1, tparams.tail)
                        case arg :: args1:
                            loBuf += arg; hiBuf += arg
                            distributeArgs(args1, tparams.tail)
                        case nil: True

                    if (distributeArgs(args, tyconTypeParams(tp))):
                        range(tp.derivedAppliedType(tycon, loBuf.toList), tp.derivedAppliedType(tycon, hiBuf.toList))
                    else if tycon.isLambdaSub or args.exists(isRangeOfNonTermTypes):
                        range(defn.NothingType, defn.AnyType)
                    else:
                        # See lampepfl/dotty#14152
                        range(defn.NothingType, tp.derivedAppliedType(tycon, args.map(rangeToBounds)))
                else: tp.derivedAppliedType(tycon, args)

        private def isRangeOfNonTermTypes(tp: Type): Boolean =
            match tp:
            case Range(lo, hi): not lo.isInstanceOf[TermType] or not hi.isInstanceOf[TermType]
            case _: False

        override #[protected]# open def derivedAndType(tp: AndType, tp1: Type, tp2: Type): Type =
            if (isRange(tp1) or isRange(tp2)): range(lower(tp1) & lower(tp2), upper(tp1) & upper(tp2))
            else: tp.derivedAndType(tp1, tp2)

        override #[protected]# open def derivedOrType(tp: OrType, tp1: Type, tp2: Type): Type =
            if (isRange(tp1) or isRange(tp2)): range(lower(tp1) | lower(tp2), upper(tp1) | upper(tp2))
            else: tp.derivedOrType(tp1, tp2)

        override #[protected]# open def derivedAnnotatedType(tp: AnnotatedType, underlying: Type, annot: Annotation): Type =
            match underlying:
            case Range(lo, hi): range(tp.derivedAnnotatedType(lo, annot), tp.derivedAnnotatedType(hi, annot))
            case _:
                if (underlying.isExactlyNothing): underlying else: tp.derivedAnnotatedType(underlying, annot)

        override #[protected]# open def derivedCapturingType(tp: Type, parent: Type, refs: CaptureSet): Type =  # TODO ^^^ handle ranges in capture sets as well
            match parent:
            case Range(lo, hi): range(derivedCapturingType(tp, lo, refs), derivedCapturingType(tp, hi, refs))
            case _: tp.derivedCapturingType(parent, refs)

        override #[protected]# open def derivedWildcardType(tp: WildcardType, bounds: Type): WildcardType =
            tp.derivedWildcardType(rangeToBounds(bounds))

        override #[protected]# open def derivedMatchType(tp: MatchType, bound: Type, scrutinee: Type, cases: List[Type]): Type =
            match bound:
            case Range(lo, hi):
                range(derivedMatchType(tp, lo, scrutinee, cases), derivedMatchType(tp, hi, scrutinee, cases))
            case _:
                match scrutinee:
                case Range(lo, hi): range(bound.bounds.lo, bound.bounds.hi)
                case _:
                    if cases.exists(isRange):
                        Range(
                            tp.derivedMatchType(bound, scrutinee, cases.map(lower)),
                            tp.derivedMatchType(bound, scrutinee, cases.map(upper))
                        )
                    else: tp.derivedMatchType(bound, scrutinee, cases)

        # By definition, a skolem is neither a subtype nor a supertype of a
        # different skolem. So, regardless of `variance`, we cannot return a
        # fresh skolem when approximating an existing skolem, we can only return
        # a range.
        override #[protected]# open def derivedSkolemType(tp: SkolemType, info: Type): Type =
            if info `eq` tp.info: tp else: range(defn.NothingType, info)

        override #[protected]# open def derivedClassInfo(tp: ClassInfo, pre: Type): Type =
            assert(not isRange(pre))
            # we don't know what to do here; this case has to be handled in subclasses
            # (typically by handling ClassInfo's specially, in case they can be encountered).
            tp.derivedClassInfo(pre)

        override #[protected]# open def derivedLambdaType(tp: LambdaType)(formals: List[tp.PInfo], restpe: Type): Type =
            match restpe:
            case Range(lo, hi): range(derivedLambdaType(tp)(formals, lo), derivedLambdaType(tp)(formals, hi))
            case _:
                if formals.exists(isRange):
                    range(
                        derivedLambdaType(tp)(formals.map(upper(_).asInstanceOf[tp.PInfo]), restpe),
                        derivedLambdaType(tp)(formals.map(lower(_).asInstanceOf[tp.PInfo]), restpe)
                    )
                else: tp.derivedLambdaType(tp.paramNames, formals, restpe)

        override #[protected]# open def mapOverTypeVar(tp: TypeVar) =
            inst = tp.instanceOpt
            if not inst.exists: tp
            else:
                # We can keep the original type var if its instance is not transformed
                # by the ApproximatingTypeMap. This allows for simpler bounds and for
                # derivedSkolemType to retain more skolems, by keeping the info unchanged.
                res = apply(inst)
                if res `eq` inst: tp else: res

        #[protected]# open def reapply(tp: Type): Type = apply(tp)

    case class Range(lo: Type, hi: Type) extends UncachedGroundType:
        """ A range of possible types between lower bound `lo` and upper bound `hi`.
            Only used internally in `ApproximatingTypeMap`.
        """
        assert(not lo.isInstanceOf[Range])
        assert(not hi.isInstanceOf[Range])

    open class AvoidWildcardsMap(using Context) extends ApproximatingTypeMap:
        """ Approximate wildcards by their bounds"""
        #[protected]# open def mapWild(t: WildcardType) =
            bounds = t.effectiveBounds
            range(atVariance(-variance)(apply(bounds.lo)), apply(bounds.hi))

        open def apply(t: Type): Type =
            match t:
            case (t: WildcardType): mapWild(t)
            case _: mapOver(t)

    # ----- TypeAccumulators ----------------------------------------------------

    abstract class TypeAccumulator[T]()(using #[protected]# val accCtx: Context) extends VariantTraversal, ((T, Type) => T):
        def apply(x: T, tp: Type): T
        #[protected]# open def applyToAnnot(x: T, annot: Annotation): T = x  # don't go into annotations

        #[protected]# open def applyToPrefix(x: T, tp: NamedType): T =
            """ A prefix is never contravariant. Even if say `p.A` is used in a contravariant
                context, we cannot assume contravariance for `p` because `p`'s lower
                bound might not have a binding for `A`, since the lower bound could be `Nothing`.
                By contrast, covariance does translate to the prefix, since we have that
                if `p <: q` then `p.A <: q.A`, and well-formedness requires that `A` is a member
                of `p`'s upper bound.
                Overridden in OrderingConstraint's ConstraintAwareTraversal, where a
                more relaxed scheme is used.
            """
            atVariance(variance `max` 0)(self(x, tp.prefix))

        open def foldOver(x: T, tp: Type): T =
            record(s"foldOver {getClass}")
            record(s"foldOver total")
            match tp:
            case (tp: NamedType):
                if stopBecauseStaticOrLocal(tp): x
                else:
                    tp1 = tp.prefix.lookupRefined(tp.name)
                    if (tp1.exists): self(x, tp1) else: applyToPrefix(x, tp)
            case AppliedType(tycon, args) as tp:
                @tailrec def foldArgs(x: T, tparams: List[ParamInfo], args: List[Type]): T =
                    if (args.isEmpty or tparams.isEmpty): x
                    else:
                        tparam = tparams.head

                        acc =
                            match args.head:
                            case (arg: TypeBounds): self(x, arg)
                            case arg: atVariance(variance * tparam.paramVarianceSign)(self(x, arg))

                        foldArgs(acc, tparams.tail, args.tail)

                foldArgs(self(x, tycon), tyconTypeParams(tp), args)
            case (_: BoundType) | (_: ThisType): x
            case (tp: LambdaType):
                restpe = tp.resultType
                saved = variance
                variance := if (defn.MatchCase.isInstance(restpe)): 0 else: -variance
                y = foldOver(x, tp.paramInfos)
                variance := saved
                self(y, restpe)
            case (tp: TypeVar): self(x, tp.underlying)
            case ExprType(restpe): self(x, restpe)
            case TypeBounds(lo, hi) as bounds:
                if (lo `eq` hi): atVariance(0)(self(x, lo))
                else:
                    variance := -variance
                    y = self(x, lo)
                    variance := -variance
                    self(y, hi)
            case (tp: AndType): self(self(x, tp.tp1), tp.tp2)
            case (tp: OrType): self(self(x, tp.tp1), tp.tp2)
            case (tp: MatchType):
                x1 = self(x, tp.bound)
                x2 = atVariance(0)(self(x1, tp.scrutinee))
                foldOver(x2, tp.cases)
            case CapturingType(parent, refs):
                (self(x, parent) /: refs.elems)((x, elem) => self(x, elem.coreType))
            case AnnotatedType(underlying, annot): self(applyToAnnot(x, annot), underlying)
            case (tp: ProtoType): tp.fold(x, self)
            case (tp: RefinedType): self(self(x, tp.parent), tp.refinedInfo)
            case (tp: WildcardType): self(x, tp.optBounds)
            case ClassInfo(prefix, _, _, _, _) as tp: self(x, prefix)
            case (tp: JavaArrayType): self(x, tp.elemType)
            case (tp: SkolemType): self(x, tp.info)
            case SuperType(thistp, supertp): self(self(x, thistp), supertp)
            case (tp: LazyRef): self(x, tp.ref)
            case (tp: RecType): self(x, tp.parent)
            case _: x

        @tailrec def foldOver(x: T, ts: List[Type]): T =
            match ts:
            case t :: ts1: foldOver(apply(x, t), ts1)
            case nil: x

    abstract class TypeTraverser(using Context) extends TypeAccumulator[Unit]:
        def traverse(tp: Type): Unit
        open def apply(x: Unit, tp: Type): Unit = traverse(tp)
        #[protected]# open def traverseChildren(tp: Type): Unit = foldOver((), tp)

    open class ExistsAccumulator(p: Type => Boolean, override open val stopAt: StopAt, forceLazy: Boolean)(using Context) extends TypeAccumulator[Boolean]:
        open def apply(x: Boolean, tp: Type): Boolean =
            x or p(tp) or (forceLazy or not tp.isInstanceOf[LazyRef]) and foldOver(x, tp)

    open class ForeachAccumulator(p: Type => Unit, override open val stopAt: StopAt)(using Context) extends TypeAccumulator[Unit]:
        open def apply(x: Unit, tp: Type): Unit = foldOver(p(tp), tp)

    open class NamedPartsAccumulator(p: NamedType => Boolean)(using Context) extends TypeAccumulator[List[NamedType]]:
        open def maybeAdd(xs: List[NamedType], tp: NamedType): List[NamedType] = if p(tp): tp :: xs else: xs
        open val seen = mutable.Set.empty[Type]

        open def apply(xs: List[NamedType], tp: Type): List[NamedType] =
            if seen.contains(tp): xs
            else:
                seen += tp
                match tp:
                case (tp: TypeRef): foldOver(maybeAdd(xs, tp), tp)
                case (tp: ThisType): apply(xs, tp.tref)
                case NoPrefix: foldOver(xs, tp)
                case (tp: TermRef): apply(foldOver(maybeAdd(xs, tp), tp), tp.underlying)
                case (tp: AppliedType): foldOver(xs, tp)
                case TypeBounds(lo, hi): apply(apply(xs, lo), hi)
                case (tp: ParamRef): apply(xs, tp.underlying)
                case (tp: ConstantType): apply(xs, tp.underlying)
                case _: foldOver(xs, tp)
    end NamedPartsAccumulator

    open class isGroundAccumulator(using Context) extends TypeAccumulator[Boolean]:
        open def apply(x: Boolean, tp: Type): Boolean =
            x and:
                match tp:
                case (_: TypeParamRef): False
                case (tp: TypeVar): apply(x, tp.underlying)
                case (tp: AppliedType): tp.isGround(self)
                case _: foldOver(x, tp)

    open class TypeSizeAccumulator(using Context) extends TypeAccumulator[Int]:
        var seen := new mutable.HashSet[Type](initialCapacity = 8, mutable.HashSet.defaultLoadFactor)

        open def apply(n: Int, tp: Type): Int =
            match tp:
            case (tp: AppliedType) if defn.isTupleNType(tp): foldOver(n + 1, tp.toNestedPairs)
            case (tp: AppliedType):
                tpNorm = tp.tryNormalize
                if tpNorm.exists: apply(n, tpNorm) else: foldOver(n + 1, tp)
            case (tp: RefinedType): foldOver(n + 1, tp)
            case (tp: TypeRef) if tp.info.isTypeAlias: apply(n, tp.superType)
            case (tp: TypeParamRef):
                if seen.contains(tp): n
                else:
                    seen += tp
                    bounds = TypeComparer.bounds(tp)
                    loSize = apply(n, bounds.lo)
                    hiSize = apply(n, bounds.hi)
                    hiSize `max` loSize
            case (tp: LazyRef):
                if seen.contains(tp): n
                else:
                    seen += tp
                    foldOver(n, tp)
            case _: foldOver(n, tp)

    open class CoveringSetAccumulator(using Context) extends TypeAccumulator[Set[Symbol]]:
        var seen := new mutable.HashSet[Type](initialCapacity = 8, mutable.HashSet.defaultLoadFactor)

        open def apply(cs: Set[Symbol], tp: Type): Set[Symbol] =
            if seen.contains(tp): cs
            else:
                seen += tp
                match tp:
                case tp if tp.isExactlyAny or tp.isExactlyNothing: cs
                case (tp: AppliedType): foldOver(cs + tp.typeSymbol, tp)
                case (tp: RefinedType): foldOver(cs + tp.typeSymbol, tp)
                case (tp: TypeRef) if tp.info.isTypeAlias: apply(cs, tp.superType)
                case (tp: TypeRef) if tp.symbol.isClass: foldOver(cs + tp.typeSymbol, tp)
                case (tp: TermRef):
                    tsym = if (tp.termSymbol.`is`(Param)): tp.underlying.typeSymbol else: tp.termSymbol
                    foldOver(cs + tsym, tp)
                case (tp: TypeParamRef): apply(cs, TypeComparer.bounds(tp))
                case other: foldOver(cs, tp)

    object VarianceMap:
        opaque type VarianceMap[K <: AnyRef] = SimpleIdentityMap[K, Integer]
        """ An immutable map representing the variance of keys of type `K`"""

        def empty[K <: AnyRef]: VarianceMap[K] = SimpleIdentityMap.empty[K]

        extension [K <: AnyRef](vmap: VarianceMap[K]):
            inline def underlying: SimpleIdentityMap[K, Integer] = vmap
            """ The backing map used to implement this VarianceMap."""

            def recordLocalVariance(k: K, localVariance: Int): VarianceMap[K] =
                """ Return a new map taking into account that K appears in a
                    {co,contra,in}-variant position if `localVariance` is {positive,negative,zero}.
                """
                previousVariance = vmap(k)
                if previousVariance == None: vmap.updated(k, localVariance)
                else if previousVariance == localVariance or previousVariance == 0: vmap
                else: vmap.updated(k, 0)

            def computedVariance(k: K): Integer | Null =
                """ Return the variance of `k`:
                    - A positive value means that `k` appears only covariantly.
                    - A negative value means that `k` appears only contravariantly.
                    - A zero value means that `k` appears both covariantly and
                      contravariantly, or appears invariantly.
                    - A null value means that `k` does not appear at all.
                """
                vmap(k)

    from VarianceMap export VarianceMap

    #   ----- Name Filters --------------------------------------------------

    abstract class NameFilter:
        """ A name filter selects or discards a member name of a type `pre`.
            To enable efficient caching, name filters have to satisfy the
            following invariant: If `keep` is a name filter, and `pre` has
            class `C` as a base class, then

              keep(pre, name)  implies  keep(C.this, name)
        """
        def apply(pre: Type, name: Name)(using Context): Boolean

        def isStable: Boolean
        """ Filter does not need to be rechecked with full prefix, if it
            has been already checked for the class denotation of the prefix
        """

    object abstractTypeNameFilter extends NameFilter:
        """ A filter for names of abstract types of a given type"""
        def apply(pre: Type, name: Name)(using Context): Boolean =
            name.isTypeName and:
                mbr = pre.nonPrivateMember(name)
                mbr.symbol.`is`(Deferred) and mbr.info.isInstanceOf[RealTypeBounds]

        def isStable = False

    object nonClassTypeNameFilter extends NameFilter:
        """ A filter for names of abstract types of a given type"""
        def apply(pre: Type, name: Name)(using Context): Boolean =
            name.isTypeName and:
                mbr = pre.member(name)
                mbr.symbol.isType and not mbr.symbol.isClass

        def isStable = False

    object abstractTermNameFilter extends NameFilter:
        """ A filter for names of deferred term definitions of a given type"""
        def apply(pre: Type, name: Name)(using Context): Boolean =
            name.isTermName and pre.nonPrivateMember(name).hasAltWith(_.symbol.`is`(Deferred))

        def isStable = False

    object typeAliasNameFilter extends NameFilter:
        """ A filter for names of type aliases of a given type"""
        def apply(pre: Type, name: Name)(using Context): Boolean =
            name.isTypeName and:
                mbr = pre.nonPrivateMember(name)
                mbr.symbol.isAliasType

        def isStable = False

    object typeNameFilter extends NameFilter:
        def apply(pre: Type, name: Name)(using Context): Boolean = name.isTypeName
        def isStable = True

    object fieldFilter extends NameFilter:
        def apply(pre: Type, name: Name)(using Context): Boolean =
            name.isTermName and pre.member(name).hasAltWith(not _.symbol.`is`(Method))

        def isStable = True

    object takeAllFilter extends NameFilter:
        def apply(pre: Type, name: Name)(using Context): Boolean = name != nme.CONSTRUCTOR
        def isStable = True

    object implicitFilter extends NameFilter:
        def apply(pre: Type, name: Name)(using Context): Boolean = True
        """ A dummy filter method.
            Implicit filtering is handled specially in computeMemberNames, so
            no post-filtering is needed.
        """

        def isStable = True

    # ----- Dealias keep flags --------------------------------------------

    private type Keeps = Int
    private val KeepNothing = 0
    private val KeepAnnots = 1
    private val KeepRefiningAnnots = 2
    private val KeepOpaques = 4
    # ----- Debug ---------------------------------------------------------

    @sharable var debugTrace: Boolean := False
    val watchList: List[TypeName] = List[String]() `map` (_.toTypeName)

    def isWatched(tp: Type)(using Context): Boolean =
        match tp:
        case (ref: TypeRef): watchList `contains` ref.name
        case _: False

    # ----- Helpers and Decorator implicits --------------------------------------

    extension (tps1: List[Type]):
        @tailrec def hashIsStable: Boolean =
            tps1.isEmpty or tps1.head.hashIsStable and tps1.tail.hashIsStable

        @tailrec def equalElements(tps2: List[Type], bs: BinderPairs): Boolean =
            (tps1 `eq` tps2)
            or (if (tps1.isEmpty): tps2.isEmpty else: tps2.nonEmpty and tps1.head.equals(tps2.head, bs) and tps1.tail.equalElements(tps2.tail, bs))

    private val keepAlways: AnnotatedType => Context ?=> Boolean = _ => True
    private val keepNever: AnnotatedType => Context ?=> Boolean = _ => False
    private val keepIfRefining: AnnotatedType => Context ?=> Boolean = _.isRefining
    val isBounds: Type => Boolean = _.isInstanceOf[TypeBounds]
