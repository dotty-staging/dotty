# package dotty.tools
# package dotc
# package core
from .Types import *
from .Contexts import *
from .Symbols import *
from .Flags import *
from .Names import *
from .NameOps import *
from .Denotations import *
from .Decorators import *
from .Phases import gettersPhase, elimByNamePhase
from .StdNames import nme
from .TypeOps import refineUsingParent
from .collection import mutable
from .util import Stats, NoSourcePosition, EqHashMap
from .config import Config
from .config.Feature import migrateTo3, sourceVersion
from .config.Printers import subtyping, gadts, matchTypes, capt, noPrinter
from .config import SourceVersion
from .TypeErasure import erasedLub, erasedGlb
from .TypeApplications import *
from .Variances import Variance, variancesConform
from .Constants import Constant
from .typer.ProtoTypes import constrained
from .typer.Applications import productSelectorTypes
from .reporting import trace
from .annotation import constructorOnly
from .cc import *
from .Capabilities import Capability
from .NameKinds import WildcardParamName
from .MatchTypes import isConcrete
from .reporting.Message import Note
from .reporting import IllegalVarianceInSpecializedTraitsNote
from scala.util import boundary
from .boundary import `break`
from .dotty.tools.dotc.transform import Specialization
from .dotty.tools.dotc.transform import DesugarSpecializedTraits
from scala.util.control import NonFatal

open class TypeComparer(@constructorOnly initctx: Context) extends ConstraintHandling, PatternTypeConstrainer:
    """ Provides methods to compare types."""
    from .TypeComparer import *
    Stats.record("TypeComparer")
    private var myContext: Context := initctx
    open def comparerContext: Context = myContext
    #[protected]# witness def given_Context[DummySoItsADef]: Context = myContext
    #[protected]# var state: TyperState := compiletime.uninitialized
    open def constraint: Constraint = state.constraint
    open def constraint_=(c: Constraint): Unit = state.constraint := c

    open def init(c: Context): Unit =
        myContext := c
        state := c.typerState
        monitored := False
        GADTused := False
        opaquesUsed := False
        recCount := 0
        appliedRecCount := 0
        appliedMonitored := False
        needsGc := False
        maxErrorLevel := -1
        errorNotes := Nil
        undoLog.clear()
        frozenConstraint := False
        if Config.checkTypeComparerReset: checkReset()

    private var pendingSubTypes: mutable.Set[(Type, Type)] | Null := None

    private var pendingAppliedTypeParamRefs: mutable.Set[(TypeParamRef, List[Type], AppliedType, Boolean, Constraint)] | Null :=
        None
    """ Tracks the `(tycon, args, other, fromBelow, constraint)` tuples currently
        being compared by [[compareAppliedTypeParamRef]] to guard against infinite recursion.
        See https://github.com/scala/scala3/issues/24537.
    """

    private var appliedRecCount := 0
    private var appliedMonitored := False

    private inline def guardAppliedTypeParamRef(tycon: TypeParamRef, args: List[Type], other: AppliedType, fromBelow: Boolean)(inline op: Boolean): Boolean =
        def monitoredAppliedTypeParamRef =
            if pendingAppliedTypeParamRefs == None:
                pendingAppliedTypeParamRefs :=
                    mutable.Set.empty[(TypeParamRef, List[Type], AppliedType, Boolean, Constraint)]
            key = (tycon, args, other, fromBelow, constraint)
            not pendingAppliedTypeParamRefs.nn.contains(key) and:
                pendingAppliedTypeParamRefs.nn += key
                try: op
                finally: pendingAppliedTypeParamRefs.nn -= key

        appliedRecCount += 1
        try:
            if appliedRecCount >= Config.LogPendingAppliedTypeParamRefsThreshold: appliedMonitored := True
            if appliedMonitored: monitoredAppliedTypeParamRef else: op
        finally: appliedRecCount -= 1

    private var recCount := 0
    private var monitored := False
    private var maxErrorLevel: Int := -1
    #[protected]# var errorNotes: List[(Int, Note)] := Nil
    open val undoLog = mutable.ArrayBuffer.empty[() => Unit]
    private var needsGc := False
    private var canCompareAtoms: Boolean := True  # used for internal consistency checking

    private var GADTused: Boolean := False
    """ Indicates whether the subtype check used GADT bounds"""

    private var opaquesUsed: Boolean := False
    """ Indicates whether the subtype check used opaque types"""

    private var myInstance: TypeComparer := self
    open def currentInstance: TypeComparer = myInstance

    open def subtypeCheckInProgress: Boolean =
        """ Is a subtype check in progress? In that case we may not
            permanently instantiate type variables, because the corresponding
            constraint might still be retracted and the instantiation should
            then be reversed.
        """
        result = recCount > 0
        if (result):
            constr.println("*** needsGC ***")
            needsGc := True
        result

    private var successCount := 0
    """ For statistics: count how many isSubTypes are part of successful comparisons"""

    private var totalCount := 0
    #[protected]# open val AnyClass = defn.AnyClass
    #[protected]# open val AnyKindClass = defn.AnyKindClass
    #[protected]# open val NothingClass = defn.NothingClass
    #[protected]# open val NullClass = defn.NullClass
    #[protected]# open val ObjectClass = defn.ObjectClass
    #[protected]# open val AnyType = AnyClass.typeRef
    #[protected]# open val AnyKindType = AnyKindClass.typeRef
    #[protected]# open val NothingType = NothingClass.typeRef

    override open def checkReset() =
        super.checkReset()
        match pendingSubTypes:
        case None: ()
        case ps: assert(ps.isEmpty)
        match pendingAppliedTypeParamRefs:
        case None: ()
        case ps: assert(ps.isEmpty)
        assert(canCompareAtoms == True)
        assert(successCount == 0)
        assert(totalCount == 0)
        assert(approx == ApproxState.Fresh)
        assert(leftRoot == None)
        assert(frozenGadt == False)

    private def GADTusage(sym: Symbol): {True} = recordGadtUsageIf(not sym.owner.isConstructor)
    """ Record that GADT bounds of `sym` were used in a subtype check.
        But exclude constructor type parameters, as these are aliased
        to the corresponding class parameters, which does not constitute
        a true usage of a GADT symbol.
    """

    private def recordGadtUsageIf(cond: Boolean): {True} =
        if cond: GADTused := True
        True

    private def isBottom(tp: Type) = tp.widen.isRef(NothingClass)
    #[protected]# open def gadtBounds(sym: Symbol)(using Context) = ctx.gadt.bounds(sym)

    #[protected]# open def gadtAddBound(sym: Symbol, b: Type, isUpper: Boolean): Boolean =
        ctx.gadtState.addBound(sym, b, isUpper)

    #[protected]# open def typeVarInstance(tvar: TypeVar)(using Context): Type = tvar.underlying

    # Subtype testing `<:<`

    open def topLevelSubType(tp1: Type, tp2: Type): Boolean =
        if (tp2 `eq` NoType): return False
        if ((tp2 `eq` tp1) or (tp2 `eq` WildcardType)): return True
        try: isSubType(tp1, tp2)
        finally:
            monitored := False
            if (Config.checkConstraintsSatisfiable): assert(isSatisfiable, constraint.show)

    open def necessarySubType(tp1: Type, tp2: Type): Boolean =
        saved = myNecessaryConstraintsOnly
        myNecessaryConstraintsOnly := True
        try: topLevelSubType(tp1, tp2)
        finally: myNecessaryConstraintsOnly := saved

    open def testSubType(tp1: Type, tp2: Type): CompareResult =
        GADTused := False
        opaquesUsed := False
        errorNotes := Nil
        if not topLevelSubType(tp1, tp2): CompareResult.Fail(errorNotes.map(_._2))  # we cast on GADTused, so handles if both are used
        else if GADTused: CompareResult.OKwithGADTUsed
        else if opaquesUsed: CompareResult.OKwithOpaquesUsed
        else: CompareResult.OK

    private var approx: ApproxState := ApproxState.Fresh
    """ The current approximation state. See `ApproxState`."""

    #[protected]# open def approxState: ApproxState = approx

    private var leftRoot: Type | Null := None
    """ The original left-hand type of the comparison. Gets reset
        every time we compare components of the previous pair of types.
        This type is used for capture conversion in `isSubArgs`.
    """

    private var frozenGadt := False
    """ Are we forbidden from recording GADT constraints?"""

    private inline def inFrozenGadt[T](inline op: T): T = inFrozenGadtIf(True)(op)

    private var joined := False
    """ A flag to prevent recursive joins when comparing AndTypes on the left"""

    private var sameLevel := 0
    """ A variable to keep track of number of outstanding isSameType tests"""

    private var sames: util.EqHashMap[Type, Type] | Null := None
    """ A map that records successful isSameType comparisons.
        Used together with `sameLevel` to avoid exponential blowUp of isSameType
        comparisons for deeply nested invariant applied types.
    """

    open val startSameTypeTrackingLevel = 3
    """ The `sameLevel` nesting depth from which on we want to keep track
        of isSameTypes suucesses using `sames`
    """

    private inline def inFrozenGadtIf[T](cond: Boolean)(inline op: T): T =
        savedFrozenGadt = frozenGadt
        frozenGadt ||= cond
        try: op
        finally: frozenGadt := savedFrozenGadt

    private inline def inFrozenGadtAndConstraint[T](inline op: T): T =
        inFrozenGadtIf(True)(inFrozenConstraint(op))

    extension (sym: Symbol):
        private inline def onGadtBounds(inline op: TypeBounds => Boolean): Boolean =
            bounds = gadtBounds(sym)
            bounds != None and op(bounds)

    private inline def comparingTypeLambdas(tl1: TypeLambda, tl2: TypeLambda)(op: => Boolean): Boolean =
        comparingTypeLambda(tl1)(comparingTypeLambda(tl2)(op))

    private inline def comparingTypeLambda(tl: TypeLambda)(op: => Boolean): Boolean =
        saved = comparedTypeLambdas
        comparedTypeLambdas += tl
        try: op
        finally: comparedTypeLambdas := saved

    #[protected]# open def isSubType(tp1: Type, tp2: Type, a: ApproxState): Boolean =
        savedApprox = approx
        savedLeftRoot = leftRoot
        if (a == ApproxState.Fresh):
            self.approx := ApproxState.`None`
            self.leftRoot := tp1
        else: self.approx := a
        try: recur(tp1, tp2)
        finally:
            self.approx := savedApprox
            self.leftRoot := savedLeftRoot

    open def isSubType(tp1: Type, tp2: Type): Boolean = isSubType(tp1, tp2, ApproxState.Fresh)

    override #[protected]# open def isSub(tp1: Type, tp2: Type)(using Context): Boolean =
        isSubType(tp1, tp2)

    #[protected]# open def recur(tp1: Type, tp2: Type): Boolean =
        """ The inner loop of the isSubType comparison.
            Recursive calls from recur should go to recur directly if the two types
            compared in the callee are essentially the same as the types compared in the
            caller. "The same" means: represent essentially the same sets of values.
           `recur` should not be used to compare components of types. In this case
            one should use `isSubType(_, _)`.
            `recur` should also not be used to compare approximated versions of the original
            types (as when we go from an abstract type to one of its bounds). In that case
            one should use `isSubType(_, _, a)` where `a` defines the kind of approximation.

            Note: Logically, `recur` could be nested in `isSubType`, which would avoid
            the instance state consisting `approx` and `leftRoot`. But then the implemented
            code would have two extra parameters for each of the many calls that go from
            one sub-part of isSubType to another.
        """
        trace(s"isSubType {traceInfo(tp1, tp2)}{approx.show}", subtyping):
            def monitoredIsSubType =
                if (pendingSubTypes == None):
                    pendingSubTypes := mutable.Set.empty[(Type, Type)]
                    report.log:
                        s"!!! deep subtype recursion involving {tp1.show} <:< {tp2.show}, constraint = {state.constraint.show}"
                    report.log(s"!!! constraint = {constraint.show}")
                    #if (ctx.settings.YnoDeepSubtypes.value) {
                    #  new Error("deep subtype").printStackTrace()
                    #}
                    assert(not ctx.settings.YnoDeepSubtypes.value)
                    if (Config.traceDeepSubTypeRecursions and not self.isInstanceOf[ExplainingTypeComparer]):
                        report.log(explained(_.isSubType(tp1, tp2, approx), short = False))

                # Eliminate LazyRefs before checking whether we have seen a type before
                normalize =
                    new TypeMap:
                        val DerefLimit = 10
                        var derefCount := 0

                        def apply(t: Type) =
                            match t:
                            case (t: LazyRef):
                                # Dereference a lazyref to detect underlying matching types, but
                                # be careful not to get into an infinite recursion. If recursion count
                                # exceeds `DerefLimit`, approximate with `t` instead.
                                derefCount += 1
                                if t.evaluating or derefCount >= DerefLimit: t
                                else:
                                    try: mapOver(t.ref)
                                    finally: derefCount -= 1
                            case (tp: TypeVar): tp
                            case _: mapOver(t)

                p = (normalize(tp1), normalize(tp2))
                not pendingSubTypes.nn.contains(p) and:
                    try:
                        pendingSubTypes.nn += p
                        firstTry
                    finally: pendingSubTypes.nn -= p

            def firstTry: Boolean =
                match tp2:
                case (tp2: NamedType):
                    def compareNamed(tp1: Type, tp2: NamedType): Boolean =
                        ctx = comparerContext
                        witness val given_Context: Context = ctx  # optimization for performance
                        info2 = tp2.info

                        def hasStablePrefix(tp: NamedType) =
                            """ Does `tp2` have a stable prefix?
                                If that's not the case, following an alias via asSeenFrom could be lossy
                                so we should not conclude `false` if comparing aliases fails.
                                See pos/i17064.scala for a test case
                            """
                            tp.prefix.isStable

                        match info2:
                        case (info2: TypeAlias):
                            if recur(tp1, info2.alias): return True
                            if tp2.asInstanceOf[TypeRef].canDropAlias and hasStablePrefix(tp2): return False
                        case _: ()
                        match tp1:
                        case (tp1: NamedType):
                            match tp1.info:
                            case (info1: TypeAlias):
                                if recur(info1.alias, tp2): return True
                                if tp1.asInstanceOf[TypeRef].canDropAlias and hasStablePrefix(tp2): return False
                            case _: ()
                            sym2 = tp2.symbol
                            var sym1 := tp1.symbol
                            if (sym1.`is`(ModuleClass) and sym2.`is`(ModuleVal)):
                                # For convenience we want X$ <:< X.type
                                # This is safe because X$ self-type is X.type
                                sym1 := sym1.companionModule
                            if (sym1 `ne` NoSymbol) and (sym1 `eq` sym2):  # class types don't subtype each other
                                ctx.erasedTypes or sym1.isStaticOwner or isSubPrefix(tp1.prefix, tp2.prefix) or thirdTryNamed(tp2)
                            else:
                                (tp1.name `eq` tp2.name) and not sym1.`is`(Private) and tp2.isPrefixDependentMemberRef and isSubPrefix(tp1.prefix, tp2.prefix) and tp1.signature == tp2.signature and not (sym1.isClass and sym2.isClass)
                                or thirdTryNamed(tp2)
                        case _: secondTry
                    end compareNamed

                    # See the documentation of `FromJavaObjectSymbol`
                    if not ctx.erasedTypes and tp2.isFromJavaObject: recur(tp1, defn.AnyType)
                    else: compareNamed(tp1, tp2)
                case (tp2: ProtoType): isMatchedByProto(tp2, tp1)
                case (tp2: BoundType): tp2 == tp1 or secondTry
                case (tp2: TypeVar): recur(tp1, typeVarInstance(tp2))
                case (tp2: WildcardType):
                    def compareWild =
                        match tp2.optBounds:
                        case TypeBounds(_, hi): recur(tp1, hi)
                        case NoType: True

                    compareWild
                case (tp2: LazyRef): isBottom(tp1) or not tp2.evaluating and recur(tp1, tp2.ref)
                case CapturingType(_, _): secondTry
                case (tp2: AnnotatedType) if not tp2.isRefining: recur(tp1, tp2.parent)
                case (tp2: ThisType):
                    def compareThis =
                        cls2 = tp2.cls
                        match tp1:
                        case (tp1: ThisType): tp1.cls `eq` cls2
                        case (tp1: NamedType) if cls2.`is`(Module) and cls2.eq(tp1.typeSymbol):
                            cls2.isStaticOwner or recur(tp1.prefix, cls2.owner.thisType) or secondTry
                        case _: secondTry

                    compareThis
                case (tp2: SuperType):
                    def compareSuper =
                        match tp1:
                        case (tp1: SuperType): recur(tp1.thistpe, tp2.thistpe) and isSameType(tp1.supertpe, tp2.supertpe)
                        case _: secondTry

                    compareSuper
                case AndType(tp21, tp22): recur(tp1, tp21) and recur(tp1, tp22)
                case OrType(tp21, tp22):
                    if (tp21.stripTypeVar `eq` tp22.stripTypeVar): recur(tp1, tp21) else: secondTry
                case TypeErasure.ErasedValueType(tycon1, underlying2):
                    def compareErasedValueType =
                        match tp1:
                        case TypeErasure.ErasedValueType(tycon2, underlying1):
                            (tycon1.symbol `eq` tycon2.symbol) and isSubType(underlying1, underlying2)
                        case _: secondTry

                    compareErasedValueType
                case ConstantType(v2):
                    match tp1:
                    case ConstantType(v1): v1 == v2 and recur(v1.tpe, v2.tpe)
                    case _: secondTry
                case (tp2: AnyConstantType):
                    if (tp2.tpe.exists): recur(tp1, tp2.tpe)
                    else:
                        match tp1:
                        case (tp1: ConstantType):
                            tp2.tpe := tp1
                            True
                        case _: secondTry
                case (_: FlexType): True
                case _: secondTry

            def secondTry: Boolean =
                match tp1:
                case (tp1: NamedType):
                    match tp1.info:
                    case (info1: TypeAlias):
                        if (recur(info1.alias, tp2)): return True
                        if (tp1.prefix.isStable): return tryLiftedToThis1
                    case _:
                        if isCaptureVarComparison:
                            return CCState.withGlobalCapAsRoot(subCaptures(tp1.captureSet, tp2.captureSet))
                        if (tp1 `eq` NothingType) or isBottom(tp1): return True
                    thirdTry
                case (tp1: TypeParamRef):
                    def flagNothingBound =
                        if (not frozenConstraint and isBottom(tp2) and state.isGlobalCommittable):
                            def msg = s"!!! instantiated to Nothing: {tp1}, constraint = {constraint.show}"
                            if (Config.failOnInstantiationToNothing): assert(False, msg) else: report.log(msg)
                        True

                    def compareTypeParamRef =
                        assumedTrue(tp1) or tp2.dealias.matchWith:
                            case (tp2a: TypeParamRef): constraint.isLess(tp1, tp2a)
                            case (tp2a: AndType): recur(tp1, tp2a)
                            case _: False
                        or isSubTypeWhenFrozen(bounds(tp1).hi.boxed, tp2)
                        or (if canConstrain(tp1) and not approx.high: addConstraint(tp1, tp2, fromBelow = False) and flagNothingBound else: thirdTry)

                    compareTypeParamRef
                case (tp1: ThisType):
                    cls1 = tp1.cls
                    match tp2:
                    case (tp2: TermRef) if cls1.`is`(Module) and cls1.eq(tp2.typeSymbol):
                        cls1.isStaticOwner or recur(cls1.owner.thisType, tp2.prefix) or thirdTry
                    case _: thirdTry
                case (tp1: SkolemType):
                    match tp2:
                    case (tp2: SkolemType) if not ctx.phase.isTyper and recur(tp1.info, tp2.info): True
                    case _: thirdTry
                case (tp1: TypeVar): recur(typeVarInstance(tp1), tp2)
                case (tp1: WildcardType):
                    def compareWild =
                        match tp1.optBounds:
                        case (bounds: TypeBounds): recur(bounds.lo, tp2)
                        case _: True

                    compareWild
                case (tp1: LazyRef):
                    # If `tp1` is in train of being evaluated, don't force it
                    # because that would cause an assertionError. Return false instead.
                    # See i859.scala for an example where we hit this case.
                    tp2.isAny or not tp1.evaluating and recur(tp1.ref, tp2)
                case AndType(tp11, tp12):
                    if tp11.stripTypeVar `eq` tp12.stripTypeVar: recur(tp11, tp2) else: thirdTry
                case OrType(tp11, tp12) as tp1:
                    match compareAtoms(tp1, tp2):
                    case Some(b): return b
                    case `None`: ()

                    def widenOK =
                        (tp2.widenSingletons `eq` tp2) and (tp1.widenSingletons `ne` tp1)
                        and inFrozenGadtAndConstraint(recur(tp1.widenSingletons(), tp2))

                    def joinOK =
                        match tp2.dealiasKeepRefiningAnnots:
                        case (tp2: AppliedType) if not tp2.tycon.typeSymbol.isClass:
                            # If we apply the default algorithm for `A[X] | B[Y] <: C[Z]` where `C` is a
                            # type parameter, we will instantiate `C` to `A` and then fail when comparing
                            # with `B[Y]`. To do the right thing, we need to instantiate `C` to the
                            # common superclass of `A` and `B`.
                            inFrozenGadtAndConstraint(recur(tp1.join, tp2))
                        case _: False

                    res =
                        widenOK or joinOK or recur(tp11, tp2) and recur(tp12, tp2) or containsAnd(tp1) and not joined and:
                            joined := True
                            try: inFrozenGadt(recur(tp1.join, tp2))
                            finally: joined := False

                    # An & on the left side loses information. We compensate by also trying the join.
                    # This is less ad-hoc than it looks since we produce joins in type inference,
                    # and then need to check that they are indeed supertypes of the original types
                    # under -Ycheck. Test case is i7965.scala.
                    # On the other hand, we could get a combinatorial explosion by applying such joins
                    # recursively, so we do it only once. See i14870.scala as a test case, which would
                    # loop for a very long time without the recursion brake.

                    if res and not tp1.isSoft and state.isCommittable:
                        # We use a heuristic here where every toplevel type variable on the right hand side
                        # is marked so that it converts all soft unions in its lower bound to hard unions
                        # before it is instantiated. The reason is that the variable's instance type will
                        # be a supertype of (decomposed and reconstituted) `tp1`.
                        constraint := constraint.hardenTypeVars(tp2)
                    res
                case CapturingType(parent1, refs1) as tp1:
                    def compareCapturing =
                        if tp2.isAny: True
                        else if compareCaptures(tp1, refs1, tp2) or not ctx.mode.`is`(Mode.CheckBoundsOrSelfType) and tp1.isAlwaysPure or parent1.isSingleton and refs1.elems.forall(parent1 `eq` _):
                            def remainsBoxed1 =
                                parent1.hasBoxedCapset or parent1.dealias.matchWith:
                                    case (parent1: TypeRef): parent1.superType.hasBoxedCapset
                                    # When comparing a type parameter with boxed upper bound on the left
                                    # we should not strip the box on the right. See i24543.scala.
                                    case _: False

                            tp2a = if tp1.hasBoxedCapset and not remainsBoxed1: tp2.unboxed else: tp2
                            recur(parent1, tp2a)
                        else: thirdTry

                    compareCapturing
                case (tp1: AnnotatedType) if not tp1.isRefining: recur(tp1.parent, tp2)
                case (tp1: MatchType):
                    reduced = tp1.reduced
                    if reduced.exists: recur(reduced, tp2) and recordGadtUsageIf(MatchType.thatReducesUsingGadt(tp1))
                    else: thirdTry
                case (_: FlexType): True
                case _: thirdTry

            def thirdTryNamed(tp2: NamedType): Boolean =
                match tp2.info:
                case (info2: TypeBounds):
                    def compareGADT: Boolean =
                        tp2.symbol.onGadtBounds: gbounds2 =>
                            isSubTypeWhenFrozen(tp1, gbounds2.lo) or tp1.matchWith:
                                case (tp1: NamedType) if ctx.gadt.contains(tp1.symbol):
                                    # Note: since we approximate constrained types only with their non-param bounds,
                                    # we need to manually handle the case when we're comparing two constrained types,
                                    # one of which is constrained to be a subtype of another.
                                    # We do not need similar code in fourthTry, since we only need to care about
                                    # comparing two constrained types, and that case will be handled here first.
                                    ctx.gadt.isLess(tp1.symbol, tp2.symbol) and GADTusage(tp1.symbol) and GADTusage(tp2.symbol)
                                case _: False
                            or narrowGADTBounds(tp2, tp1, approx, isUpper = False)
                        and (isBottom(tp1) or GADTusage(tp2.symbol))

                    if isCaptureVarComparison:
                        return CCState.withGlobalCapAsRoot(subCaptures(tp1.captureSet, tp2.captureSet))
                    isSubApproxHi(tp1, info2.lo) and (trustBounds or isSubApproxHi(tp1, info2.hi)) or compareGADT or tryLiftedToThis2
                    or fourthTry
                case _:
                    cls2 = tp2.symbol
                    if (cls2.isClass):
                        if (cls2.typeParams.isEmpty):
                            if (cls2 `eq` AnyKindClass): return True
                            if (isBottom(tp1)): return True
                            if (tp1.isLambdaSub): return False
                            # Note: We would like to replace this by `if (tp1.hasHigherKind)`
                            # but right now we cannot since some parts of the standard library rely on the
                            # idiom that e.g. `List <: Any`. We have to bootstrap without scalac first.
                            if cls2 `eq` AnyClass: return True
                            if cls2 == defn.SingletonClass and tp1.isStable: return True
                            return tryBaseType(cls2)
                        else if (cls2.`is`(JavaDefined)):
                            # If `cls2` is parameterized, we are seeing a raw type, so we need to compare only the symbol
                            base = nonExprBaseType(tp1, cls2)
                            if (base.typeSymbol == cls2): return True
                        else if tp1.typeParams.nonEmpty and not tp1.isAnyKind: return recur(tp1, tp2.etaExpand)
                    fourthTry

            def compareTypeParamRef(tp2: TypeParamRef): Boolean =
                assumedTrue(tp2)
                or:
                    alwaysTrue =
                        # The following condition is carefully formulated to catch all cases
                        # where the subtype relation is true without needing to add a constraint
                        # It's tricky because we might need to either approximate tp2 by its
                        # lower bound or else widen tp1 and check that the result is a subtype of tp2.
                        # So if the constraint is not yet frozen, we do the same comparison again
                        # with a frozen constraint, which means that we get a chance to do the
                        # widening in `fourthTry` before adding to the constraint.
                        if (frozenConstraint): recur(tp1, bounds(tp2).lo.boxed) else: isSubTypeWhenFrozen(tp1, tp2)

                    alwaysTrue or tp1.dealias.matchWith:
                        case (tp1a: OrType): recur(tp1a, tp2)
                        case _: False
                    or (if canConstrain(tp2) and not approx.low: addConstraint(tp2, tp1.widenExpr, fromBelow = True) else: fourthTry)

            def thirdTry: Boolean =
                match tp2:
                case AppliedType(tycon2, args2) as tp2: compareAppliedType2(tp2, tycon2, args2)
                case (tp2: NamedType): thirdTryNamed(tp2)
                case (tp2: TypeParamRef): compareTypeParamRef(tp2)
                case (tp2: RefinedType):
                    def compareRefinedSlow: Boolean =
                        name2 = tp2.refinedName
                        recur(tp1, tp2.parent) and (name2 == nme.WILDCARD or hasMatchingMember(name2, tp1, tp2))

                    def compareRefined: Boolean =
                        tp1w = tp1.widen
                        if isCaptureCheckingOrSetup:
                            # A relaxed version of subtyping for dependent functions where method types
                            # are treated as contravariant.
                            # TODO: Merge with isSubInfo in hasMatchingMember. Currently, we can't since
                            # the isSubinfo of hasMatchingMember has problems dealing with PolyTypes
                            # (---> orphan params during pickling)
                            def isSubInfo(info1: Type, info2: Type): Boolean =
                                printOnAssertionError(i"error while subinfo {info1} <:< {info2}"):
                                    match (info1, info2):
                                    case (info1: PolyType, info2: PolyType):
                                        info1.paramNames.hasSameLengthAs(info2.paramNames)
                                        and isSubInfo(info1.resultType, info2.resultType.subst(info2, info1))
                                    case (info1: MethodType, info2: MethodType):
                                        matchingMethodParams(info1, info2, precise = False)
                                        and isSubInfo(info1.resultType, info2.resultType.subst(info2, info1))
                                    case (CapturingType(parent1, refs1) as info1, info2: Type) if info2.stripCapturing.isInstanceOf[MethodOrPoly]:
                                        compareCaptures(info1, refs1, info2) and isSubInfo(parent1, info2)
                                    case (info1: Type, CapturingType(parent2, _)) if info1.stripCapturing.isInstanceOf[MethodOrPoly]:
                                        refs1 = info1.captureSet
                                        (refs1.isAlwaysEmpty or compareCaptures(info1, refs1, info2)) and isSubInfo(info1, parent2)
                                    case _: isSubType(info1, info2)

                            if defn.isFunctionType(tp2):
                                if tp2.derivesFrom(defn.PolyFunctionClass):
                                    return isSubInfo(tp1.member(nme.apply).info, tp2.refinedInfo)
                                else:
                                    match tp1w.widenDealias:
                                    case (tp1: RefinedType):
                                        return:
                                            printOnAssertionError(i"error while subInfo {tp1.refinedInfo} <:< {tp2.refinedInfo}"):
                                                isSubInfo(tp1.refinedInfo, tp2.refinedInfo)
                                    case _: ()
                        skipped2 = skipMatching(tp1w, tp2)
                        if (skipped2 `eq` tp2) or not Config.fastPathForRefinedSubtype:
                            if containsAnd(tp1):
                                match tp2.parent:
                                case (_: RefinedType) | (_: AndType):
                                    # maximally decompose RHS to limit the bad effects of the `either` that is necessary
                                    # since LHS contains an AndType
                                    recur(tp1, decomposeRefinements(tp2, Nil))
                                case _:
                                    # Delay calling `compareRefinedSlow` because looking up a member
                                    # of an `AndType` can lead to a cascade of subtyping checks
                                    # This twist is needed to make collection/generic/ParFactory.scala compile
                                    fourthTry or compareRefinedSlow
                            else if tp1.isInstanceOf[HKTypeLambda]:
                                # HKTypeLambdas do not have members.
                                fourthTry
                            else: compareRefinedSlow or fourthTry
                        else: #[ fast path, in particular for refinements resulting from parameterization. ]# isSubRefinements(tp1w.asInstanceOf[RefinedType], tp2, skipped2) and recur(tp1, skipped2)
                    end compareRefined

                    compareRefined
                case (tp2: RecType):
                    def compareRec =
                        match tp1.safeDealias:
                        case (tp1: RecType):
                            rthis1 = tp1.recThis
                            recur(tp1.parent, tp2.parent.substRecThis(tp2, rthis1))
                        case NoType: False
                        case _:
                            tp1stable = ensureStableSingleton(tp1)
                            recur(fixRecs(tp1stable, tp1stable.widenExpr), tp2.parent.substRecThis(tp2, tp1stable))

                    compareRec
                case (tp2: HKTypeLambda):
                    def compareTypeLambda: Boolean =
                        match tp1.stripTypeVar:
                        case (tp1: HKTypeLambda):
                            #[ Don't compare bounds of lambdas under language:Scala2, or t2994 will fail.
                             * The issue is that, logically, bounds should compare contravariantly,
                             * but that would invalidate a pattern exploited in t2994:
                             *
                             *    [X0 <: Number] -> Number   <:<    [X0] -> Any
                             *
                             * Under the new scheme, `[X0] -> Any` is NOT a kind that subsumes
                             * all other bounds. You'd have to write `[X0 >: Any <: Nothing] -> Any` instead.
                             * This might look weird, but is the only logically correct way to do it.
                             *
                             * Note: it would be nice if this could trigger a migration warning, but I
                             * am not sure how, since the code is buried so deep in subtyping logic.
                            ]#
                            def boundsOK =
                                migrateTo3
                                or tp1.typeParams.corresponds(tp2.typeParams)((tparam1, tparam2) => isSubType(tparam2.paramInfo.subst(tp2, tp1), tparam1.paramInfo))

                            comparingTypeLambdas(tp1, tp2):
                                variancesOK = variancesConform(tp1.typeParams, tp2.typeParams)
                                variancesOK and boundsOK and isSubType(tp1.resType, tp2.resType.subst(tp2, tp1))
                        case _:
                            tparams1 = tp1.typeParams
                            if (tparams1.nonEmpty): return recur(tp1.etaExpand, tp2) or fourthTry
                            match tp2:
                            case EtaExpansion(tycon2: TypeRef) if tycon2.symbol.isClass and tycon2.symbol.`is`(JavaDefined):
                                recur(tp1, tycon2) or fourthTry
                            case _: fourthTry

                    compareTypeLambda
                case OrType(tp21, tp22) as tp2:
                    match compareAtoms(tp1, tp2):
                    case Some(b): return b
                    case _: ()
                    # The next clause handles a situation like the one encountered in i2745.scala.
                    # We have:
                    #
                    #   x: A | B, x.type <:< A | X   where X is a type variable
                    #
                    # We should instantiate X to B instead of x.type or A | B. To do this, we widen
                    # the LHS to A | B and recur *without indicating that this is a lowApprox*. The
                    # latter point is important since otherwise we would not get to instantiate X.
                    # If that succeeds, fine. If not we continue and hit the `either` below.
                    # That second path is important to handle comparisons with unions of singletons,
                    # as in `1 <:< 1 | 2`.
                    tp1w = tp1.widen
                    if ((tp1w `ne` tp1) and recur(tp1w, tp2)): return True
                    tp1a = tp1.dealiasKeepRefiningAnnots
                    if (tp1a `ne` tp1):
                        # Follow the alias; this might lead to an OrType on the left which needs to be split
                        return recur(tp1a, tp2)
                    # Rewrite T1 <: (T211 & T212) | T22 to T1 <: (T211 | T22) and T1 <: (T212 | T22)
                    # and analogously for T1 <: T21 | (T221 & T222)
                    # `|' types to the right of <: are problematic, because
                    # we have to choose one constraint set or another, which might cut off
                    # solutions. The rewriting delays the point where we have to choose.
                    match tp21:
                    case AndType(tp211, tp212):
                        return recur(tp1, OrType(tp211, tp22, tp2.isSoft)) and recur(tp1, OrType(tp212, tp22, tp2.isSoft))
                    case _: ()
                    match tp22:
                    case AndType(tp221, tp222):
                        return recur(tp1, OrType(tp21, tp221, tp2.isSoft)) and recur(tp1, OrType(tp21, tp222, tp2.isSoft))
                    case _: ()
                    either(recur(tp1, tp21), recur(tp1, tp22)) or fourthTry
                case (tp2: MatchType):
                    reduced = tp2.reduced
                    if reduced.exists: recur(tp1, reduced) and recordGadtUsageIf(MatchType.thatReducesUsingGadt(tp2))
                    else: fourthTry
                case (tp2: MethodType):
                    def compareMethod =
                        match tp1:
                        case (tp1: MethodType):
                            tp1.signature.consistentParams(tp2.signature) and matchingMethodParams(tp1, tp2) and (not tp2.isImplicitMethod or tp1.isImplicitMethod)
                            and isSubType(tp1.resultType, tp2.resultType.subst(tp2, tp1))
                        case _: False

                    compareMethod
                case (tp2: PolyType):
                    def comparePoly =
                        match tp1:
                        case (tp1: PolyType):
                            comparingTypeLambdas(tp1, tp2):
                                tp1.signature.consistentParams(tp2.signature) and matchingPolyParams(tp1, tp2)
                                and isSubType(tp1.resultType, tp2.resultType.subst(tp2, tp1))
                        case _: False

                    comparePoly
                case ExprType(restpe2) as tp2:
                    def compareExpr =
                        match tp1:
                        # We allow ()T to be a subtype of => T.
                        # We need some subtype relationship between them so that e.g.
                        # def toString   and   def toString()   don't clash when seen
                        # as members of the same type. And it seems most logical to take
                        # ()T <:< => T, since everything one can do with a => T one can
                        # also do with a ()T by automatic () insertion.
                        case MethodType(Nil) as tp1: isSubType(tp1.resultType, restpe2)
                        case ExprType(restpe1) as tp1: isSubType(restpe1, restpe2)
                        case _: fourthTry

                    compareExpr
                case TypeBounds(lo2, hi2) as tp2:
                    def compareTypeBounds =
                        match tp1:
                        case TypeBounds(lo1, hi1) as tp1:
                            ((lo2 `eq` NothingType) or isSubType(lo2, lo1))
                            and ((hi2 `eq` AnyType) and not hi1.isLambdaSub or (hi2 `eq` AnyKindType) or isSubType(hi1, hi2))
                        case (tp1: ClassInfo): tp2.contains(tp1)
                        case _: False

                    compareTypeBounds
                case CapturingType(parent2, refs2):
                    def compareCapturing: Boolean =
                        refs1 = tp1.captureSet
                        printOnAssertionError(i"assertion failed while compare captured {tp1} <:< {tp2}"):
                            if refs1.isAlwaysEmpty and refs1.mutability == CaptureSet.Mutability.Ignored: recur(tp1, parent2)
                            else:
                                match parent2:
                                case AndType(p1, p2): recur(tp1, p1.capturing(refs2)) and recur(tp1, p2.capturing(refs2))
                                case _:
                                    # The singletonOK branch is because we sometimes have a larger capture set in a singleton
                                    # than in its underlying type. An example is `f: () -> () ->{x} T`, which might be
                                    # the type of a closure (in one of the variants we are considering). In that case the
                                    # capture set of `f.type` is `{x}` but the capture set of the underlying type is `{}`.
                                    # So without the `singletonOK` test, a singleton might not be a subtype of its underlying type.
                                    # Examples where this arises is capt-capibility.scala and function-combinators.scala
                                    singletonOK =
                                        match tp1:
                                        case (tp1: SingletonType) if subCaptures(tp1.underlying.captureSet, refs2, CaptureSet.VarState.Separate):
                                            recur(tp1.widen, tp2)
                                        case _: False

                                    # this alternative is needed in case the right hand side is a
                                    # capturing type that contains the lhs as an alternative of a union type.
                                    singletonOK
                                    or compareCaptures(tp1, refs1, tp2) and (recur(tp1.widen.stripOneCapturing, parent2) or tp1.isInstanceOf[SingletonType] and recur(tp1, parent2))

                    compareCapturing or fourthTry
                case (tp2: AnnotatedType) if tp2.isRefining:
                    (tp1.derivesAnnotWith(tp2.annot.sameAnnotation) or tp1.isBottomType) and recur(tp1, tp2.parent)
                case ClassInfo(pre2, cls2, _, _, _):
                    def compareClassInfo =
                        match tp1:
                        case ClassInfo(pre1, cls1, _, _, _): (cls1 `eq` cls2) and isSubType(pre1, pre2)
                        case _: False

                    compareClassInfo
                case _: fourthTry

            def widenAbstractOKFor(tp: Type): Boolean =
                """ Can we widen an abstract type when comparing with `tp`?
                     This is the case with the following cases:
                      - if `canWidenAbstract` is true.

                    Secondly, if `tp` is a type parameter, we can widen if:
                      - if `tp` is not a type parameter of the matched-against case lambda
                      - if `tp` is an invariant or wildcard type parameter
                      - finally, allow widening, but record the type parameter in `poisoned`,
                        so that can be accounted for during the reduction step
                """
                acc =
                    new TypeAccumulator[Boolean]:
                        override def apply(x: Boolean, t: Type) =
                            x and t.matchWith:
                                case (t: TypeParamRef):
                                    variance == 0 or (t.binder `ne` caseLambda) or t.paramName.`is`(WildcardParamName) or:
                                        poisoned += t
                                        True
                                case _: foldOver(x, t)

                canWidenAbstract and acc(True, tp)

            def tryBaseType(cls2: Symbol) =
                base = nonExprBaseType(tp1, cls2)
                # If tp1 is a refined function, `base` is the parent function, but that type
                # is unreliabe since nonDependentResultApprox does not yield a true supertype
                # for LocalCaps and ResultCaps. We should go the alternative route of widening
                # in fourthTry instead.
                if base.exists and (base `ne` tp1) and (not caseLambda.exists or widenAbstractOKFor(tp2) or tp1.widen.underlyingClassRef(refinementOK = True).exists) and not (isCaptureCheckingOrSetup and tp1.isSingleton and defn.isRefinedFunction(tp1.widen.stripCapturing)):
                    def checkBase =
                        isSubType(base, tp2, if tp1.isRef(cls2): approx else: approx.addLow)
                        and recordGadtUsageIf(MatchType.thatReducesUsingGadt(tp1))

                    if tp1.widenDealias.isInstanceOf[AndType] or base.isInstanceOf[OrType]:
                        # If tp1 is a intersection, it could be that one of the original
                        # branches of the AndType tp1 conforms to tp2, but its base type does
                        # not, or else that its base type for cls2 does not exist, in which case
                        # it would not show up in `base`. In either case, we need to also fall back
                        # to fourthTry. Test cases are i18226.scala and i18226a.scala.
                        # If base is a disjunction, this might have come from a tp1 type that
                        # expands to a match type. In this case, we should try to reduce the type
                        # and compare the redux. This is done in fourthTry
                        checkBase or fourthTry
                    else: checkBase
                else: fourthTry

            def fourthTry: Boolean =
                match tp1:
                case (tp1: TypeRef):
                    match tp1.info:
                    case TypeBounds(lo1, hi1) as info1:
                        def compareGADT =
                            tp1.symbol.onGadtBounds(gbounds1 => isSubTypeWhenFrozen(gbounds1.hi, tp2) or narrowGADTBounds(tp1, tp2, approx, isUpper = True))
                            and (tp2.isAny or GADTusage(tp1.symbol))

                        (not caseLambda.exists or widenAbstractOKFor(tp2)) and isSubType(hi1, tp2, approx.addLow) and (trustBounds or isSubType(lo1, tp2, approx.addLow)) or compareGADT
                        or tryLiftedToThis1
                    case _:
                        def isNullable(tp: Type): Boolean =
                            match tp.dealias:
                            case (tp: TypeRef):
                                tpSym = tp.symbol
                                tpSym.isNullableClass
                            case (tp: TermRef):
                                # https://scala-lang.org/files/archive/spec/2.13/03-types.html#singleton-types
                                # A singleton type is of the form p.type. Where p is a path pointing to a value which conforms to
                                # scala.AnyRef [Scala 3: which scala.Null conforms to], the type denotes the set of values consisting
                                # of null and the value denoted by p (i.e., the value v for which v eq p). [Otherwise,] the type
                                # denotes the set consisting of only the value denoted by p.
                                not ctx.explicitNulls and isNullable(tp.underlying) and tp.isStable
                            case (tp: ThisType):
                                # Same as above; this.type is also a singleton type in spec language
                                not ctx.explicitNulls and isNullable(tp.underlying)
                            case (tp: RefinedOrRecType): isNullable(tp.parent)
                            case (tp: AppliedType): isNullable(tp.tycon)
                            case AndType(tp1, tp2): isNullable(tp1) and isNullable(tp2)
                            case OrType(tp1, tp2): isNullable(tp1) or isNullable(tp2)
                            case AnnotatedType(tp1, _): isNullable(tp1)
                            case ConstantType(c): c.tag == Constants.NullTag
                            case _: False

                        sym1 = tp1.symbol
                        (sym1 `eq` NothingClass) and tp2.isValueTypeOrLambda or (sym1 `eq` NullClass) and isNullable(tp2)
                case AppliedType(tycon1, args1) as tp1:
                    # Special case: Java arrays are covariant.
                    # When checking overrides (frozenConstraint) of Java methods, allow B[] <: A[] if B <: A.
                    def checkJavaArrayCovariance: Boolean =
                        match tp2:
                        case AppliedType(tycon2, arg2 :: Nil) if frozenConstraint and tycon1.typeSymbol == defn.ArrayClass and tycon2.typeSymbol == defn.ArrayClass and args1.length == 1:
                            # Arrays are covariant in Java: B[] <: A[] if B <: A
                            isSubType(args1.head, arg2)
                        case _: False

                    (checkJavaArrayCovariance and ctx.property(ComparingJavaMethods).isDefined)
                    or compareAppliedType1(tp1, tycon1, args1)
                case (tp1: SingletonType):
                    def comparePaths =
                        match tp2:
                        case (tp2: (TermRef | ThisType)):
                            compareAtoms(tp1, tp2, knownSingletons = True).getOrElse(False) or:
                                # If tp2's underlying type tp2super is also effectively a singleton, compare
                                # against that. The idea is that if tp1 <: tp2super and tp2 <: tp2super and
                                # tp2super is also singleton, then tp1 and tp2 must be the same singleton.
                                # Needed to make from-tasty work. test cases: pos/i1753.scala, pos/t839.scala
                                tp2super = tp2.superType.widenExpr
                                tp2super.isEffectivelySingleton and recur(tp1, tp2super)
                        case _: False

                    def tp1widened =
                        tp1w = tp1.underlying.widenExpr
                        match tp1:
                        case (tp1: Capability) if isCaptureCheckingOrSetup and tp1.isTracked:
                            CapturingType(tp1w.stripCapturing, tp1.singletonCaptureSet)
                        case _: tp1w

                    comparePaths or isSubType(tp1widened, tp2, approx.addLow)
                case (tp1: RefinedType):
                    if isCaptureCheckingOrSetup and defn.isRefinedFunction(tp2.stripCapturing): return False
                    isNewSubType(tp1.parent)
                case (tp1: RecType): isNewSubType(tp1.parent)
                case (tp1: HKTypeLambda):
                    def compareHKLambda =
                        match tp1:
                        case EtaExpansion(tycon1: TypeRef) if tycon1.symbol.isClass and tycon1.symbol.`is`(JavaDefined):
                            # It's a raw type that was mistakenly eta-expanded to a hk-type.
                            # This can happen because we do not cook types coming from Java sources
                            recur(tycon1, tp2)
                        case _:
                            match tp2:
                            case (tp2: HKTypeLambda): False  # this case was covered in thirdTry
                            case _:
                                tp2.typeParams.hasSameLengthAs(tp1.paramRefs)
                                and comparingTypeLambda(tp1)(isSubType(tp1.resultType, tp2.appliedTo(tp1.paramRefs)))

                    compareHKLambda
                case AndType(tp11, tp12) as tp1:
                    tp2a = tp2.dealiasKeepRefiningAnnots
                    if (tp2a `ne` tp2): #[ Follow the alias; this might avoid truncating the search space in the either below ]# return recur(tp1, tp2a)
                    # Rewrite (T111 | T112) & T12 <: T2 to (T111 & T12) <: T2 and (T112 & T12) <: T2
                    # and analogously for T11 & (T121 | T122) & T12 <: T2
                    # `&' types to the left of <: are problematic, because
                    # we have to choose one constraint set or another, which might cut off
                    # solutions. The rewriting delays the point where we have to choose.
                    match tp11:
                    case OrType(tp111, tp112):
                        return recur(AndType(tp111, tp12), tp2) and recur(AndType(tp112, tp12), tp2)
                    case _: ()
                    match tp12:
                    case OrType(tp121, tp122):
                        return recur(AndType(tp11, tp121), tp2) and recur(AndType(tp11, tp122), tp2)
                    case _: ()
                    tp1norm = trySimplify(tp1)
                    if tp1 `ne` tp1norm: recur(tp1norm, tp2) else: either(recur(tp11, tp2), recur(tp12, tp2))
                case (tp1: MatchType):
                    inline def compareMatch =
                        match tp2:
                        case (tp2: MatchType):
                            # we allow a small number of scrutinee types to be widened:
                            # * skolems, which may appear from type avoidance, but are widened in the inferred result type
                            # * inline proxies, which is inlining's solution to the same problem
                            def widenScrutinee(scrutinee1: Type) =
                                match scrutinee1:
                                case (tp: TermRef) if tp.symbol.`is`(InlineProxy): tp.info
                                case tp: tp.widenSkolem

                            def checkScrutinee(scrutinee1: Type): Boolean =
                                isSameType(scrutinee1, tp2.scrutinee) or:
                                    widenScrutinee1 = widenScrutinee(scrutinee1)
                                    (widenScrutinee1 `ne` scrutinee1) and checkScrutinee(widenScrutinee1)

                            checkScrutinee(tp1.scrutinee) and tp1.cases.corresponds(tp2.cases)(isSubType)
                        case _: False

                    (not caseLambda.exists or canWidenAbstract) and recur(tp1.underlying, tp2) or compareMatch
                case (tp1: AnnotatedType) if tp1.isRefining: isNewSubType(tp1.parent)
                case JavaArrayType(elem1):
                    def compareJavaArray =
                        match tp2:
                        case JavaArrayType(elem2): isSubType(elem1, elem2)
                        case _: tp2.isAnyRef

                    compareJavaArray
                case (tp1: ExprType) if ctx.phaseId > gettersPhase.id:
                    # getters might have converted T to => T, need to compensate.
                    recur(tp1.widenExpr, tp2)
                case _: False

            def isSubPrefix(pre1: Type, pre2: Type): Boolean =
                """ When called from `pre1.A <:< pre2.A` does `pre1` relate to `pre2` so that
                    the subtype test is true? This is the case if

                      1. `pre1 <:< pre2`, or
                      2. One of `pre1` and `pre2` refers to a package and the other to a
                         package object in that package, or
                      3. `pre1` and `pre2` are both this-types of related classes.

                    Here, two classes are related if each of them has a self type that derives from the other.
                    The third criterion is a bit dubious. I.e. in the test

                        A.this.T <:< B.this.T

                    where `T` is the same type, what relationship must exist between A and B
                    for the test to be guaranteed true? The problem is we can't tell without additional
                    info. One could be an outer this at the point where we do the test, but that
                    location is unknown to us.

                    The conservative choice would be to require A == B, but then some tests involving
                    self types fail. Specifically, t360, t361 and pat_iuli fail the pickling test, and
                    Namer fails to compile. At line 203, we get

                      val Deriver         : Property.Key[typer.Deriver]       = new Property.Key
                          ^
                    value Deriver in class Namer is not a legal implementation of `Deriver` in class Namer.
                    its type             dotty.tools.dotc.util.Property.Key[Namer.this.Deriver]
                   |*  does not conform to  dotty.tools.dotc.util.Property.Key[Typer.this.Deriver & Namer.this.Deriver]
                """
                def samePkg(sym1: Symbol, sym2: Symbol) =
                    sym2.`is`(Package) and sym1.isPackageObject and sym1.owner == sym2.moduleClass
                    or sym1.`is`(Package) and sym2.isPackageObject and sym2.owner == sym1.moduleClass

                match pre1:
                case (pre1: ThisType):
                    match pre2:
                    case (pre2: ThisType):
                        if samePkg(pre1.cls, pre2.cls): return True
                        if pre1.cls.classInfo.selfType.derivesFrom(pre2.cls) and pre2.cls.classInfo.selfType.derivesFrom(pre1.cls):
                            subtyping.println(i"assume equal prefixes {pre1} {pre2}")
                            return True
                    case (pre2: TermRef): if samePkg(pre1.cls, pre2.symbol): return True
                    case _: ()
                case (pre1: TermRef):
                    match pre2:
                    case (pre2: TermRef): if samePkg(pre1.symbol, pre2.symbol): return True
                    case (pre2: ThisType): if samePkg(pre1.symbol, pre2.cls): return True
                    case _: ()
                case _: ()
                isSubType(pre1, pre2)
            end isSubPrefix

            def compareAppliedTypeParamRef(tycon: TypeParamRef, args: List[Type], other: AppliedType, fromBelow: Boolean): Boolean =
                """ Compare `tycon[args]` with `other := otherTycon[otherArgs]`, via `>:>` if fromBelow is true, `<:<` otherwise
                    (we call this relationship `~:~` in the rest of this comment).

                    This method works by:

                    1. Choosing an appropriate type constructor `adaptedTycon`
                    2. Constraining `tycon` such that `tycon ~:~ adaptedTycon`
                    3. Recursing on `adaptedTycon[args] ~:~ other`

                    So, how do we pick `adaptedTycon`? When `args` and `otherArgs` have the
                    same length the answer is simply:

                      adaptedTycon := otherTycon

                    But we also handle having `args.length < otherArgs.length`, in which
                    case we need to make up a type constructor of the right kind. For
                    example, if `fromBelow = false` and we're comparing:

                      ?F[A] <:< Either[String, B] where `?F <: [X] =>> Any`

                    we will choose:

                      adaptedTycon := [X] =>> Either[String, X]

                    this allows us to constrain:

                      ?F <: adaptedTycon

                    and then recurse on:

                      adaptedTycon[A] <:< Either[String, B]

                    In general, given:

                    - k := args.length
                    - d := otherArgs.length - k
                    - T_0, ..., T_k-1 fresh type parameters
                    - bodyArgs := otherArgs.take(d), T_0, ..., T_k-1

                    Then,

                      adaptedTycon := [T_0, ..., T_k-1] =>> otherTycon[bodyArgs]

                    where the bounds of `T_i` are set based on the bounds of `otherTycon.typeParams(d+i)`
                    after substituting type parameter references by the corresponding argument
                    in `bodyArgs` (see `adaptedBounds` in the implementation).

                    Historical note: this strategy is known in Scala as "partial unification"
                    (even though the type constructor variable isn't actually unified but only
                    has one of its bounds constrained), for background see:
                    - The infamous SI-2712: https://github.com/scala/bug/issues/2712
                    - The PR against Scala 2.12 implementing -Ypartial-unification: https://github.com/scala/scala/pull/5102
                    - Some explanations on how this impacts API design: https://gist.github.com/djspiewak/7a81a395c461fd3a09a6941d4cd040f2
                """
                def directionalIsSubType(tp1: Type, tp2: Type): Boolean =
                    if fromBelow: isSubType(tp2, tp1) else: isSubType(tp1, tp2)

                def directionalRecur(tp1: Type, tp2: Type): Boolean =
                    if fromBelow: recur(tp2, tp1) else: recur(tp1, tp2)

                otherTycon = other.tycon
                otherArgs = other.args
                d = otherArgs.length - args.length
                d >= 0 and:
                    tparams = tycon.typeParams
                    remainingTparams = otherTycon.typeParams.drop(d)
                    variancesConform(remainingTparams, tparams) and:
                        adaptedTycon =
                            if d > 0:
                                initialArgs = otherArgs.take(d)

                                def bodyArgs(tl: HKTypeLambda) = initialArgs ++ tl.paramRefs
                                """ The arguments passed to `otherTycon` in the body of `tl`"""

                                def adaptedBounds(tl: HKTypeLambda) =
                                    """ The bounds of the type parameters of `tl`"""
                                    bodyArgsComputed = bodyArgs(tl)
                                    remainingTparams.map(_.paramInfo).mapconserve:
                                        _.substTypeParams(otherTycon, bodyArgsComputed).bounds

                                HKTypeLambda(remainingTparams.map(_.paramName))(
                                    adaptedBounds,
                                    tl => otherTycon.appliedTo(bodyArgs(tl))
                                )
                            else: otherTycon

                        #[* Break the i24537 cycle when neither the comparison nor its constraint changes. ]#
                        guardAppliedTypeParamRef(tycon, args, other, fromBelow):
                            rollbackConstraintsUnless:
                                (assumedTrue(tycon) or directionalIsSubType(tycon, adaptedTycon))
                                and directionalRecur(adaptedTycon.appliedTo(args), other)
            end compareAppliedTypeParamRef

            def compareAppliedType2(tp2: AppliedType, tycon2: Type, args2: List[Type]): Boolean =
                """ Subtype test for the hk application `tp2 = tycon2[args2]`."""
                tparams = tycon2.typeParams
                if (tparams.isEmpty): return False  # can happen for ill-typed programs, e.g. neg/tcpoly_overloaded.scala

                def isMatchingApply(tp1: Type): Boolean =
                    """ True if `tp1` and `tp2` have compatible type constructors and their
                        corresponding arguments are subtypes relative to their variance (see `isSubArgs`).
                    """
                    match tp1.widen:
                    case AppliedType(tycon1, args1) as tp1:
                        # We intentionally do not automatically dealias `tycon1` or `tycon2` here.
                        # `TypeApplications#appliedTo` already takes care of dealiasing type
                        # constructors when this can be done without affecting type
                        # inference, doing it here would not only prevent code from compiling
                        # but could also result in the wrong thing being inferred later, for example
                        # in `tests/run/hk-alias-unification.scala` we end up checking:
                        #
                        #   Foo[?F, ?T] <:< Foo[[X] =>> (X, String), Int]
                        #
                        # where
                        #
                        #   type Foo[F[_], T] = ErasedFoo[F[T]]
                        #
                        # Naturally, we'd like to infer:
                        #
                        #   ?F := [X] => (X, String)
                        #
                        # but if we dealias `Foo` then we'll end up trying to check:
                        #
                        #   ErasedFoo[?F[?T]] <:< ErasedFoo[(Int, String)]
                        #
                        # Because of partial unification, this will succeed, but will produce the constraint:
                        #
                        #   ?F := [X] =>> (Int, X)
                        #
                        # Which is not what we wanted!
                        # On the other hand, we are not allowed to always stop at the present arguments either.
                        # An example is i10129.scala. Here, we have the following situation:
                        #
                        #    type Lifted[A] = Err | A
                        #    def point[O](o: O): Lifted[O] = o
                        #    extension [O, U](o: Lifted[O]) def map(f: O => U): Lifted[U] = ???
                        #    point("a").map(_ => if true then 1 else error)
                        #
                        # This leads to the constraint Lifted[U] <: Lifted[Int]. If we just
                        # check the arguments this gives `U <: Int`. But this is wrong. Dealiasing
                        # `Lifted` gives `Err | U <: Err | Int`, hence it should be `U <: Err | Int`.
                        #
                        # So it's a conundrum. We need to check the immediate arguments for hk type inference,
                        # but this could narrow the constraint too much. The solution is to also
                        # check the constraint arising from the dealiased subtype test
                        # in the case where isSubArgs adds a constraint. If that second constraint
                        # is weaker than the first, we keep it in place of the first.
                        # Note that if the isSubArgs test fails, we will proceed anyway by
                        # dealising by doing a compareLower.
                        def loop(tycon1: Type, args1: List[Type]): Boolean =
                            match tycon1:
                            case (tycon1: TypeParamRef):
                                (tycon1 == tycon2 or canConstrain(tycon1) and isSubType(tycon1, tycon2))
                                and isSubArgs(args1, args2, tp1, tparams)
                            case (tycon1: TypeRef):
                                match tycon2:
                                case (tycon2: TypeRef):
                                    tycon1sym = tycon1.symbol
                                    tycon2sym = tycon2.symbol
                                    var touchedGADTs := False
                                    var gadtIsInstantiated := False

                                    extension (sym: Symbol):
                                        inline def byGadtBounds(inline op: TypeBounds => Boolean): Boolean =
                                            touchedGADTs := True
                                            sym.onGadtBounds: b =>
                                                op(b) and:
                                                    gadtIsInstantiated := b.isInstanceOf[TypeAlias]
                                                    True

                                    def byGadtOrdering: Boolean =
                                        ctx.gadt.contains(tycon1sym) and ctx.gadt.contains(tycon2sym)
                                        and ctx.gadt.isLess(tycon1sym, tycon2sym)

                                    res =
                                        (tycon1sym == tycon2sym and isSubPrefix(tycon1.prefix, tycon2.prefix) or tycon1sym.byGadtBounds(b => isSubTypeWhenFrozen(b.hi, tycon2)) or tycon2sym.byGadtBounds(b => isSubTypeWhenFrozen(tycon1, b.lo)) or byGadtOrdering) and:
                                            # There are two cases in which we can assume injectivity.
                                            # First we check if either sym is a class.
                                            # Then:
                                            # 1) if we didn't touch GADTs, then both symbols are the same
                                            #    (b/c of an earlier condition) and both are the same class
                                            # 2) if we touched GADTs, then the _other_ symbol (class syms
                                            #    cannot have GADT constraints), the one w/ GADT cstrs,
                                            #    must be instantiated, making the two tycons equal
                                            tyconIsInjective =
                                                (tycon1sym.isClass or tycon2sym.isClass) and (not touchedGADTs or gadtIsInstantiated)

                                            inFrozenGadtIf(not tyconIsInjective):
                                                if tycon1sym == tycon2sym and tycon1sym.isAliasType:
                                                    preConstraint = constraint
                                                    isSubArgs(args1, args2, tp1, tparams)
                                                    and tryAlso(preConstraint, recur(tp1.superTypeNormalized, tp2.superTypeNormalized))
                                                else: isSubArgs(args1, args2, tp1, tparams)

                                    res and recordGadtUsageIf(touchedGADTs)
                                case _: False
                            case (tycon1: TypeVar): loop(tycon1.underlying, args1)
                            case (tycon1: AnnotatedType) if not tycon1.isRefining: loop(tycon1.underlying, args1)
                            case _: False

                        ctx.handleRecursive("check for a matching apply", tp1)(loop(tycon1, args1))
                    case _: False

                def canInstantiate(tycon2: TypeParamRef): Boolean =
                    """ `param2` can be instantiated to a type application prefix of the LHS
                        or to a type application prefix of one of the LHS base class instances
                        and the resulting type application is a supertype of `tp1`.
                    """
                    def appOK(tp1base: Type) =
                        match tp1base:
                        case (tp1base: AppliedType): compareAppliedTypeParamRef(tycon2, args2, tp1base, fromBelow = True)
                        case _: False

                    tp1w = tp1.widen
                    appOK(tp1w) or tp1w.typeSymbol.isClass and:
                        classBounds = tycon2.classSymbols

                        def liftToBase(bcs: List[ClassSymbol]): Boolean =
                            match bcs:
                            case bc :: bcs1:
                                classBounds.exists(bc.derivesFrom) and appOK(nonExprBaseType(tp1, bc)) or liftToBase(bcs1)
                            case _: False

                        liftToBase(tp1w.baseClasses)

                def fallback(tyconLo: Type) =
                    """ Fall back to comparing either with `fourthTry` or against the lower
                        approximation of the rhs.
                        @param   tyconLo   The type constructor's lower approximation.
                    """
                    either(fourthTry, isSubApproxHi(tp1, tyconLo.applyIfParameterized(args2)))

                def compareLower(tycon2bounds: TypeBounds, tyconIsTypeRef: Boolean): Boolean =
                    """ Let `tycon2bounds` be the bounds of the RHS type constructor `tycon2`.
                        Let `app2 = tp2` where the type constructor of `tp2` is replaced by
                        `tycon2bounds.lo`.
                        If both bounds are the same, continue with `tp1 <:< app2`.
                        otherwise continue with either

                          tp1 <:< tp2    using fourthTry (this might instantiate params in tp1)
                          tp1 <:< app2   using isSubType (this might instantiate params in tp2)
                    """
                    tyconKeepsMatchAlias =
                        if tyconIsTypeRef:
                            match tycon2:
                            case (tycon2ref: TypeRef): TypeApplications.isNonRecursiveMatchAlias(tycon2ref)
                            case _: False
                        else: tycon2bounds.isMatchAlias

                    if ((tycon2bounds.lo `eq` tycon2bounds.hi) and not tyconKeepsMatchAlias):
                        if (tyconIsTypeRef):
                            recur(tp1, tp2.superTypeNormalized) and recordGadtUsageIf(MatchType.thatReducesUsingGadt(tp2))
                        else: isSubApproxHi(tp1, tycon2bounds.lo.applyIfParameterized(args2))
                    else: fallback(tycon2bounds.lo)

                def byGadtBounds: Boolean =
                    tycon2.matchWith:
                        case (tycon2: TypeRef):
                            tycon2sym = tycon2.symbol
                            tycon2sym.onGadtBounds(bounds2 => inFrozenGadt(compareLower(bounds2, tyconIsTypeRef = False)))
                        case _: False
                    and recordGadtUsageIf(True)

                match tycon2:
                case (param2: TypeParamRef):
                    isMatchingApply(tp1) or canConstrain(param2) and canInstantiate(param2)
                    or compareLower(bounds(param2), tyconIsTypeRef = False)
                case (tycon2: TypeRef):
                    isMatchingApply(tp1) or byGadtBounds or defn.isCompiletimeAppliedType(tycon2.symbol) and compareCompiletimeAppliedType(tp2, tp1, fromBelow = True) or tycon2.info.matchWith:
                        case (info2: TypeBounds): compareLower(info2, tyconIsTypeRef = True)
                        case (info2: ClassInfo):
                            tycon2.name.startsWith("Tuple") and defn.isTupleNType(tp2) and recur(tp1, tp2.toNestedPairs)
                            or tryBaseType(info2.cls)
                        case _: fourthTry
                    or tryLiftedToThis2
                case (tv: TypeVar):
                    if tv.isInstantiated: recur(tp1, tp2.superType) else: compareAppliedType2(tp2, tv.origin, args2)
                case (tycon2: AnnotatedType) if not tycon2.isRefining: recur(tp1, tp2.superType)
                case (tycon2: AppliedType): fallback(tycon2.lowerBound)
                case _: False

            def compareAppliedType1(tp1: AppliedType, tycon1: Type, args1: List[Type]): Boolean =
                """ Subtype test for the application `tp1 = tycon1[args1]`."""
                match tycon1:
                case (param1: TypeParamRef):
                    def canInstantiate =
                        match tp2:
                        case (tp2base: AppliedType): compareAppliedTypeParamRef(param1, args1, tp2base, fromBelow = False)
                        case _: False

                    canConstrain(param1) and canInstantiate
                    or isSubType(bounds(param1).hi.applyIfParameterized(args1), tp2, approx.addLow)
                case (tycon1: TypeRef):
                    sym = tycon1.symbol

                    def byGadtBounds: Boolean =
                        sym.onGadtBounds(bounds1 => inFrozenGadt(isSubType(bounds1.hi.applyIfParameterized(args1), tp2, approx.addLow)))
                        and recordGadtUsageIf(True)

                    not sym.isClass and (defn.isCompiletimeAppliedType(sym) and compareCompiletimeAppliedType(tp1, tp2, fromBelow = False) or recur(tp1.superTypeNormalized, tp2) and recordGadtUsageIf(MatchType.thatReducesUsingGadt(tp1)) or tryLiftedToThis1)
                    or byGadtBounds
                case (tycon1: TypeProxy): recur(tp1.superTypeNormalized, tp2)
                case _: False

            def compareS(tp: AppliedType, other: Type, fromBelow: Boolean): Boolean =
                """ Compare `tp` of form `S[arg]` with `other`, via ">:>" if fromBelow is true, "<:<" otherwise.
                    If `arg` is a Nat constant `n`, proceed with comparing `n + 1` and `other`.
                    Otherwise, if `other` is a Nat constant `n`, proceed with comparing `arg` and `n - 1`.
                """
                match tp.args:
                case arg :: Nil:
                    match natValue(arg):
                    case Some(n) if n != Int.MaxValue:
                        succ = ConstantType(Constant(n + 1))
                        if (fromBelow): recur(other, succ) else: recur(succ, other)
                    case none:
                        match natValue(other):
                        case Some(n) if n > 0:
                            pred = ConstantType(Constant(n - 1))
                            if (fromBelow): recur(pred, arg) else: recur(arg, pred)
                        case none: False
                case _: False

            def compareCompiletimeAppliedType(tp: AppliedType, other: Type, fromBelow: Boolean): Boolean =
                """ Compare `tp` of form `tycon[...args]`, where `tycon` is a scala.compiletime type,
                    with `other` via ">:>" if fromBelow is true, "<:<" otherwise.
                    Delegates to compareS if `tycon` is scala.compiletime.S. Otherwise, constant folds if possible.
                """
                if (defn.isCompiletime_S(tp.tycon.typeSymbol)): compareS(tp, other, fromBelow)
                else:
                    folded = tp.tryCompiletimeConstantFold
                    if (fromBelow): recur(other, folded) else: recur(folded, other)

            def isNewSubType(tp1: Type): Boolean =
                """ Like tp1 <:< tp2, but returns false immediately if we know that
                    the case was covered previously during subtyping.

                    A type has been covered previously in subtype checking if it
                    is some combination of TypeRefs that point to classes, where the
                    combiners are AppliedTypes, RefinedTypes, RecTypes, And/Or-Types or AnnotatedTypes.

                    The exception is that if both sides contain OrTypes, the check hasn't been covered.
                    See #17465.
                """
                def isCovered(tp: Type): CoveredStatus =
                    match tp.dealiasKeepRefiningAnnots.stripTypeVar:
                    case (tp: TypeRef):
                        if tp.symbol.isClass and tp.symbol != NothingClass and tp.symbol != NullClass: CoveredStatus.Covered
                        else: CoveredStatus.Uncovered
                    case (tp: AppliedType): isCovered(tp.tycon)
                    case (tp: RefinedOrRecType): isCovered(tp.parent)
                    case (tp: AndType): isCovered(tp.tp1) `min` isCovered(tp.tp2)
                    case (tp: OrType): isCovered(tp.tp1) `min` isCovered(tp.tp2) `min` CoveredStatus.CoveredWithOr
                    case _: CoveredStatus.Uncovered

                covered1 = isCovered(tp1)
                covered2 = isCovered(tp2)
                if (covered1 `min` covered2) >= CoveredStatus.CoveredWithOr and (covered1 `max` covered2) == CoveredStatus.Covered:
                    #println(s"useless subtype: $tp1 <:< $tp2")
                    False
                else: isSubType(tp1, tp2, approx.addLow)

            def isSubApproxHi(tp1: Type, tp2: Type): Boolean =
                tp1.eq(tp2) or tp2.ne(NothingType) and isSubType(tp1, tp2, approx.addHigh)

            def tryLiftedToThis1: Boolean =
                tp1a = liftToThis(tp1)
                (tp1a `ne` tp1) and recur(tp1a, tp2) and:
                    opaquesUsed := True
                    True

            def tryLiftedToThis2: Boolean =
                tp2a = liftToThis(tp2)
                (tp2a `ne` tp2) and recur(tp1, tp2a) and:
                    opaquesUsed := True
                    True

            def isCaptureVarComparison: Boolean =
                isCaptureCheckingOrSetup and tp1.derivesFromCapSet and tp2.derivesFromCapSet

            # begin recur
            if tp2 `eq` NoType: False
            else if tp1 `eq` tp2: True
            else:
                savedCstr = constraint
                savedGadt = ctx.gadt
                savedLogSize = undoLog.size

                inline def restore() =
                    state.constraint := savedCstr
                    ctx.gadtState.restore(savedGadt)
                    if undoLog.size != savedLogSize:
                        #println(i"ROLLBACK $tp1 <:< $tp2")
                        rollBack(savedLogSize)

                savedSuccessCount = successCount
                try:
                    result =
                        ctx.handleRecursive("is subtype?", () => i"{tp1} <:< {tp2}"):
                            inNestedLevel:
                                if recCount >= Config.LogPendingSubTypesThreshold: monitored := True
                                if monitored: monitoredIsSubType else: firstTry

                    if not result: restore()
                    else if recCount == 0 and needsGc:
                        state.gc()
                        needsGc := False
                    if (Stats.monitored): recordStatistics(result, savedSuccessCount)
                    result
                except Throwable as _ex_ :
                    match _ex_ :
                    case NonFatal(ex):
                        if ex.isInstanceOf[AssertionError]: showGoal(tp1, tp2)
                        recCount -= 1
                        restore()
                        successCount := savedSuccessCount
                        raise ex
                    case _: raise

    open def rollBack(prevSize: Int): Unit =
        """ Undo all actions in undoLog following prevSize"""
        var i := prevSize
        while i < undoLog.size:
            undoLog(i)()
            i += 1
        undoLog.takeInPlace(prevSize)

    open def atomicOp(op: => Boolean): Boolean =
        """ Treat `op` as an atomic compare operation. If one part fails, undo
            all previously inclusions of elements in capsets.
        """
        savedLogSize = undoLog.size
        if op: True
        else:
            rollBack(savedLogSize)
            False

    inline def inNestedLevel(inline op: Boolean): Boolean =
        """ Run `op` in a recursion level (indicated by `recCount`) increased by one.
            This affects when monitoring starts and how error notes are propagated.
            On exit, error notes added at the current level are either
             - promoted to the next outer level (in case of failure),
             - cancelled (in case of success).
        """
        recCount += 1
        result = op
        recCount -= 1
        if maxErrorLevel > recCount:
            if result:
                maxErrorLevel := -1
                errorNotes :=
                    errorNotes.filterConserve: p =>
                        val (level, note) = p
                        if level <= recCount:
                            if level > maxErrorLevel: maxErrorLevel := level
                            True
                        else: False
            else:
                errorNotes :=
                    errorNotes.mapConserve: p =>
                        val (level, note) = p
                        if level > recCount: (recCount, note) else: p
                maxErrorLevel := recCount
        result

    private def nonExprBaseType(tp: Type, cls: Symbol)(using Context): Type =
        if tp.isInstanceOf[ExprType]: NoType else: tp.baseType(cls)

    open def liftToThis(tp: Type): Type =
        """ If `tp` is an external reference to an enclosing module M that contains opaque types,
            convert to M.this.
            Note: It would be legal to do the lifting also if M does not contain opaque types,
            but in this case the retries in tryLiftedToThis would be redundant.
        """
        def findEnclosingThis(moduleClass: Symbol, `from`: Symbol): Type =
            if ((`from`.owner `eq` moduleClass) and `from`.isPackageObject and `from`.`is`(Opaque)):
                `from`.thisType
            else if (`from`.`is`(Package)): tp
            else if ((`from` `eq` moduleClass) and `from`.`is`(Opaque)): `from`.thisType
            else if (`from` `eq` NoSymbol): tp
            else: findEnclosingThis(moduleClass, `from`.owner)

        match tp:
        case (tp: TermRef) if tp.symbol.`is`(Module): findEnclosingThis(tp.symbol.moduleClass, ctx.owner)
        case (tp: TypeRef):
            pre1 = liftToThis(tp.prefix)
            if ((pre1 `ne` tp.prefix) and pre1.exists): tp.withPrefix(pre1) else: tp
        case (tp: ThisType) if tp.cls.`is`(Package): findEnclosingThis(tp.cls, ctx.owner)
        case (tp: AppliedType):
            tycon1 = liftToThis(tp.tycon)
            if (tycon1 `ne` tp.tycon): tp.derivedAppliedType(tycon1, tp.args) else: tp
        case (tp: TypeVar) if tp.isInstantiated: liftToThis(tp.instanceOpt)
        case (tp: AnnotatedType):
            parent1 = liftToThis(tp.parent)
            if (parent1 `ne` tp.parent): tp.derivedAnnotatedType(parent1, tp.annot) else: tp
        case _: tp

    open def natValue(tp: Type): Option[Int] =
        """ Optionally, the `n` such that `tp <:< ConstantType(Constant(n: Int))`"""
        match constValue(tp):
        case Some(Constant(n: Int)) if n >= 0: Some(n)
        case _: `None`

    open def constValue(tp: Type): Option[Constant] =
        """ Optionally, the constant `c` such that `tp <:< ConstantType(c)`"""
        ct = new AnyConstantType
        if (isSubTypeWhenFrozen(tp, ct)):
            match ct.tpe:
            case ConstantType(c): Some(c)
            case _: `None`
        else: `None`

    open def compareAtoms(tp1: Type, tp2: Type, knownSingletons: Boolean = False): Option[Boolean] =
        """ If both `tp1` and `tp2` have atoms information, compare the atoms
            in a Some, otherwise None.
            @param knownSingletons  If true, we are coming from a comparison of two singleton types
                                    This influences the comparison as shown below:

            Say you have singleton types p.type and q.type the atoms of p.type are `{p.type}..{p.type}`,
            and the atoms of `q.type` are `{}..{p.type}`. Normally the atom comparison between p's
            atoms and q's atoms gives false. But in this case we know that `q.type` is an alias of `p.type`
            so we are still allowed to conclude that `p.type <:< q.type`. A situation where this happens
            is in i6635.scala. Here,

               p: A, q: B & p.type   and we want to conclude that p.type <: q.type.
        """
        def canCompare(ts: Set[Type]) =
            """ Check whether we can compare the given set of atoms with another to determine
                a subtype test between OrTypes. There is one situation where this is not
                the case, which has to do with SkolemTypes. TreeChecker sometimes expects two
                types to be equal that have different skolems. To account for this, we identify
                two different skolems in all phases `p`, where `p.isTyper` is false.
                But in that case comparing two sets of atoms that contain skolems
                for equality would give the wrong result, so we should not use the sets
                for comparisons.
            """
            ctx.phase.isTyper or not ts.exists(_.existsPart(_.isInstanceOf[SkolemType], StopAt.Static))

        def verified(result: Boolean): Boolean =
            if Config.checkAtomsComparisons:
                try:
                    canCompareAtoms := False
                    regular = recur(tp1, tp2)
                    assert(
                        result == regular,
                        i"Atoms inconsistency for {tp1} <:< {tp2}\n              |atoms predicted {result}\n              |atoms1 = {tp1.atoms}\n              |atoms2 = {tp2.atoms}"
                    )
                finally: canCompareAtoms := True
            result

        match tp2.atoms:
        case Atoms.Range(lo2, hi2) if canCompareAtoms and canCompare(hi2):
            match tp1.atoms:
            case Atoms.Range(lo1, hi1):
                if hi1.subsetOf(lo2) or knownSingletons and hi2.size == 1 and hi1 == hi2: Some(verified(True))
                else if not lo1.subsetOf(hi2): Some(verified(False))
                else: `None`
            case _: Some(verified(recur(tp1, NothingType)))
        case _: `None`

    open def isSubArgs(args1: List[Type], args2: List[Type], tp1: Type, tparams2: List[ParamInfo]): Boolean =
        """ Subtype test for corresponding arguments in `args1`, `args2` according to
            variances in type parameters `tparams2`.

            @param  tp1       The applied type containing `args1`
            @param  tparams2  The type parameters of the type constructor applied to `args2`
        """
        def paramBounds(tparam: Symbol): TypeBounds =
            """ The bounds of parameter `tparam`, where all references to type paramneters
                are replaced by corresponding arguments (or their approximations in the case of
                wildcard arguments).
            """
            tparam.info.substApprox(tparams2.asInstanceOf[List[Symbol]], args2).bounds

        def recurArgs(args1: List[Type], args2: List[Type], tparams2: List[ParamInfo], canDefer: Boolean, deferred1: List[Type], deferred2: List[Type], deferredTparams2: List[ParamInfo]): Boolean =
            """ Test all arguments. Incomplete argument tests (according to isIncomplete) are deferred in
                the first run and picked up in the second.
            """
            if args1.isEmpty:
                args2.isEmpty
                and (deferred1.isEmpty or recurArgs(deferred1.reverse, deferred2.reverse, deferredTparams2.reverse, canDefer = False, Nil, Nil, Nil))
            else:
                args2.nonEmpty and tparams2.nonEmpty and:
                    tparam = tparams2.head
                    v = tparam.paramVarianceSign

                    def isIncomplete(arg1: Type, arg2: Type): Boolean =
                        """ An argument test is incomplete if it implies a comparison A <: B where
                            A is an AndType or B is an OrType. In these cases we need to run an
                            either, which can lose solutions if there are type variables involved.
                            So we defer such tests to run last, on the chance that some other argument
                            comparison will instantiate or constrain type variables first.
                        """
                        arg1d = arg1.stripped
                        arg2d = arg2.stripped
                        (v >= 0) and (arg1d.isInstanceOf[AndType] or arg2d.isInstanceOf[OrType])
                        or (v <= 0) and (arg1d.isInstanceOf[OrType] or arg2d.isInstanceOf[AndType])

                    def compareCaptured(arg1: TypeBounds, arg2: Type) =
                        """ Try a capture conversion:
                            If the original left-hand type `leftRoot` is a path `p.type`,
                            and the current widened left type is an application with wildcard arguments
                            such as `C[?]`, where `X` is `C`'s type parameter corresponding to the `_` argument,
                            compare with `C[p.X]` instead. Otherwise approximate based on variance.
                            Also do a capture conversion in either of the following cases:

                             - If we are after typer. We generally relax soundness requirements then.
                               We need the relaxed condition to correctly compute overriding relationships.
                               Missing this case led to AbstractMethod errors in the bootstrap.

                             - If we are in mode TypevarsMissContext, which means we test implicits
                               for eligibility. In this case, we can be more permissive, since it's
                               just a pre-check. This relaxation is needed since the full
                               implicit typing might perform an adaptation that skolemizes the
                               type of a synthesized tree before comparing it with an expected type.
                               But no such adaptation is applied for implicit eligibility
                               testing, so we have to compensate.

                            Note: Doing the capture conversion on path types is actually not necessary
                            since we can already deal with the situation through skolemization in Typer#captureWildcards.
                            But performance tests indicate that it's better to do it, since we avoid
                            skolemizations, which are more expensive . And, besides, capture conversion on
                            paths is less intrusive than skolemization.
                        """
                        match tparam:
                        case (tparam: Symbol):
                            leftr = leftRoot.nn
                            if (leftr.isStable or ctx.isAfterTyper or ctx.mode.`is`(Mode.TypevarsMissContext)) and leftr.isValueType and leftr.member(tparam.name).exists:
                                captured = TypeRef(leftr, tparam)
                                try: isSubArg(captured, arg2)
                                except TypeError as ex:
                                    # The captured reference could be illegal and cause a
                                    # TypeError to be thrown in argDenot
                                    False
                            else if (v > 0): isSubType(paramBounds(tparam).hi, arg2)
                            else if (v < 0): isSubType(arg2, paramBounds(tparam).lo)
                            else: False
                        case _: False

                    def isSubArg(arg1: Type, arg2: Type): Boolean =
                        match arg2:
                        case (arg2: TypeBounds):
                            arg1norm =
                                match arg1:
                                case (arg1: TypeBounds):
                                    match tparam:
                                    case (tparam: Symbol): arg1 & paramBounds(tparam)
                                    case _: arg1  # This case can only arise when a hk-type is illegally instantiated with a wildcard
                                case _: arg1

                            arg2.contains(arg1norm)
                        case ExprType(arg2res) if ctx.phaseId > elimByNamePhase.id and not ctx.erasedTypes and defn.isByNameFunction(arg1.dealias):
                            # ElimByName maps `=> T` to `()? => T`, but only in method parameters. It leaves
                            # embedded `=> T` arguments alone. This clause needs to compensate for that.
                            isSubArg(arg1.dealias.argInfos.head, arg2res)
                        case _:
                            match arg1:
                            # subCapturesRange is important for invariant arguments that get expanded
                            # to TypeBounds where each bound is obtained by adding a captureset variable
                            # to the argument type. If subCapturesRange returns true we know that arg1's'
                            # capture set can be unified with arg2's capture set, so it only remains to
                            # check the underlying types with `isSubArg`.
                            case (arg1: TypeBounds):
                                CaptureSet.subCapturesRange(arg1, arg2) and isSubArg(arg1.hi.stripOneCapturing, arg2.stripOneCapturing)
                                or compareCaptured(arg1, arg2)
                            case ExprType(arg1res) if ctx.phaseId > elimByNamePhase.id and not ctx.erasedTypes and defn.isByNameFunction(arg2.dealias):
                                isSubArg(arg1res, arg2.argInfos.head)
                            case _:
                                if v < 0:
                                    isValidSubtype = isSubType(arg2, arg1)
                                    # Specialized traits have special variance rules because they have special erasure
                                    if tp1.classSymbol.isSpecializedTrait and Specialization.traitParamIsSpecialized(tp1.classSymbol, tparam.paramRef.typeSymbol) and isValidSubtype and not (DesugarSpecializedTraits.isSameErasureBucket(arg1, arg2)):
                                        addErrorNote(IllegalVarianceInSpecializedTraitsNote())
                                        False
                                    else: #[ Normal contravariance case ]# isValidSubtype
                                else if v > 0:
                                    isValidSubtype = isSubType(arg1, arg2)
                                    # Specialized traits have special variance rules because they have special erasure
                                    if tp1.classSymbol.isSpecializedTrait and Specialization.traitParamIsSpecialized(tp1.classSymbol, tparam.paramRef.typeSymbol) and isValidSubtype and (arg1 `ne` arg2) and (arg1.classSymbol == defn.NothingClass):
                                        addErrorNote(IllegalVarianceInSpecializedTraitsNote())
                                        False
                                    else: #[ Normal covariance case ]# isValidSubtype
                                else: isSameType(arg2, arg1)

                    arg1 = args1.head
                    arg2 = args2.head
                    rest1 = args1.tail
                    # skip the incompleteness test if this is the last argument and no previous argument tests were incomplete
                    if not canDefer or rest1.isEmpty and deferred1.isEmpty or not isIncomplete(arg1, arg2):
                        isSubArg(arg1, arg2)
                        and recurArgs(rest1, args2.tail, tparams2.tail, canDefer, deferred1, deferred2, deferredTparams2)
                    else:
                        recurArgs(
                            rest1,
                            args2.tail,
                            tparams2.tail,
                            canDefer,
                            arg1 :: deferred1,
                            arg2 :: deferred2,
                            tparams2.head :: deferredTparams2
                        )

        recurArgs(args1, args2, tparams2, canDefer = True, Nil, Nil, Nil)

    private def testLifted(tp1: Type, tp2: Type, tparams: List[TypeParamInfo], p: Type => Boolean): Boolean =
        """ Test whether `tp1` has a base type of the form `B[T1, ..., Tn]` where
             - `B` derives from one of the class symbols of `tp2`,
             - the type parameters of `B` match one-by-one the variances of `tparams`,
             - `B` satisfies predicate `p`.
        """
        classBounds = tp2.classSymbols

        def recur(bcs: List[ClassSymbol]): Boolean =
            match bcs:
            case bc :: bcs1:
                classBounds.exists(bc.derivesFrom) and variancesConform(bc.typeParams, tparams) and p(nonExprBaseType(tp1, bc))
                or recur(bcs1)
            case nil: False

        recur(tp1.baseClasses)

    private def fixRecs(anchor: SingletonType, tp: Type): Type =
        """ Replace any top-level recursive type `{ z => T }` in `tp` with
            `[z := anchor]T`.
        """
        def fix(tp: Type): Type =
            match tp.stripTypeVar:
            case (tp: RecType): fix(tp.parent).substRecThis(tp, anchor)
            case (tp: RefinedType): tp.derivedRefinedType(parent = fix(tp.parent))
            case (tp: TypeParamRef): fixOrElse(bounds(tp).hi, tp)
            case (tp: TypeProxy): fixOrElse(tp.superType, tp)
            case (tp: AndType): tp.derivedAndType(fix(tp.tp1), fix(tp.tp2))
            case (tp: OrType): tp.derivedOrType(fix(tp.tp1), fix(tp.tp2))
            case tp: tp

        def fixOrElse(tp: Type, fallback: Type) =
            tp1 = fix(tp)
            if (tp1 `ne` tp): tp1 else: fallback

        fix(tp)

    #[protected]# open def either(op1: => Boolean, op2: => Boolean): Boolean =
        """ Returns true iff the result of evaluating either `op1` or `op2` is true and approximates resulting constraints.

            If `necessaryConstraintsOnly` is true, we keep the smaller constraint if
            any, or no constraint at all.

            Otherwise, we infer _sufficient_ constraints: we try to keep the smaller of
            the two constraints, but if neither is smaller than the other, we just pick
            the first one.
        """
        Stats.record("TypeComparer.either")
        if necessaryConstraintsOnly: necessaryEither(op1, op2) else: sufficientEither(op1, op2)

    private inline def sufficientEither(inline op1: => Boolean, inline op2: => Boolean): Boolean =
        """ Returns true iff the result of evaluating either `op1` or `op2` is true,
            trying at the same time to keep the constraint as wide as possible.
            E.g, if

              tp11 <:< tp12 = true   with post-constraint c1
              tp12 <:< tp22 = true   with post-constraint c2

            and c1 subsumes c2, then c2 is kept as the post-constraint of the result,
            otherwise c1 is kept.

            This method is used to approximate a solution in one of the following cases

               T1 & T2 <:< T3
               T1 <:< T2 | T3

            In the first case (the second one is analogous), we have a choice whether we
            want to establish the subtyping judgement using

               T1 <:< T3   or    T2 <:< T3

            as a precondition. Either precondition might constrain type variables.
            The purpose of this method is to pick the precondition that constrains less.
            The method is not complete, because sometimes there is no best solution. Example:

               A? & B?  <:  T

            Here, each precondition leads to a different constraint, and neither of
            the two post-constraints subsumes the other.

            Note that to be complete when it comes to typechecking, we would instead need to backtrack
            and attempt to typecheck with the other constraint.

            Method name comes from the notion that we are keeping a constraint which is sufficient to satisfy
            one of subtyping relationships.
        """
        preConstraint = constraint
        if op1: tryAlso(preConstraint, op2) else: op2

    private inline def tryAlso(preConstraint: Constraint, inline op: => Boolean): {True} =
        """ Check whether `op` generates a weaker constraint than the
            current constraint if we run it starting with `preConstraint`.
            If that's the case, replace the current constraint with the
            constraint generated by `op`.
        """
        if constraint `ne` preConstraint:
            # check whether `op2` generates a weaker constraint than `op1`
            leftConstraint = constraint
            constraint := preConstraint

            # See tests/pos-deep-subtype/i21015.scala for an example of why this try/catch is needed
            res =
                try: op
                except RecursionOverflow: False

            if not (res and subsumes(leftConstraint, constraint, preConstraint)):
                if constr != noPrinter and not subsumes(constraint, leftConstraint, preConstraint):
                    constr.println(i"CUT - prefer {leftConstraint} over {constraint}")
                constraint := leftConstraint
        True

    private def necessaryEither(op1: => Boolean, op2: => Boolean): Boolean =
        """ Returns true iff the result of evaluating either `op1` or `op2` is true, keeping the smaller constraint if any.
            E.g., if

              tp11 <:< tp12 = true   with constraint c1 and GADT constraint g1
              tp12 <:< tp22 = true   with constraint c2 and GADT constraint g2

            We keep:
              - (c1, g1) if c2 subsumes c1 and g2 subsumes g1
              - (c2, g2) if c1 subsumes c2 and g1 subsumes g2
              - neither constraint pair otherwise.

            Like [[sufficientEither]], this method is used to approximate a solution in one of the following cases:

               T1 & T2 <:< T3
               T1 <:< T2 | T3

            But this method is used when `useNecessaryEither` is true, like when we are attempting
            to infer GADT constraints that necessarily follow from the subtyping relationship. For instance, if we have

               enum Expr[T] {
                 case IntExpr(i: Int) extends Expr[Int]
                 case StrExpr(s: String) extends Expr[String]
               }

            and `A` is an abstract type and we know that

               Expr[A] <: IntExpr | StrExpr

            (the case with &-type is analogous) then this may follow either from

               Expr[A] <: IntExpr    or    Expr[A] <: StrExpr

            Since we don't know which branch is true, we need to give up and not keep either constraint. OTOH, if one
            constraint pair is subsumed by the other, we know that it is necessary for both cases and therefore we can
            keep it.

            Like [[sufficientEither]], this method is not complete because sometimes, the necessary constraint
            is neither of the pairs. For instance, if

               g1 = { A = Int, B = String }
               g2 = { A = Int, B = Int }

            then the necessary constraint is { A = Int }, but correctly inferring that is, as far as we know, too expensive.

            This method is also used in ConstrainResult mode
            to avoid inference getting stuck due to lack of backtracking,
            see or-inf.scala and and-inf.scala for examples.

            Method name comes from the notion that we are keeping the constraint which is necessary to satisfy both
            subtyping relationships.
        """
        preConstraint = constraint
        preGadt = ctx.gadt

        def allSubsumes(leftGadt: GadtConstraint, rightGadt: GadtConstraint, left: Constraint, right: Constraint): Boolean =
            subsumes(left, right, preConstraint)
            and subsumes(leftGadt.constraint, rightGadt.constraint, preGadt.constraint)

        if op1:
            op1Constraint = constraint
            op1Gadt = ctx.gadt
            constraint := preConstraint
            ctx.gadtState.restore(preGadt)
            if op2:
                if allSubsumes(op1Gadt, ctx.gadt, op1Constraint, constraint):
                    gadts.println(i"GADT CUT - prefer {ctx.gadt} over {op1Gadt}")
                    constr.println(i"CUT - prefer {constraint} over {op1Constraint}")
                else if allSubsumes(ctx.gadt, op1Gadt, constraint, op1Constraint):
                    gadts.println(i"GADT CUT - prefer {op1Gadt} over {ctx.gadt}")
                    constr.println(i"CUT - prefer {op1Constraint} over {constraint}")
                    constraint := op1Constraint
                    ctx.gadtState.restore(op1Gadt)
                else:
                    gadts.println(i"GADT CUT - no constraint is preferable, reverting to {preGadt}")
                    constr.println(i"CUT - no constraint is preferable, reverting to {preConstraint}")
                    constraint := preConstraint
                    ctx.gadtState.restore(preGadt)
            else:
                constraint := op1Constraint
                ctx.gadtState.restore(op1Gadt)
            True
        else: op2
    end necessaryEither

    open def necessaryGadtConstraint(constrs: List[GadtConstraint], preGadt: GadtConstraint)(using Context): Option[GadtConstraint] =
        """ Finds the necessary (the weakest) GADT constraint among a list of them.
           It returns the one being subsumed by all others if exists, and `None` otherwise.

           This is used when typechecking pattern alternatives, for instance:

             enum Expr[+T]:
               case I1(x: Int) extends Expr[Int]
               case I2(x: Int) extends Expr[Int]
               case B(x: Boolean) extends Expr[Boolean]
             import Expr.*

           The following function should compile:

             def foo[T](e: Expr[T]): T = e match
               case I1(_) | I2(_) => 42

           since `T >: Int` is subsumed by both alternatives in the first match clause.

           However, the following should not:

             def foo[T](e: Expr[T]): T = e match
               case I1(_) | B(_) => 42

           since the `I1(_)` case gives the constraint `T >: Int` while `B(_)` gives `T >: Boolean`.
           Neither of the constraints is subsumed by the other.
        """
        boundary:
            match constrs:
            case Nil: `break`(`None`)
            case c0 :: constrs:
                var weakest := c0
                for c in constrs:
                    if subsumes(weakest.constraint, c.constraint, preGadt.constraint): weakest := c
                    else if not subsumes(c.constraint, weakest.constraint, preGadt.constraint):
                        # this two constraints are disjoint
                        `break`(`None`)
                `break`(Some(weakest))

    inline def rollbackConstraintsUnless(inline op: Boolean): Boolean =
        saved = constraint
        var result := False
        try: result := ctx.gadtState.rollbackGadtUnless(op)
        finally: if not result: constraint := saved
        result

    open def decomposeRefinements(tp: Type, refines: List[(Name, Type)]): Type =
        """ Decompose into conjunction of types each of which has only a single refinement"""
        match tp:
        case RefinedType(parent, rname, rinfo): decomposeRefinements(parent, (rname, rinfo) :: refines)
        case AndType(tp1, tp2):
            AndType(decomposeRefinements(tp1, refines), decomposeRefinements(tp2, refines))
        case _: refines.map((RefinedType(tp, _, _): Type)).reduce(AndType(_, _))

    open def containsAnd(tp: Type): Boolean =
        """ Can comparing this type on the left lead to an either? This is the case if
            the type is and AndType or contains embedded occurrences of AndTypes
        """
        match tp:
        case (tp: AndType): True
        case OrType(tp1, tp2): containsAnd(tp1) or containsAnd(tp2)
        case (tp: TypeParamRef): containsAnd(bounds(tp).hi)
        case (tp: TypeRef):
            containsAnd(tp.info.hiBound) or tp.symbol.onGadtBounds(gbounds => containsAnd(gbounds.hi))
        case (tp: TypeProxy): containsAnd(tp.superType)
        case _: False

    open def hasMatchingMember(name: Name, tp1: Type, tp2: RefinedType): Boolean =
        """ Does type `tp1` have a member with name `name` whose normalized type is a subtype of
            the normalized type of the refinement of `tp2`?
            Normalization is as follows: If `tp2` contains a skolem to its refinement type,
            rebase both itself and the member info of `tp` on a freshly created skolem type.
        """
        trace(i"hasMatchingMember({tp1} . {name} :? {tp2.refinedInfo}), mbr: {tp1.member(name).info}", subtyping):
            # If the member is an abstract type and the prefix is a path, compare the member itself
            # instead of its bounds. This case is needed situations like:
            #
            #    class C { type T }
            #    val foo: C
            #    foo.type <: C { type T {= , <: , >:} foo.T }
            #
            # or like:
            #
            #    class C[T]
            #    C[?] <: C[TV]
            #
            # where TV is a type variable. See i2397.scala for an example of the latter.
            def matchAbstractTypeMember(info1: Type): Boolean =
                match info1:
                case TypeBounds(lo, hi) if lo `ne` hi:
                    match tp2.refinedInfo:
                    case (rinfo2: TypeBounds) if tp1.isStable:
                        ref1 = tp1.widenExpr.select(name)
                        isSubType(rinfo2.lo, ref1) and isSubType(ref1, rinfo2.hi)
                    case _: False
                case _: False

            # An additional check for type member matching: If the refinement of the
            # supertype `tp2` does not refer to a member symbol defined in the parent of `tp2`.
            # then the symbol referred to in the subtype must have a signature that coincides
            # in its parameters with the refinement's signature. The reason for the check
            # is that if the refinement does not refer to a member symbol, we will have to
            # resort to reflection to invoke the member. And Java reflection needs to know exact
            # erased parameter types. See neg/i12211.scala. Other reflection algorithms could
            # conceivably dispatch without knowing precise parameter signatures. One can signal
            # this by inheriting from the `scala.Selectable.WithoutPreciseParameterTypes` marker trait,
            # in which case the signature test is elided.
            # We also relax signature checking when checking bounds,
            # for instance in tests/pos/i17222.izumi.min.scala
            # the `go` method info as seen from `Foo` is `>: (in: Any): Unit <: (Nothing): Unit`
            # So the parameter types conform but their signatures don't match.
            def sigsOK(symInfo: Type, info2: Type) =
                tp2.underlyingClassRef(refinementOK = True).member(name).exists or tp2.derivesFrom(defn.WithoutPreciseParameterTypesClass) or ctx.mode.`is`(Mode.CheckBoundsOrSelfType)
                or symInfo.isInstanceOf[MethodType] and symInfo.signature.consistentParams(info2.signature)

            def tp1IsSingleton: Boolean = tp1.isInstanceOf[SingletonType]

            # A relaxed version of isSubType, which compares method types
            # under the standard arrow rule which is contravariant in the parameter types,
            # but under the condition that signatures might have to match (see sigsOK)
            # This relaxed version is needed to correctly compare dependent function types.
            # See pos/i12211.scala.
            def isSubInfo(info1: Type, info2: Type, symInfo: Type): Boolean =
                match info2:
                case (info2: MethodType):
                    match info1:
                    case (info1: MethodType):
                        symInfo1 = symInfo.stripPoly
                        matchingMethodParams(info1, info2, precise = False) and isSubInfo(info1.resultType, info2.resultType.subst(info2, info1), symInfo1.resultType)
                        and sigsOK(symInfo1, info2)
                    case _: inFrozenGadtIf(tp1IsSingleton)(isSubType(info1, info2))
                case _: inFrozenGadtIf(tp1IsSingleton)(isSubType(info1, info2))

            def qualifies(m: SingleDenotation): Boolean =
                info2 = tp2.refinedInfo
                isExpr2 = info2.isInstanceOf[ExprType]

                var info1 :=
                    match m.info:
                    case (info1: ValueType) if isExpr2 or m.symbol.isMutableVarOrAccessor:
                        # OK: { val x: T } <: { def x: T }
                        # OK: { var x: T } <: { def x: T }
                        # NO: { var x: T } <: { val x: T }
                        ExprType(info1)
                    case MethodType(Nil) as info1 if isExpr2 and m.symbol.`is`(JavaDefined):
                        # OK{ { def x(): T } <: { def x: T} // if x is Java defined
                        ExprType(info1.resType)
                    case info1: info1

                m.symbol.hasTargetName(m.symbol.name)
                and (isSubInfo(info1, info2, m.symbol.info.orElse(info1)) or matchAbstractTypeMember(m.info) or (tp1.isStable and m.symbol.isStableMember and isSubType(TermRef(tp1, m.symbol), tp2.refinedInfo)))
            end qualifies

            tp1.member(name).hasAltWithInline(qualifies)

    def ensureStableSingleton(tp: Type): SingletonType =
        match tp.stripTypeVar:
        case (tp: SingletonType) if tp.isStable: tp
        case (tp: ValueType): SkolemType(tp)
        case (tp: TypeProxy): ensureStableSingleton(tp.superType)
        case tp:
            assert(ctx.reporter.errorsReported)
            SkolemType(tp)

    private def skipMatching(tp1: Type, tp2: RefinedType): Type =
        """ Skip refinements in `tp2` which match corresponding refinements in `tp1`.
            "Match" means:
             - they appear in the same order,
             - they refine the same names,
             - the refinement in `tp1` is an alias type, and
             - neither refinement refers back to the refined type via a refined this.
            @return  The parent type of `tp2` after skipping the matching refinements.
        """
        match tp1:
        case RefinedType(parent1, name1, rinfo1: TypeAlias) as tp1 if name1 == tp2.refinedName:
            match tp2.parent:
            case (parent2: RefinedType): skipMatching(parent1, parent2)
            case parent2: parent2
        case _: tp2

    private def isSubRefinements(tp1: RefinedType, tp2: RefinedType, limit: Type): Boolean =
        """ Are refinements in `tp1` pairwise subtypes of the refinements of `tp2`
            up to parent type `limit`?
            @pre `tp1` has the necessary number of refinements, they are type aliases,
                 and their names match the corresponding refinements in `tp2`.
                 Further, no refinement refers back to the refined type via a refined this.
            The precondition is established by `skipMatching`.
        """
        isSubType(tp1.refinedInfo, tp2.refinedInfo)
        and ((tp2.parent `eq` limit) or isSubRefinements(tp1.parent.asInstanceOf[RefinedType], tp2.parent.asInstanceOf[RefinedType], limit))

    open def isMatchedByProto(proto: ProtoType, tp: Type): Boolean =
        """ Defer constraining type variables when compared against prototypes"""
        match tp.stripTypeVar:
        case (tp: TypeParamRef) if constraint.contains(tp): True
        case _: proto.isMatchedBy(tp, keepConstraint = True)

    private def narrowGADTBounds(tr: NamedType, bound: Type, approx: ApproxState, isUpper: Boolean): Boolean =
        """ Narrow gadt.bounds for the type parameter referenced by `tr` to include
            `bound` as an upper or lower bound (which depends on `isUpper`).
            Test that the resulting bounds are still satisfiable.
        """
        boundImprecise = approx.high or approx.low
        ctx.mode.`is`(Mode.GadtConstraintInference) and not frozenGadt and not frozenConstraint and not boundImprecise and:
            tparam = tr.symbol
            gadts.println:
                i"narrow gadt bound of {tparam}: {tparam.info} from {if (isUpper): "above" else: "below"} to {bound} {bound.toString} {bound.isRef(tparam)}"
            if (bound.isRef(tparam)): False
            else: ctx.gadtState.rollbackGadtUnless(gadtAddBound(tparam, bound, isUpper))

    # Tests around `matches`

    def matchesType(tp1: Type, tp2: Type, relaxed: Boolean): Boolean =
        """ A function implementing `tp1` matches `tp2`."""
        match tp1.widen:
        case (tp1: MethodType):
            match tp2.widen:
            case (tp2: MethodType):
                # implicitness is ignored when matching
                matchingMethodParams(tp1, tp2)
                and matchesType(tp1.resultType, tp2.resultType.subst(tp2, tp1), relaxed)
            case tp2: relaxed and tp1.paramNames.isEmpty and matchesType(tp1.resultType, tp2, relaxed)
        case (tp1: PolyType):
            match tp2.widen:
            case (tp2: PolyType):
                tp1.paramNames.hasSameLengthAs(tp2.paramNames)
                and matchesType(tp1.resultType, tp2.resultType.subst(tp2, tp1), relaxed)
            case _: False
        case _:
            match tp2.widen:
            case (_: PolyType): False
            case (tp2: MethodType):
                relaxed and tp2.paramNames.isEmpty and matchesType(tp1, tp2.resultType, relaxed)
            case tp2: relaxed or isSameType(tp1, tp2)

    open def matchingMethodParams(tp1: MethodType, tp2: MethodType, precise: Boolean = True): Boolean =
        """ Do the parameter types of `tp1` and `tp2` match in a way that allows `tp1`
            to override `tp2` ? Two modes: precise or not.
            If `precise` is set (which is the default) this is the case if they're pairwise `=:=`.
            Otherwise parameters in `tp2` must be subtypes of corresponding parameters in `tp1`.
        """
        def loop(formals1: List[Type], formals2: List[Type]): Boolean =
            match formals1:
            case formal1 :: rest1:
                match formals2:
                case formal2 :: rest2:
                    formal2a = if (tp2.isParamDependent): formal2.subst(tp2, tp1) else: formal2

                    paramsMatch =
                        if precise: isSameTypeWhenFrozen(formal1, formal2a)
                        else if isCaptureCheckingOrSetup:
                            # allow to constrain capture set variables
                            isSubType(formal2a, formal1)
                        else: isSubTypeWhenFrozen(formal2a, formal1)

                    paramsMatch and loop(rest1, rest2)
                case nil: False
            case nil: formals2.isEmpty

        # If methods have erased parameters, then the erased parameters must match
        erasedValid =
            (not tp1.hasErasedParams and not tp2.hasErasedParams)
            or (tp1.paramErasureStatuses == tp2.paramErasureStatuses)

        erasedValid and loop(tp1.paramInfos, tp2.paramInfos)

    open def matchingPolyParams(tp1: PolyType, tp2: PolyType): Boolean =
        """ Do the parameter types of `tp1` and `tp2` match in a way that allows `tp1`
            to override `tp2` ? This is the case if they're pairwise >:>.
        """
        def loop(formals1: List[Type], formals2: List[Type]): Boolean =
            match formals1:
            case formal1 :: rest1:
                match formals2:
                case formal2 :: rest2:
                    formal2a = formal2.subst(tp2, tp1)
                    isSubTypeWhenFrozen(formal2a, formal1) and loop(rest1, rest2)
                case nil: False
            case nil: formals2.isEmpty

        loop(tp1.paramInfos, tp2.paramInfos)

    # Type equality =:=

    open def isSameType(tp1: Type, tp2: Type): Boolean =
        """ Two types are the same if they are mutual subtypes of each other.
            To avoid exponential blowup for deeply nested invariant applied types,
            we cache successes once the stack of outstanding isSameTypes reaches
            depth `startSameTypeTrackingLevel`. See pos/i15525.scala, where this matters.
        """
        if tp1 `eq` NoType: False
        else if tp1 `eq` tp2: True
        else if sames != None and (sames.nn.lookup(tp1) `eq` tp2): True
        else:
            savedSames = sames
            sameLevel += 1
            if sameLevel >= startSameTypeTrackingLevel:
                Stats.record("cache same type")
                sames := new util.EqHashMap

            res =
                try: rollbackConstraintsUnless(isSubType(tp1, tp2) and isSubType(tp2, tp1))
                finally:
                    sameLevel -= 1
                    sames := savedSames

            if res and sames != None: sames.nn(tp2) := tp1
            res

    override #[protected]# open def isSame(tp1: Type, tp2: Type)(using Context): Boolean =
        isSameType(tp1, tp2)

    open def isSameRef(tp1: Type, tp2: Type): Boolean =
        """ Same as `isSameType` but also can be applied to overloaded TermRefs, where
            two overloaded refs are the same if they have pairwise equal alternatives
        """
        trace(s"isSameRef({tp1}, {tp2}"):
            def isSubRef(tp1: Type, tp2: Type): Boolean =
                match tp1:
                case (tp1: TermRef) if tp1.isOverloaded: tp1.alternatives `forall` (isSubRef(_, tp2))
                case _:
                    match tp2:
                    case (tp2: TermRef) if tp2.isOverloaded: tp2.alternatives `exists` (isSubRef(tp1, _))
                    case _: isSubType(tp1, tp2)

            isSubRef(tp1, tp2) and isSubRef(tp2, tp1)

    open def singletonInterval(tp1: Type, tp2: Type): Type =
        """ If the range `tp1..tp2` consist of a single type, that type, otherwise NoType`.
            This is the case if `tp1 =:= tp2`, but also if `tp1 <:< tp2`, `tp1` is a singleton type,
            and `tp2` derives from `scala.Singleton` and `sourceVersion.enablesDistributeAnd` (or vice-versa).
            Examples of the latter case:

               "name".type .. Singleton
               "name".type .. String & Singleton
               Singleton .. "name".type
               String & Singleton .. "name".type

            All consist of the single type `"name".type`.
        """
        def isSingletonBounds(lo: Type, hi: Type) =
            lo.isSingleton and hi.derivesFrom(defn.SingletonClass) and isSubTypeWhenFrozen(lo, hi)

        if (isSameTypeWhenFrozen(tp1, tp2)): tp1
        else if sourceVersion.enablesDistributeAnd:
            if (isSingletonBounds(tp1, tp2)): tp1
            else if (isSingletonBounds(tp2, tp1)): tp2
            else: NoType
        else: NoType

    open def glb(tp1: Type, tp2: Type): Type =
        """ The greatest lower bound of two types"""
        ctx.handleRecursive("find the greatest lower bound of", () => i"{tp1} and {tp2}"):
            #[ trace(s"glb(${tp1.show}, ${tp2.show})", subtyping, show = true): ]# if tp1 `eq` tp2: tp1
            else if not tp1.exists or (tp1 `eq` WildcardType): tp2
            else if not tp2.exists or (tp2 `eq` WildcardType): tp1
            else if tp1.isAny and not tp2.isLambdaSub or tp1.isAnyKind or isBottom(tp2): tp2
            else if tp2.isAny and not tp1.isLambdaSub or tp2.isAnyKind or isBottom(tp1): tp1
            else:
                def mergedGlb(tp1: Type, tp2: Type): Type =
                    tp1a = dropIfSuper(tp1, tp2)
                    if tp1a `ne` tp1: glb(tp1a, tp2)
                    else:
                        tp2a = dropIfSuper(tp2, tp1)
                        if tp2a `ne` tp2: glb(tp1, tp2a)  # normalize to disjunctive normal form if possible.
                        else:
                            match tp2:
                            case OrType(tp2L, tp2R) as tp2: lub(tp1 & tp2L, tp1 & tp2R, isSoft = tp2.isSoft)
                            case _:
                                match tp1:
                                case OrType(tp1L, tp1R) as tp1: lub(tp1L & tp2, tp1R & tp2, isSoft = tp1.isSoft)
                                case (tp1: ConstantType):
                                    match tp2:
                                    case (tp2: ConstantType):
                                        # Make use of the fact that the intersection of two constant types
                                        # types which are not subtypes of each other is known to be empty.
                                        # Note: The same does not apply to singleton types in general.
                                        # E.g. we could have a pattern match against `x.type & y.type`
                                        # which might succeed if `x` and `y` happen to be the same ref
                                        # at run time. It would not work to replace that with `Nothing`.
                                        # However, maybe we can still apply the replacement to
                                        # types which are not explicitly written.
                                        NothingType
                                    case _: andType(tp1, tp2)
                                case _: andType(tp1, tp2)
                end mergedGlb

                mergedGlb(dropExpr(tp1.stripLazyRef), dropExpr(tp2.stripLazyRef))
    end glb

    open def widenInUnions(using Context): Boolean = migrateTo3 or ctx.erasedTypes

    open def lub(tp1: Type, tp2: Type, canConstrain: Boolean = False, isSoft: Boolean = True): Type =
        """ The least upper bound of two types
            @param canConstrain  If true, new constraints might be added to simplify the lub.
            @param isSoft        If the lub is a union, this determines whether it's a soft union.
        """
        #[ trace(s"lub(${tp1.show}, ${tp2.show}, canConstrain=$canConstrain, isSoft=$isSoft)", subtyping, show = true): ]# if tp1 `eq` tp2: tp1
        else if not tp1.exists or (tp2 `eq` WildcardType): tp1
        else if not tp2.exists or (tp1 `eq` WildcardType): tp2
        else if tp1.isAny and not tp2.isLambdaSub or tp1.isAnyKind or isBottom(tp2): tp1
        else if tp2.isAny and not tp1.isLambdaSub or tp2.isAnyKind or isBottom(tp1): tp2
        else:
            def mergedLub(tp1: Type, tp2: Type): Type =
                # First, if tp1 and tp2 are the same singleton type, return one of them.
                if tp1.isSingleton and isSubType(tp1, tp2, whenFrozen = not canConstrain): return tp2
                if tp2.isSingleton and isSubType(tp2, tp1, whenFrozen = not canConstrain): return tp1
                # Second, handle special cases when tp1 and tp2 are disjunctions of
                # singleton types. This saves time otherwise spent in
                # costly subtype comparisons performed in dropIfSub below.
                match tp1.atoms:
                case Atoms.Range(lo1, hi1) if not widenInUnions:
                    match tp2.atoms:
                    case Atoms.Range(lo2, hi2):
                        if hi1.subsetOf(lo2): return tp2
                        if hi2.subsetOf(lo1): return tp1
                        if (hi1 & hi2).isEmpty: return orType(tp1, tp2, isSoft = isSoft)
                    case none: ()
                case none: ()
                # Third, try to simplify after widening as follows:
                #  1. Drop all or-factors in tp2 that are subtypes of an or-factor
                #     in tp1, yielding tp2Final.
                #  2. Drop all or-factors in tp1 that are subtypes of an or-factor
                #     in tp2Final, yielding tp1Final.
                #  3. Combine the two final types in an OrType
                def widen(tp: Type) = if widenInUnions: tp.widen else: tp.widenIfUnstable
                tp1w = widen(tp1)
                tp2w = widen(tp2)
                tp2Final = dropIfSub(tp2w, tp1w, canConstrain)
                tp1Final = dropIfSub(tp1w, tp2Final, canConstrain)
                recombine(tp1Final, tp2Final, orType(_, _, isSoft = isSoft))
            end mergedLub

            mergedLub(dropExpr(tp1.stripLazyRef), dropExpr(tp2.stripLazyRef))
    end lub

    open def lubArgs(args1: List[Type], args2: List[Type], tparams: List[TypeParamInfo], canConstrain: Boolean = False): List[Type] =
        """ Try to produce joint arguments for a lub `A[T_1, ..., T_n] | A[T_1', ..., T_n']` using
            the following strategies:

              - if arguments are the same, that argument.
              - if corresponding parameter variance is co/contra-variant, the lub/glb.
              - otherwise a TypeBounds containing both arguments
        """
        match tparams:
        case tparam :: tparamsRest:
            val arg1 :: args1Rest = (args1: @unchecked)
            val arg2 :: args2Rest = (args2: @unchecked)
            common = singletonInterval(arg1, arg2)
            v = tparam.paramVarianceSign

            lubArg =
                if (common.exists): common
                else if (v > 0): lub(arg1.hiBound, arg2.hiBound, canConstrain)
                else if (v < 0): glb(arg1.loBound, arg2.loBound)
                else: TypeBounds(glb(arg1.loBound, arg2.loBound), lub(arg1.hiBound, arg2.hiBound, canConstrain))

            lubArg :: lubArgs(args1Rest, args2Rest, tparamsRest, canConstrain)
        case nil: Nil

    open def glbArgs(args1: List[Type], args2: List[Type], tparams: List[TypeParamInfo]): List[Type] =
        """ Try to produce joint arguments for a glb `A[T_1, ..., T_n] & A[T_1', ..., T_n']` using
            the following strategies:

              - if arguments are the same, that argument.
              - if corresponding parameter variance is co/contra-variant, the glb/lub.
              - if at least one of the arguments if a TypeBounds, the union of
                the bounds.
              - if homogenizeArgs is set, and arguments can be unified by instantiating
                type parameters, the unified argument.
              - otherwise NoType

            The unification rule is contentious because it cuts the constraint set.
            Therefore it is subject to Config option `alignArgsInAnd`.
        """
        match tparams:
        case tparam :: tparamsRest:
            val arg1 :: args1Rest = (args1: @unchecked)
            val arg2 :: args2Rest = (args2: @unchecked)
            common = singletonInterval(arg1, arg2)
            v = tparam.paramVarianceSign

            glbArg =
                if (common.exists): common
                else if (v > 0): glb(arg1.hiBound, arg2.hiBound)
                else if (v < 0): lub(arg1.loBound, arg2.loBound)
                else if (isBounds(arg1) or isBounds(arg2)):
                    TypeBounds(lub(arg1.loBound, arg2.loBound), glb(arg1.hiBound, arg2.hiBound))
                else if (homogenizeArgs and not frozenConstraint and isSameType(arg1, arg2)): arg1
                else: NoType

            glbArg :: glbArgs(args1Rest, args2Rest, tparamsRest)
        case nil: Nil

    private def recombine(tp1: Type, tp2: Type, rebuild: (Type, Type) => Type): Type =
        if not tp1.exists: tp2
        else if not tp2.exists: tp1
        else: rebuild(tp1, tp2)

    private def recombine(tp1: Type, tp2: Type, tp: AndOrType): Type =
        recombine(tp1, tp2, tp.derivedAndOrType)

    private def dropIfSuper(tp: Type, sub: Type): Type =
        """ If some (&-operand of) `tp` is a supertype of `sub` replace it with `NoType`."""
        # We need to be careful to check branches of AndTypes and OrTypes in correct order,
        # see discussion in issue #20516.
        match tp:
        case AndType(tp1, tp2) as tp: recombine(dropIfSuper(tp1, sub), dropIfSuper(tp2, sub), tp)
        case (tp: TypeVar) if tp.isInstantiated: dropIfSuper(tp.instanceOpt, sub)
        case _: if isSubTypeWhenFrozen(sub, tp): NoType else: tp
    end dropIfSuper

    private def dropIfSub(tp: Type, sup: Type, canConstrain: Boolean): Type =
        """ If some (|-operand of) `tp` is a subtype of `sup` replace it with `NoType`."""
        # We need to be careful to check branches of AndTypes and OrTypes in correct order,
        # see discussion in issue #20516.
        match tp:
        case OrType(tp1, tp2) as tp:
            recombine(dropIfSub(tp1, sup, canConstrain), dropIfSub(tp2, sup, canConstrain), tp)
        case (tp: TypeVar) if tp.isInstantiated: dropIfSub(tp.instanceOpt, sup, canConstrain)
        case _: if isSubType(tp, sup, whenFrozen = not canConstrain): NoType else: tp
    end dropIfSub

    private def dropExpr(tp: Type): Type =
        """ There's a window of vulnerability between ElimByName and Erasure where some
            ExprTypes `=> T` that appear as parameters of function types are not yet converted
            to by-name functions `() ?=> T`. These would cause an assertion violation when
            used as operands of glb or lub. We fix this on the fly here. As explained in
            ElimByName, we can't fix it beforehand by mapping all occurrences of `=> T` to
            `() ?=> T` since that could lead to cycles.
        """
        match tp:
        case ExprType(rt) if (Phases.elimByNamePhase <= ctx.phase) and not ctx.erasedTypes:
            defn.ByNameFunction(rt)
        case _: tp

    private def andTypeGen(tp1: Type, tp2: Type, op: (Type, Type) => Type, original: (Type, Type) => Type = _ & _, isErased: Boolean = ctx.erasedTypes): Type =
        trace(s"andTypeGen({tp1.show}, {tp2.show})", subtyping, show = True):
            t1 = distributeAnd(tp1, tp2)
            if (t1.exists): t1
            else:
                t2 = distributeAnd(tp2, tp1)
                if (t2.exists): t2
                else if (isErased): erasedGlb(tp1, tp2)
                else: liftIfHK(tp1, tp2, op, original, _ | _)
                # The ` | ` on variances is needed since variances are associated with bounds
                # not lambdas. Example:
                #
                #    trait A { def F[-X] }
                #    trait B { def F[+X] }
                #    object O extends A, B { ... }
                #
                # Here, `F` is treated as bivariant in `O`. That is, only bivariant implementation
                # of `F` are allowed. See neg/hk-variance2s.scala test.

    def andType(tp1: Type, tp2: Type, isErased: Boolean = ctx.erasedTypes): Type =
        """ Form a normalized conjunction of two types.
            Note: For certain types, `&` is distributed inside the type. This holds for
            all types which are not value types (e.g. TypeBounds, ClassInfo,
            ExprType, LambdaType). Also, when forming an `&`,
            instantiated TypeVars are dereferenced and annotations are stripped.
            Finally, refined types with the same refined name are
            opportunistically merged.
        """
        andTypeGen(tp1, tp2, AndType.balanced(_, _), isErased = isErased)

    private def trySimplify(tp: AndType): Type =
        """ Try to simplify AndType, or return the type itself if no simplifiying opportunities exist."""
        andTypeGen(tp.tp1, tp.tp2, (_, _) => tp)

    def orType(tp1: Type, tp2: Type, isSoft: Boolean = True, isErased: Boolean = ctx.erasedTypes): Type =
        """ Form a normalized conjunction of two types.
            Note: For certain types, `|` is distributed inside the type. This holds for
            all types which are not value types (e.g. TypeBounds, ClassInfo,
            ExprType, LambdaType). Also, when forming an `|`,
            instantiated TypeVars are dereferenced and annotations are stripped.

            @param isSoft   If the result is a union, this determines whether it's a soft union.
            @param isErased Apply erasure semantics. If erased is true, instead of creating
                            an OrType, the lub will be computed using TypeCreator#erasedLub.
        """
        t1 = distributeOr(tp1, tp2, isSoft)
        if (t1.exists): t1
        else:
            t2 = distributeOr(tp2, tp1, isSoft)
            if (t2.exists): t2
            else if (isErased): erasedLub(tp1, tp2)
            else: liftIfHK(tp1, tp2, OrType.balanced(_, _, soft = isSoft), _ | _, _ & _)

    open def liftIfHK(tp1: Type, tp2: Type, op: (Type, Type) => Type, original: (Type, Type) => Type, combineVariance: (Variance, Variance) => Variance) =
        """ `op(tp1, tp2)` unless `tp1` and `tp2` are type-constructors.
            In the latter case, combine `tp1` and `tp2` under a type lambda like this:

              [X1, ..., Xn] -> op(tp1[X1, ..., Xn], tp2[X1, ..., Xn])
        """
        tparams1 = tp1.typeParams
        tparams2 = tp2.typeParams
        def applied(tp: Type) = tp.appliedTo(tp.typeParams.map(_.paramInfoAsSeenFrom(tp)))
        if (tparams1.isEmpty): if (tparams2.isEmpty): op(tp1, tp2) else: original(tp1, applied(tp2))
        else if (tparams2.isEmpty): original(applied(tp1), tp2)
        else if (tparams1.hasSameLengthAs(tparams2)):
            HKTypeLambda(paramNames = HKTypeLambda.syntheticParamNames(tparams1.length), variances = if tp1.isDeclaredVarianceLambda and tp2.isDeclaredVarianceLambda: tparams1.lazyZip(tparams2).map((p1, p2) => combineVariance(p1.paramVariance, p2.paramVariance)) else: Nil)(
                paramInfosExp = tl =>
                    tparams1.lazyZip(tparams2).map: (tparam1, tparam2) =>
                        tl.integrate(tparams1, tparam1.paramInfoAsSeenFrom(tp1)).bounds & tl.integrate(tparams2, tparam2.paramInfoAsSeenFrom(tp2)).bounds
                , resultTypeExp = tl => original(tp1.appliedTo(tl.paramRefs), tp2.appliedTo(tl.paramRefs))
            )
        else: original(applied(tp1), applied(tp2))

    private def distributeAnd(tp1: Type, tp2: Type): Type =
        """ Try to distribute `&` inside type, detect and handle conflicts
            @pre !(tp1 <: tp2) && !(tp2 <:< tp1) -- these cases were handled before
        """
        match tp1:
        case AppliedType(tycon1, args1) as tp1 if sourceVersion.enablesDistributeAnd:
            match tp2:
            case AppliedType(tycon2, args2) if tycon1.typeSymbol == tycon2.typeSymbol and tycon1 =:= tycon2:
                jointArgs = glbArgs(args1, args2, tycon1.typeParams)
                if (jointArgs.forall(_.exists)): (tycon1 & tycon2).appliedTo(jointArgs) else: NoType
            case _: NoType
        case (tp1: RefinedType):
            # opportunistically merge same-named refinements
            # this does not change anything semantically (i.e. merging or not merging
            # gives =:= types), but it keeps the type smaller.
            match tp2:
            case (tp2: RefinedType) if tp1.refinedName == tp2.refinedName:
                jointInfo = Denotations.infoMeet(tp1.refinedInfo, tp2.refinedInfo, safeIntersection = False)
                if jointInfo.exists: tp1.derivedRefinedType(tp1.parent & tp2.parent, tp1.refinedName, jointInfo)
                else: NoType
            case _: NoType
        case (tp1: RecType): tp1.rebind(distributeAnd(tp1.parent, tp2))
        case ExprType(rt1):
            match tp2:
            case ExprType(rt2): ExprType(rt1 & rt2)
            case _: NoType
        case (tp1: TypeVar) if tp1.isInstantiated: tp1.underlying & tp2
        case CapturingType(parent1, refs1):
            jointRefs = refs1 ** tp2.captureSet
            if jointRefs.isAlwaysEmpty: parent1 & tp2
            else if tp1.isBoxCompatibleWith(tp2): tp1.derivedCapturingType(parent1 & tp2, jointRefs)
            else: NoType
        case (tp1: AnnotatedType) if not tp1.isRefining: tp1.underlying & tp2
        case _: NoType

    private def distributeOr(tp1: Type, tp2: Type, isSoft: Boolean = True): Type =
        """ Try to distribute `|` inside type, detect and handle conflicts
            Note that a disjunction cannot be pushed into a refined or applied type. Example:

               List[T] | List[U] is not the same as List[T | U].

            The rhs is a proper supertype of the lhs.
        """
        match tp1:
        case ExprType(rt1):
            match tp2:
            case ExprType(rt2): ExprType(lub(rt1, rt2, isSoft = isSoft))
            case _: NoType
        case (tp1: TypeVar) if tp1.isInstantiated: lub(tp1.underlying, tp2, isSoft = isSoft)
        case CapturingType(parent1, refs1):
            if tp1.isBoxCompatibleWith(tp2): tp1.derivedCapturingType(lub(parent1, tp2, isSoft = isSoft), refs1)
            else: #[ TODO: Analyze cases where they are not box compatible ]# NoType
        case (tp1: AnnotatedType) if not tp1.isRefining: lub(tp1.underlying, tp2, isSoft = isSoft)
        case _: NoType

    private def isAsGood(tp1: Type, tp2: Type): Boolean =
        """ A comparison function to pick a winner in case of a merge conflict"""
        match tp1:
        case (tp1: ClassInfo):
            match tp2:
            case (tp2: ClassInfo):
                isSubTypeWhenFrozen(tp1.prefix, tp2.prefix) or tp1.cls.owner.derivesFrom(tp2.cls.owner)
            case _: False
        case (tp1: PolyType):
            match tp2:
            case (tp2: PolyType):
                tp1.typeParams.length == tp2.typeParams.length
                and isAsGood(tp1.resultType, tp2.resultType.subst(tp2, tp1))
            case _: False
        case (tp1: MethodType):
            match tp2:
            case (tp2: MethodType):
                def asGoodParams(formals1: List[Type], formals2: List[Type]) =
                    (formals2 `corresponds` formals1)(isSubTypeWhenFrozen)

                asGoodParams(tp1.paramInfos, tp2.paramInfos)
                and (not asGoodParams(tp2.paramInfos, tp1.paramInfos) or isAsGood(tp1.resultType, tp2.resultType))
            case _: False
        case _: False

    # ----------- Capture checking -----------------------------------------------

    #[protected]# open def makeVarState() =
        if frozenConstraint: CaptureSet.VarState.Closed() else: CaptureSet.VarState()

    #[protected]# open def subCaptures(refs1: CaptureSet, refs2: CaptureSet, vs: CaptureSet.VarState = makeVarState())(using Context): Boolean =
        printOnAssertionError(i"fail while subCaptures {refs1} <:< {refs2}")(refs1.subCaptures(refs2, vs))

    #[protected]# open def compareCaptures(tp1: Type, refs1: CaptureSet, tp2: Type): Boolean =
        """ - Compare capture sets using subCaptures. If the lower type derives from Stateful and the
              upper type does not, make the lower set read-only.
            - Test whether the boxing status of tp1 and tp2 the same, or alternatively,
              whether the capture set `refs1` of `tp1` is subcapture of the empty set?
              In the latter case, boxing status does not matter.
        """
        refs1Adapted =
            if tp1.derivesFromStateful and not tp2.derivesFromStateful: refs1.readOnly else: refs1

        subc = subCaptures(refs1Adapted, tp2.captureSet)
        if not subc:
            match errorNotes:
            case (level, CaptureSet.MutAdaptFailure(cs, NoType, NoType)) :: rest:
                errorNotes := (level, CaptureSet.MutAdaptFailure(cs, tp1, tp2)) :: rest
            case _: ()
        subc and (tp1.isBoxCompatibleWith(tp2) or healBoxDifference(tp1, tp2))

    private def healBoxDifference(tp1: Type, tp2: Type)(using Context): Boolean =
        """ Try to heal a box difference of `tp1` with another unboxed type `tp2` by forcing
            all boxed capture capture sets in `tp1` to be empty.
        """
        match tp1.dealias:
        case CapturingType(parent, refs) as tp1:
            local:
                not tp1.isBoxed or tp2.isBoxed or refs.subCaptures(CaptureSet.EmptyOfBoxed(tp1, tp2), makeVarState()) or:
                    capt.println(i"box mismatch for {tp1} <:< {tp2}, {tp1.hasBoxedCapset}")
                    False
            and healBoxDifference(parent, tp2)
        case _: True

    #[protected]# open def logUndoAction(action: () => Unit) = undoLog += action

    # ----------- Diagnostics --------------------------------------------------

    open def traceIndented[T](str: String)(op: => T): T = op
    """ A hook for showing subtype traces. Overridden in ExplainingTypeComparer"""

    private def traceInfo(tp1: Type, tp2: Type) =
        s"{tp1.show} <:< {tp2.show}" + (if (ctx.settings.verbose.value or Config.verboseExplainSubtype): s" {tp1.getClass}, {tp2.getClass}" + (if (frozenConstraint): " frozen" else: "") + (if (ctx.mode `is` Mode.TypevarsMissContext): " tvars-miss-ctx" else: "") else: "")

    open def showGoal(tp1: Type, tp2: Type)(using Context): Unit =
        """ Show subtype goal that led to an assertion failure"""
        try:
            report.echo(i"assertion failure for {show(tp1)} <:< {show(tp2)}, frozen = {frozenConstraint}")

            def explainPoly(tp: Type) =
                match tp:
                case (tp: TypeParamRef): report.echo(s"TypeParamRef {tp.show} found in {tp.binder.show}")
                case (tp: TypeRef) if tp.symbol.exists:
                    report.echo(s"typeref {tp.show} found in {tp.symbol.owner.show}")
                case (tp: TypeVar): report.echo(s"typevar {tp.show}, origin = {tp.origin}")
                case _: report.echo(s"{tp.show} is a {tp.getClass}")

            if (Config.verboseExplainSubtype):
                explainPoly(tp1)
                explainPoly(tp2)
        except Exception as ex: report.echo(s"assertion failure [[cannot display since {ex} was thrown]]")

    open def recordStatistics(result: Boolean, prevSuccessCount: Int): Unit =
        """ Record statistics about the total number of subtype checks
            and the number of "successful" subtype checks, i.e. checks
            that form part of a subtype derivation tree that's ultimately successful.
        """
        # Stats.record(s"isSubType ${tp1.show} <:< ${tp2.show}")
        totalCount += 1
        if (result): successCount += 1 else: successCount := prevSuccessCount
        if (recCount == 0):
            Stats.record("successful subType", successCount)
            Stats.record("total subType", totalCount)
            successCount := 0
            totalCount := 0

    private def typeparamCorrespondsToField(tycon: Type, tparam: TypeParamInfo): Boolean =
        """ Does `tycon` have a field with type `tparam`? Special cased for `scala.*:`
            as that type is artificially added to tuples.
        """
        productSelectorTypes(tycon, NoSourcePosition).exists:
            case (tp: TypeRef): tp.designator.eq(tparam)  # Bingo!
            case _: False
        or tycon.derivesFrom(defn.PairClass)

    open def provablyDisjoint(tp1: Type, tp2: Type)(using Context): Boolean =
        """ Are `tp1` and `tp2` provablyDisjoint types, i.e., is `tp1 ⋔ tp2` true?

            Proofs rely on the following properties of Scala types:

            1. Single inheritance of classes
            2. Final classes cannot be extended
            3. ConstantTypes with distinct values are non-intersecting
            4. TermRefs with distinct values are non-intersecting
            5. There is no value of type Nothing

            Note on soundness: the correctness of match types relies on the
            property that in all possible contexts, the same match type expression
            is either stuck or reduces to the same case.

            This method must adhere to the specification of disjointness in SIP-56:
            https://docs.scala-lang.org/sips/match-types-spec.html#disjointness

            The pattern matcher reachability test uses it for its own purposes, so we
            generalize it to *also* handle type variables and their GADT bounds.
            This is fine because match type reduction always operates under frozen
            GADT constraints.

            Other than that generalization, `provablyDisjoint` must not depart from
            the specified "provably disjoint" relation. In particular, it is not
            allowed to reply `false` instead of "I don't know". It must say `true`
            iff the spec says `true` and must say `false` iff the spec says `false`.
        """
        provablyDisjoint(tp1, tp2, None)

    private def provablyDisjoint(tp1: Type, tp2: Type, pending: mutable.Set[(Type, Type)] | Null)(using Context): Boolean =
        trace(i"provable disjoint {tp1}, {tp2}", matchTypes):
            # println(s"provablyDisjoint(${tp1.show}, ${tp2.show})")

            # Computes ⌈tp⌉ (see the spec), generalized to handle GADT bounds
            @scala.annotation.tailrec def disjointnessBoundary(tp: Type): Type =
                match tp:
                case (tp: TypeRef):
                    match tp.symbol:
                    case (cls: ClassSymbol):
                        if cls == defn.SingletonClass: defn.AnyType
                        else if cls.typeParams.nonEmpty: tp.etaExpand
                        else: tp
                    case sym:
                        if not ctx.erasedTypes and sym == defn.FromJavaObjectSymbol: defn.AnyType
                        else:
                            optGadtBounds = gadtBounds(sym)
                            if optGadtBounds != None: disjointnessBoundary(optGadtBounds.hi)
                            else: disjointnessBoundary(tp.superTypeNormalized)
                case AppliedType(tycon: TypeRef, targs) as tp if tycon.symbol.isClass:
                    #[ The theory says we should just return `tp` here. However, due to how
                     * baseType works (called from `isBaseTypeWithDisjointArguments`),
                     * it can create infinitely growing towers of `AnnotatedType`s. This
                     * defeats the infinite recursion detection with the `pending` set.
                     * Therefore, we eagerly remove all non-refining annotations. We are
                     * allowed to do that because they don't affect subtyping (so cannot
                     * create an ill-kinded `AppliedType`) and would anyway be stripped
                     * later on by the recursive calls to `provablyDisjoint`, though
                     * `disjointnessBoundary`).
                     * See tests/pos/provably-disjoint-infinite-recursion-1.scala for an example.
                    ]#
                    tp.derivedAppliedType(
                        tycon,
                        targs.mapConserve(_.stripAnnots(keep = _.symbol.derivesFrom(defn.RefiningAnnotationClass)))
                    )
                case (tp: TermRef):
                    isEnumValue = tp.termSymbol.isAllOf(EnumCase, butNot = JavaDefined)
                    if isEnumValue: tp
                    else:
                        optGadtBounds = gadtBounds(tp.symbol)
                        if optGadtBounds != None: disjointnessBoundary(optGadtBounds.hi)
                        else: disjointnessBoundary(tp.superTypeNormalized)
                case (tp: AndOrType): tp
                case (tp: ConstantType): tp
                case (tp: AppliedType) if tp.tryCompiletimeConstantFold.exists: tp.tryCompiletimeConstantFold
                case (tp: HKTypeLambda): tp
                case (tp: ParamRef):
                    st = tp.superTypeNormalized
                    if st.exists: disjointnessBoundary(st)
                    else:
                        # workaround for when ParamRef#underlying returns NoType
                        defn.AnyType
                case (tp: TypeProxy): disjointnessBoundary(tp.superTypeNormalized)
                case (tp: WildcardType): disjointnessBoundary(tp.effectiveBounds.hi)
                case (tp: ErrorType): defn.AnyType
                case (tp: {NoType}): defn.AnyType
            end disjointnessBoundary

            match (disjointnessBoundary(tp1), disjointnessBoundary(tp2)):
            # Infinite recursion detection
            case pair if pending != None and pending.contains(pair): False
            #[ Nothing is not a class type in the spec but dotc represents it as if it were one.
             * Get it out of the way early to avoid mistakes (see for example #20897).
             * Nothing ⋔ T and T ⋔ Nothing for all T.
            ]#
            case (tp1, tp2) if tp1.isExactlyNothing or tp2.isExactlyNothing: True
            # Cases where there is an intersection or union on the right
            case (tp1, tp2: OrType):
                provablyDisjoint(tp1, tp2.tp1, pending) and provablyDisjoint(tp1, tp2.tp2, pending)
            case (tp1, tp2: AndType):
                provablyDisjoint(tp1, tp2.tp1, pending) or provablyDisjoint(tp1, tp2.tp2, pending)
            # Cases where there is an intersection or union on the left but not on the right
            case (tp1: OrType, tp2):
                provablyDisjoint(tp1.tp1, tp2, pending) and provablyDisjoint(tp1.tp2, tp2, pending)
            case (tp1: AndType, tp2):
                provablyDisjoint(tp1.tp1, tp2, pending) or provablyDisjoint(tp1.tp2, tp2, pending)
            #[ Handle AnyKind now for the same reason as Nothing above: it is not a real class type.
             * Other than the rules with Nothing, unions and intersections, there is structurally
             * no rule such that AnyKind ⋔ T or T ⋔ AnyKind for any T.
            ]#
            case (tp1, tp2) if tp1.isDirectRef(AnyKindClass) or tp2.isDirectRef(AnyKindClass): False
            # Cases involving type lambdas
            case (tp1: HKTypeLambda, tp2: HKTypeLambda):
                tp1.paramNames.sizeCompare(tp2.paramNames) != 0
                or provablyDisjoint(tp1.resultType, tp2.resultType, pending)
            case (tp1: HKTypeLambda, tp2): True
            case (tp1, tp2: HKTypeLambda): True
            #[ Cases where both are unique values (enum cases or constant types)
             *
             * When both are TermRef's, we look at the symbols. We do not try to
             * prove disjointness based on the prefixes.
             *
             * Otherwise, we know everything there is to know about them our two types.
             * Therefore, a direct subtype test is enough to decide disjointness.
            ]#
            case (tp1: TermRef, tp2: TermRef): tp1.symbol != tp2.symbol
            case (tp1: ConstantType, tp2: ConstantType): tp1.value != tp2.value
            case (tp1: SingletonType, tp2: SingletonType): True  # a TermRef and a ConstantType, in either direction
            #[ Cases where one is a unique value and the other a possibly-parameterized
             * class type. Again, we do not look at prefixes, so we test whether the
             * unique value derives from the class.
            ]#
            case (tp1: SingletonType, tp2): not tp1.derivesFrom(tp2.classSymbol, defaultIfUnknown = True)
            case (tp1, tp2: SingletonType): not tp2.derivesFrom(tp1.classSymbol, defaultIfUnknown = True)
            #[ Now both sides are possibly-parameterized class types `p.C[Ts]` and `q.D[Us]`.
             *
             * First, we try to show that C and D are entirely disjoint, independently
             * of the type arguments, based on their `final` status and `class` status.
             *
             * Otherwise, we look at all the common baseClasses of tp1 and tp2, and
             * try to find one common base class `E` such that `baseType(tp1, E)` and
             * `baseType(tp2, E)` can be proven disjoint based on the type arguments.
             *
             * Regardless, we do not look at prefixes.
            ]#
            case (tp1, tp2) as tpPair:
                cls1 = tp1.classSymbol.asClass
                cls2 = tp2.classSymbol.asClass

                def isBaseTypeWithDisjointArguments(baseClass: ClassSymbol, pending: mutable.Set[(Type, Type)]): Boolean =
                    if baseClass.typeParams.isEmpty:
                        # A common mono base class can never be disjoint thanks to type params
                        False
                    else:
                        match (tp1.baseType(baseClass), tp2.baseType(baseClass)):
                        case (AppliedType(tycon1, args1), AppliedType(tycon2, args2)):
                            provablyDisjointTypeArgs(baseClass, args1, args2, pending)
                        case _: False
                end isBaseTypeWithDisjointArguments

                def typeArgsMatch(tp: Type, cls: ClassSymbol): Boolean =
                    typeArgs =
                        match tp:
                        case (tp: TypeRef): Nil
                        case AppliedType(_, args): args

                    cls.typeParams.sizeCompare(typeArgs) == 0

                def existsCommonBaseTypeWithDisjointArguments: Boolean =
                    ctx.handleRecursive("check if there is a common base type with disjoint arguments of", () => i"{tp1} {tp2}"):
                        if not typeArgsMatch(tp1, cls1) or not typeArgsMatch(tp2, cls2):
                            #[ We have an unapplied polymorphic class type or otherwise not star-kinded one.
                             * This does not happen with match types, but happens when coming from the Space engine.
                             * In that case, we cannot prove disjointness based on type arguments.
                            ]#
                            False
                        else:
                            #[ We search among the common base classes of `cls1` and `cls2`.
                             * We exclude any base class that is an ancestor of one of the other base classes:
                             * they are useless, since anything discovered at their level would also be discovered at
                             * the level of the descendant common base class.
                            ]#
                            innerPending = if pending != None: pending else: mutable.Set.empty[(Type, Type)]
                            innerPending += tpPair
                            cls2BaseClassSet = SymDenotations.BaseClassSet(cls2.classDenot.baseClasses)
                            commonBaseClasses = cls1.classDenot.baseClasses.filter(cls2BaseClassSet.contains(_))

                            def isAncestorOfOtherBaseClass(cls: ClassSymbol): Boolean =
                                commonBaseClasses.exists(other => (other `ne` cls) and other.mayDeriveFrom(cls))

                            result =
                                commonBaseClasses.exists: baseClass =>
                                    not isAncestorOfOtherBaseClass(baseClass)
                                    and isBaseTypeWithDisjointArguments(baseClass, innerPending)

                            innerPending -= tpPair
                            result
                end existsCommonBaseTypeWithDisjointArguments

                provablyDisjointClasses(cls1, cls2) or existsCommonBaseTypeWithDisjointArguments

    private def provablyDisjointClasses(cls1: Symbol, cls2: Symbol)(using Context): Boolean =
        """ Are `cls1` and `cls1` provablyDisjoint classes, i.e., is `cls1 ⋔ cls2` true?

            Note that "class" where includes traits, module classes, and (in the recursive case)
            enum value term symbols.
        """
        def isDecomposable(cls: Symbol): Boolean = cls.`is`(Sealed) and not cls.hasAnonymousChild

        def decompose(cls: Symbol): List[Symbol] =
            cls.children.map: child =>
                if child.isTerm:
                    # Enum vals with mixins, such as in i21860 or i22266,
                    # don't have a single class symbol.
                    # So instead of decomposing to NoSymbol
                    # (which leads to erroneously considering an enum type
                    # as disjoint from one of the mixin, eg. i21860.scala),
                    # or instead of decomposing to all the class symbols of
                    # the enum value (which leads to other mixins being decomposed,
                    # and infinite recursion, eg. i22266),
                    # we decompose to the enum value term symbol, and handle
                    # that within the rest of provablyDisjointClasses.
                    child.info.classSymbol.orElse(child)
                else: child
            .filter(child => child.exists and child != cls)

        def eitherDerivesFromOther(cls1: Symbol, cls2: Symbol): Boolean =
            cls1.mayDeriveFrom(cls2) or cls2.mayDeriveFrom(cls1)

        def smallestNonTraitBase(cls: Symbol): Symbol =
            classes = if cls.isClass: cls.asClass.baseClasses else: cls.info.classSymbols
            classes.find(not _.`is`(Trait)).get

        if (eitherDerivesFromOther(cls1, cls2)): False
        else if (cls1.`is`(Final) or cls2.`is`(Final)):
            # One of these types is final and they are not mutually
            # subtype, so they must be unrelated.
            True
        else if (not eitherDerivesFromOther(smallestNonTraitBase(cls1), smallestNonTraitBase(cls2))):
            # The traits extend a pair of non-trait classes that are not mutually subtypes,
            # so they must be unrelated by single inheritance of classes.
            True
        else if (isDecomposable(cls1)):
            # At this point, !cls1.derivesFrom(cls2): we know that direct
            # instantiations of `cls1` (terms of the form `new cls1`) are not
            # of type `tp2`. Therefore, we can safely decompose `cls1` using
            # `.children`, even if `cls1` is non abstract.
            decompose(cls1).forall(x => provablyDisjointClasses(x, cls2))
        else if (isDecomposable(cls2)): decompose(cls2).forall(x => provablyDisjointClasses(cls1, x))
        else: False
    end provablyDisjointClasses

    private def provablyDisjointTypeArgs(cls: ClassSymbol, args1: List[Type], args2: List[Type], pending: mutable.Set[(Type, Type)])(using Context): Boolean =
        # sjrd: I will not be surprised when this causes further issues in the future.
        # This is a compromise to be able to fix #21295 without breaking the world.
        def cannotBeNothing(tp: Type): Boolean =
            match tp:
            case (tp: TypeParamRef): cannotBeNothing(tp.paramInfo)
            case (tp: TypeRef) if tp.symbol.`is`(TypeParam): cannotBeNothing(tp.info.bounds)
            case _: not (tp.loBound.stripTypeVar <:< defn.NothingType)

        # It is possible to conclude that two types applied are disjoint by
        # looking at covariant type parameters if the said type parameters
        # are disjoint and correspond to fields.
        # (Type parameter disjointness is not enough by itself as it could
        # lead to incorrect conclusions for phantom type parameters).
        def covariantDisjoint(tp1: Type, tp2: Type, tparam: TypeParamInfo): Boolean =
            provablyDisjoint(tp1, tp2, pending) and typeparamCorrespondsToField(cls.appliedRef, tparam)

        # In the invariant case, we have more ways to prove disjointness:
        # - either the type param corresponds to a field, like in the covariant case, or
        # - one of the two actual args can never be `Nothing`.
        # The latter condition, as tested by `cannotBeNothing`, is ad hoc and was
        # not carefully evaluated to be sound. We have it because we had to
        # reintroduce the former condition to fix #21295, and alone, that broke a
        # lot of existing test cases.
        # Having either one of the two conditions be true is better than not requiring
        # any, which was the status quo before #21295.
        def invariantDisjoint(tp1: Type, tp2: Type, tparam: TypeParamInfo): Boolean =
            provablyDisjoint(tp1, tp2, pending)
            and (typeparamCorrespondsToField(cls.appliedRef, tparam) or (cannotBeNothing(tp1) or cannotBeNothing(tp2)))

        ctx.handleRecursive("are args provably disjoint for", cls):
            args1.lazyZip(args2).lazyZip(cls.typeParams).exists: (arg1, arg2, tparam) =>
                v = tparam.paramVarianceSign
                if (v > 0): covariantDisjoint(arg1, arg2, tparam)
                else if (v < 0):
                    # Contravariant case: a value where this type parameter is
                    # instantiated to `Any` belongs to both types.
                    False
                else: invariantDisjoint(arg1, arg2, tparam)
    end provablyDisjointTypeArgs

    #[protected]# open def explainingTypeComparer(short: Boolean) =
        ExplainingTypeComparer(comparerContext, short)

    #[protected]# open def matchReducer = MatchReducer(comparerContext)

    private def inSubComparer[T, Cmp <: TypeComparer](comparer: Cmp)(op: Cmp => T): T =
        saved = myInstance
        myInstance := comparer
        try: op(comparer)
        finally: myInstance := saved

    open def explained[T](op: ExplainingTypeComparer => T, header: String = "Subtype trace:", short: Boolean)(using Context): String =
        """ The trace of comparison operations when performing `op`"""
        explaining(cmp =>
            op(cmp)
            cmp.lastTrace(header)
        , short)

    open def explaining[T](op: ExplainingTypeComparer => T, short: Boolean)(using Context): T =
        inSubComparer(explainingTypeComparer(short))(op)

    open def reduceMatchWith[T](op: MatchReducer => T)(using Context): T =
        inSubComparer(matchReducer)(op)

    open def addErrorNote(note: Note)(using Context): Unit =
        """ Add given note, provided there is not yet an error note that covers `note`
            If the new note is added, any existing note covered by it is removed first.
        """
        if not errorNotes.exists(_._2.covers(note)):
            errorNotes := (recCount, note) :: errorNotes.filterConserve(n => not note.covers(n._2))
            assert(maxErrorLevel <= recCount)
            maxErrorLevel := recCount

    private[TypeComparer] inline def isolated[T](inline op: Boolean, inline mapResult: Boolean => T)(using Context): T =
        savedNotes = errorNotes
        savedLevel = maxErrorLevel
        errorNotes := Nil
        maxErrorLevel := -1
        try: mapResult(op)
        finally:
            errorNotes := savedNotes
            maxErrorLevel := savedLevel

    open def compareResult(op: => Boolean)(using Context): CompareResult =
        """ Run `op` on current type comparer, maping its Boolean result to
            a CompareResult with possible outcomes OK and Fail(...)`. In case
            of failure pass the accumulated errorNotes of this type comparer to
            in the Fail value.
        """
        isolated(op, res => if res: CompareResult.OK else: CompareResult.Fail(errorNotes.map(_._2)))

object TypeComparer:
    from .util import Property

    val ComparingJavaMethods = new Property.Key[Unit]
    """ A property key to indicate we're comparing Java-defined methods.
        When it is set, arrays are treated as covariant for override checking.
    """

    enum CompareResult:
        """ A richer compare result, returned by `testSubType` and `test`."""
        case OK, OKwithGADTUsed, OKwithOpaquesUsed
        case Fail(errorNotes: List[Note])

    private class AnyConstantType extends UncachedGroundType, ValueType:
        """ Class for unification variables used in `natValue`."""
        var tpe: Type := NoType

    private[core] def show(res: Any)(using Context): String =
        if ctx.settings.YexplainLowlevel.value: String.valueOf(res).nn
        else:
            match res:
            case ClassInfo(_, cls, _, _, _): cls.showLocated
            case (bounds: TypeBounds): i"type bounds [{bounds}]"
            case (res: printing.Showable): res.show
            case _: String.valueOf(res).nn

    object ApproxState:
        """ The approximation state indicates how the pair of types currently compared
            relates to the types compared originally.
             - `None`    : They are still the same types
             - `LoApprox`: The left type is approximated (i.e widened)"
             - `HiApprox`: The right type is approximated (i.e narrowed)"
        """
        opaque type Repr = Int
        val `None`: Repr = 0
        private val LoApprox = 1
        private val HiApprox = 2

        val Fresh: Repr = 4
        """ A special approximation state to indicate that this is the first time we
            compare (approximations of) this pair of types. It's converted to `None`
            in `isSubType`, but also leads to `leftRoot` being set there.
        """

        object Repr:
            extension (approx: Repr):
                def low: Boolean = (approx & LoApprox) != 0
                def high: Boolean = (approx & HiApprox) != 0
                def addLow: Repr = approx | LoApprox
                def addHigh: Repr = approx | HiApprox

                def show: String =
                    lo = if low: " (left is approximated)" else: ""
                    hi = if high: " (right is approximated)" else: ""
                    lo + hi
    end ApproxState

    type ApproxState = ApproxState.Repr

    private object CoveredStatus:
        """ Result of `isCovered` check."""
        type Repr = Int
        val Uncovered: Repr = 1  # The type is not covered
        val CoveredWithOr: Repr = 2  # The type is covered and contains OrTypes
        val Covered: Repr = 3  # The type is covered and free from OrTypes
    end CoveredStatus

    type CoveredStatus = CoveredStatus.Repr

    def topLevelSubType(tp1: Type, tp2: Type)(using Context): Boolean =
        comparing(_.topLevelSubType(tp1, tp2))

    def necessarySubType(tp1: Type, tp2: Type)(using Context): Boolean =
        comparing(_.necessarySubType(tp1, tp2))

    def isSubType(tp1: Type, tp2: Type)(using Context): Boolean = comparing(_.isSubType(tp1, tp2))
    def isSameType(tp1: Type, tp2: Type)(using Context): Boolean = comparing(_.isSameType(tp1, tp2))

    def isSubTypeWhenFrozen(tp1: Type, tp2: Type)(using Context): Boolean =
        comparing(_.isSubTypeWhenFrozen(tp1, tp2))

    def testSubType(tp1: Type, tp2: Type)(using Context): CompareResult =
        comparing(_.testSubType(tp1, tp2))

    def isSameTypeWhenFrozen(tp1: Type, tp2: Type)(using Context): Boolean =
        comparing(_.isSameTypeWhenFrozen(tp1, tp2))

    def isSameRef(tp1: Type, tp2: Type)(using Context): Boolean = comparing(_.isSameRef(tp1, tp2))

    def matchesType(tp1: Type, tp2: Type, relaxed: Boolean)(using Context): Boolean =
        comparing(_.matchesType(tp1, tp2, relaxed))

    def hasMatchingMember(name: Name, tp1: Type, tp2: RefinedType)(using Context): Boolean =
        comparing(_.hasMatchingMember(name, tp1, tp2))

    def matchingMethodParams(tp1: MethodType, tp2: MethodType)(using Context): Boolean =
        comparing(_.matchingMethodParams(tp1, tp2))

    def lub(tp1: Type, tp2: Type, canConstrain: Boolean = False, isSoft: Boolean = True)(using Context): Type =
        comparing(_.lub(tp1, tp2, canConstrain = canConstrain, isSoft = isSoft))

    def lub(tps: List[Type])(using Context): Type =
        """ The least upper bound of a list of types"""
        tps.foldLeft(defn.NothingType: Type)(lub(_, _))

    def lubArgs(args1: List[Type], args2: List[Type], tparams: List[TypeParamInfo], canConstrain: Boolean = False)(using Context): List[Type] =
        comparing(_.lubArgs(args1, args2, tparams, canConstrain))

    def glb(tp1: Type, tp2: Type)(using Context): Type = comparing(_.glb(tp1, tp2))

    def glb(tps: List[Type])(using Context): Type =
        """ The greatest lower bound of a list types"""
        tps.foldLeft(defn.AnyType: Type)(glb)

    def orType(using Context)(tp1: Type, tp2: Type, isSoft: Boolean = True, isErased: Boolean = ctx.erasedTypes): Type =
        comparing(_.orType(tp1, tp2, isSoft = isSoft, isErased = isErased))

    def andType(using Context)(tp1: Type, tp2: Type, isErased: Boolean = ctx.erasedTypes): Type =
        comparing(_.andType(tp1, tp2, isErased))

    def provablyDisjoint(tp1: Type, tp2: Type)(using Context): Boolean =
        comparing(_.provablyDisjoint(tp1, tp2))

    def liftIfHK(tp1: Type, tp2: Type, op: (Type, Type) => Type, original: (Type, Type) => Type, combineVariance: (Variance, Variance) => Variance)(using Context): Type =
        comparing(_.liftIfHK(tp1, tp2, op, original, combineVariance))

    def constValue(tp: Type)(using Context): Option[Constant] = comparing(_.constValue(tp))
    def subtypeCheckInProgress(using Context): Boolean = comparing(_.subtypeCheckInProgress)

    def instanceType(param: TypeParamRef, fromBelow: Boolean, widen: Widen, maxLevel: Int = Int.MaxValue)(using Context): Type =
        comparing(_.instanceType(param, fromBelow, widen: Widen, maxLevel))

    def approximation(param: TypeParamRef, fromBelow: Boolean, maxLevel: Int = Int.MaxValue)(using Context): Type =
        comparing(_.approximation(param, fromBelow, maxLevel))

    def bounds(param: TypeParamRef)(using Context): TypeBounds = comparing(_.bounds(param))
    def fullBounds(param: TypeParamRef)(using Context): TypeBounds = comparing(_.fullBounds(param))
    def fullLowerBound(param: TypeParamRef)(using Context): Type = comparing(_.fullLowerBound(param))
    def fullUpperBound(param: TypeParamRef)(using Context): Type = comparing(_.fullUpperBound(param))

    def addToConstraint(tl: TypeLambda, tvars: List[TypeVar])(using Context): Boolean =
        comparing(_.addToConstraint(tl, tvars))

    def widenInferred(inst: Type, bound: Type, widen: Widen)(using Context): Type =
        comparing(_.widenInferred(inst, bound, widen: Widen))

    def dropTransparentTraits(tp: Type, bound: Type)(using Context): Type =
        comparing(_.dropTransparentTraits(tp, bound))

    def constrainPatternType(pat: Type, scrut: Type, forceInvariantRefinement: Boolean = False)(using Context): Boolean =
        comparing(_.constrainPatternType(pat, scrut, forceInvariantRefinement))

    def necessaryGadtConstraint(constrs: List[GadtConstraint], preGadt: GadtConstraint)(using Context): Option[GadtConstraint] =
        comparing(_.necessaryGadtConstraint(constrs, preGadt))

    def explained[T](op: ExplainingTypeComparer => T, header: String = "Subtype trace:", short: Boolean = False)(using Context): String =
        comparing(_.explained(op, header, short))

    def explaining[T](op: ExplainingTypeComparer => T, short: Boolean = False)(using Context): T =
        comparing(_.explaining(op, short))

    def reduceMatchWith[T](op: MatchReducer => T)(using Context): T = comparing(_.reduceMatchWith(op))

    def subCaptures(refs1: CaptureSet, refs2: CaptureSet, vs: CaptureSet.VarState)(using Context): Boolean =
        comparing(_.subCaptures(refs1, refs2, vs))

    def logUndoAction(action: () => Unit)(using Context): Unit = currentComparer.logUndoAction(action)

    inline def inNestedLevel(inline op: Boolean)(using Context): Boolean =
        currentComparer.inNestedLevel(op)

    def addErrorNote(note: Note)(using Context): Unit = currentComparer.addErrorNote(note)

    def updateErrorNotes(f: PartialFunction[Note, Note])(using Context): Unit =
        currentComparer.errorNotes :=
            currentComparer.errorNotes.mapConserve: p =>
                val (level, note) = p
                if f.isDefinedAt(note): (level, f(note)) else: p

    def compareResult(op: => Boolean)(using Context): CompareResult = comparing(_.compareResult(op))
    def atomicOp(op: => Boolean)(using Context): Boolean = comparing(_.atomicOp(op))

    inline def noNotes(inline op: Boolean)(using Context): Boolean =
        currentComparer.isolated(op, x => x)

object MatchReducer:
    from .printing import *
    from .Texts import *, witness *

    enum MatchResult extends Showable:
        case Reduced(tp: Type)
        case Disjoint
        case ReducedAndDisjoint
        case Stuck
        case NoInstance(fails: List[(Name, TypeBounds)])

        def toText(p: Printer): Text =
            match self:
            case Reduced(tp): "Reduced(" ~ p.toText(tp) ~ ")"
            case Disjoint: "Disjoint"
            case ReducedAndDisjoint: "ReducedAndDisjoint"
            case Stuck: "Stuck"
            case NoInstance(fails): "NoInstance(" ~ Text(fails.map(p.toText(_) ~ p.toText(_)), ", ") ~ ")"

open class MatchReducer(initctx: Context) extends TypeComparer(initctx):
    """ A [[TypeComparer]] for reducing match types.

        This needs to be a [[TypeComparer]] because it mutates the `caseLambda`
        field defined in [[ConstraintHandling]]. See #24488 for more details.
    """
    from .MatchReducer import *
    init(initctx)
    override open def matchReducer = self

    open def matchCases(scrut0: Type, cases: List[MatchTypeCaseSpec])(using Context): Type =
        ctx.handleRecursive("match cases for", scrut0):
            # a reference for the type parameters poisoned during matching
            # for use during the reduction step
            var poisoned: Set[TypeParamRef] := Set.empty
            # If we are under capture checking, we generally want to ignore capturing annotations (#27145).
            # These can also appear when using non-capture-checked libraries from CC code itself,
            # where <fluid> capture sets can be inserted during the setupCC phase.
            val scrut: Type = if isCaptureCheckingOrSetup: scrut0.stripCapturing else: scrut0

            def paramInstances(canApprox: Boolean) =
                new TypeAccumulator[Array[Type]]:
                    def apply(insts: Array[Type], t: Type) =
                        match t:
                        case TypeParamRef(b, n) as param if b `eq` caseLambda:
                            insts(n) :=
                                if canApprox: approximation(param, fromBelow = variance >= 0, Int.MaxValue).simplified
                                else:
                                    match constraint.entry(param):
                                    case (entry: TypeBounds):
                                        lo = fullLowerBound(param)
                                        hi = fullUpperBound(param)
                                        if not poisoned(param) and isSubType(hi, lo): lo.simplified else: Range(lo, hi)
                                    case inst:
                                        assert(inst.exists, i"param = {param}\nconstraint = {constraint}")
                                        if not poisoned(param): inst.simplified else: Range(inst, inst)
                            insts
                        case _: foldOver(insts, t)

            def instantiateParams(insts: Array[Type]) =
                new ApproximatingTypeMap:
                    variance := 0

                    override def range(lo: Type, hi: Type): Type =
                        if variance == 0 and (lo `eq` hi):
                            # override the default `lo eq hi` test, which removes the Range
                            # which leads to a Reduced result, instead of NoInstance
                            Range(lower(lo), upper(hi))
                        else: super.range(lo, hi)

                    def apply(t: Type) =
                        match t:
                        case TypeParamRef(b, n) as t if b `eq` caseLambda: insts(n)
                        case (t: LazyRef): apply(t.ref)
                        case _: mapOver(t)

            def instantiateParamsSpec(insts: Array[Type], caseLambda: HKTypeLambda) =
                new TypeMap:
                    variance := 0

                    def apply(t: Type) =
                        match t:
                        case TypeParamRef(b, n) as t if b `eq` caseLambda: insts(n)
                        case (t: LazyRef): apply(t.ref)
                        case _: mapOver(t)

            def matchCase(cas: MatchTypeCaseSpec): MatchResult =
                """ Match a single case."""
                trace(i"{scrut} match {MatchTypeTrace.caseText(cas)}", matchTypes, show = True):
                    match cas:
                    case (cas: MatchTypeCaseSpec.SubTypeTest): matchSubTypeTest(cas)
                    case (cas: MatchTypeCaseSpec.SpeccedPatMat): matchSpeccedPatMat(cas)
                    case (cas: MatchTypeCaseSpec.LegacyPatMat): matchLegacyPatMat(cas)
                    case (cas: MatchTypeCaseSpec.MissingCaptures): matchMissingCaptures(cas)

            def matchSubTypeTest(spec: MatchTypeCaseSpec.SubTypeTest): MatchResult =
                disjoint = provablyDisjoint(scrut, spec.pattern)
                if necessarySubType(scrut, spec.pattern):
                    if disjoint: MatchResult.ReducedAndDisjoint else: MatchResult.Reduced(spec.body)
                else if disjoint: MatchResult.Disjoint
                else: MatchResult.Stuck
            end matchSubTypeTest

            # See https://docs.scala-lang.org/sips/match-types-spec.html#matching
            def matchSpeccedPatMat(spec: MatchTypeCaseSpec.SpeccedPatMat): MatchResult =
                instances = Array.fill[Type](spec.captureCount)(NoType)
                noInstances = mutable.ListBuffer.empty[(TypeName, TypeBounds)]

                def rec(pattern: MatchTypeCasePattern, scrut: Type, variance: Int, scrutIsWidenedAbstract: Boolean): Boolean =
                    match pattern:
                    case MatchTypeCasePattern.Capture(num, #[ isWildcard = ]# True):
                        # instantiate the wildcard in a way that the subtype test always succeeds
                        instances(num) :=
                            match variance:
                            case 1: scrut.hiBound  # actually important if we are not in a class type constructor
                            case -1: scrut.loBound
                            case 0: scrut
                        not instances(num).isError
                    case MatchTypeCasePattern.Capture(num, #[ isWildcard = ]# False):
                        def failNotSpecific(bounds: TypeBounds): TypeBounds =
                            noInstances += (spec.origMatchCase.paramNames(num), bounds)
                            bounds

                        instances(num) :=
                            match scrut:
                            case (scrut: TypeBounds):
                                if scrutIsWidenedAbstract: failNotSpecific(scrut)
                                else:
                                    match variance:
                                    case 1: scrut.hi
                                    case -1: scrut.lo
                                    case 0: failNotSpecific(scrut)
                            case _:
                                if scrutIsWidenedAbstract and variance != 0:
                                    # fail as not specific
                                    # the Nothing and Any bounds are used so that they are not displayed; not for themselves in particular
                                    if variance > 0: failNotSpecific(TypeBounds(defn.NothingType, scrut))
                                    else: failNotSpecific(TypeBounds(scrut, defn.AnyType))
                                else: scrut
                        not instances(num).isError
                    case MatchTypeCasePattern.TypeTest(tpe):
                        # The actual type test is handled by `scrut <:< instantiatedPat`
                        True
                    case MatchTypeCasePattern.BaseTypeTest(classType, argPatterns, needsConcreteScrut):
                        cls = classType.classSymbol.asClass
                        match scrut.baseType(cls):
                        case AppliedType(baseTycon, baseArgs) as base:
                            # #19445 Don't check the prefix of baseTycon here; it is handled by `scrut <:< instantiatedPat`.
                            innerScrutIsWidenedAbstract =
                                scrutIsWidenedAbstract or (needsConcreteScrut and not isConcrete(scrut))
                            # no point in checking concreteness if it does not need to be concrete

                            matchArgs(argPatterns, baseArgs, classType.typeParams, innerScrutIsWidenedAbstract)
                        case _: False
                    case MatchTypeCasePattern.AbstractTypeConstructor(tycon, argPatterns):
                        match scrut.dealias:
                        case AppliedType(scrutTycon, args) as scrutDealias if scrutTycon =:= tycon:
                            matchArgs(argPatterns, args, tycon.typeParams, scrutIsWidenedAbstract)
                        case _: False
                    case MatchTypeCasePattern.CompileTimeS(argPattern):
                        match natValue(scrut):
                        case Some(scrutValue) if scrutValue > 0:
                            rec(argPattern, ConstantType(Constant(scrutValue - 1)), variance, scrutIsWidenedAbstract)
                        case _: False
                    case MatchTypeCasePattern.TypeMemberExtractor(typeMemberName, capture):
                        class DropSkolemMap(skolem: SkolemType) extends TypeMap:
                            """ Try to remove references to `skolem` from a type in accordance with the spec.

                                References to `skolem` occuring are avoided by following aliases and
                                singletons.

                                If any reference to `skolem` remains in the result type,
                                `refersToSkolem` is set to true.
                            """
                            var refersToSkolem := False

                            def apply(tp: Type): Type =
                                if refersToSkolem: return tp
                                match tp:
                                case `skolem`:
                                    refersToSkolem := True
                                    tp
                                case (tp: NamedType):
                                    pre1 = apply(tp.prefix)
                                    if refersToSkolem:
                                        match tp:
                                        case (tp: TermRef):
                                            match tp.info.widenExpr.dealias:
                                            case (info: SingletonType):
                                                refersToSkolem := False
                                                apply(info)
                                            case _: tp.derivedSelect(pre1)
                                        case (tp: TypeRef):
                                            match tp.info:
                                            case (info: AliasingBounds):
                                                refersToSkolem := False
                                                apply(info.alias)
                                            case _: tp.derivedSelect(pre1)
                                    else: tp.derivedSelect(pre1)
                                case (tp: LazyRef):
                                    # By default, TypeMap maps LazyRefs lazily. We need to
                                    # force it for `refersToSkolem` to be correctly set.
                                    apply(tp.ref)
                                case _: mapOver(tp)
                        end DropSkolemMap

                        def dropSkolem(u: Type, skolem: SkolemType): Type =
                            """ Try to remove references to `skolem` from `u` in accordance with the spec.

                                If any reference to `skolem` remains in the result type, return
                                NoType instead.
                            """
                            dmap = DropSkolemMap(skolem)
                            res = dmap(u)
                            if dmap.refersToSkolem: NoType else: res

                        val stableScrut: SingletonType =
                            match scrut:
                            case (scrut: SingletonType): scrut
                            case _: SkolemType(scrut)

                        match stableScrut.member(typeMemberName):
                        case (denot: SingleDenotation) if denot.exists:
                            info =
                                match stableScrut:
                                case (skolem: SkolemType):
                                    #[ If it is a skolem type, we cannot have class selections nor
                                     * abstract type selections. If it is an alias, we try to remove
                                     * any reference to the skolem from the right-hand-side. If that
                                     * succeeds, we take the result, otherwise we fail as not-specific.
                                    ]#

                                    def adaptToTriggerNotSpecific(info: Type): Type =
                                        match info:
                                        case (info: TypeBounds): info
                                        case _: RealTypeBounds(info, info)

                                    match denot.info:
                                    case (denotInfo: AliasingBounds):
                                        alias = denotInfo.alias
                                        dropSkolem(alias, skolem).orElse(adaptToTriggerNotSpecific(alias))
                                    case ClassInfo(prefix, cls, _, _, _):
                                        # for clean error messages
                                        adaptToTriggerNotSpecific(prefix.select(cls))
                                    case denotInfo: adaptToTriggerNotSpecific(denotInfo)
                                case _:
                                    # The scrutinee type is truly stable. We select the type member directly on it.
                                    stableScrut.select(typeMemberName)
                            end info

                            rec(capture, info, variance = 0, scrutIsWidenedAbstract)
                        case _:
                            # The type member was not found; no match
                            False
                end rec

                def matchArgs(argPatterns: List[MatchTypeCasePattern], args: List[Type], tparams: List[TypeParamInfo], scrutIsWidenedAbstract: Boolean): Boolean =
                    if argPatterns.isEmpty: True
                    else:
                        rec(argPatterns.head, args.head, tparams.head.paramVarianceSign, scrutIsWidenedAbstract)
                        and matchArgs(argPatterns.tail, args.tail, tparams.tail, scrutIsWidenedAbstract)

                # This might not be needed
                constrainedCaseLambda =
                    constrained(spec.origMatchCase, ast.tpd.EmptyTree)._1.asInstanceOf[HKTypeLambda]

                disjoint =
                    val defn.MatchCase(origPattern, _) = (constrainedCaseLambda.resultType: @unchecked)
                    provablyDisjoint(scrut, origPattern)

                def tryDisjoint: MatchResult = if disjoint: MatchResult.Disjoint else: MatchResult.Stuck
                if rec(spec.pattern, scrut, variance = 1, scrutIsWidenedAbstract = False):
                    if noInstances.nonEmpty: MatchResult.NoInstance(noInstances.toList)
                    else:
                        val defn.MatchCase(instantiatedPat, reduced) =
                            (instantiateParamsSpec(instances, constrainedCaseLambda)(constrainedCaseLambda.resultType): @unchecked)
                        if scrut <:< instantiatedPat:
                            if disjoint: MatchResult.ReducedAndDisjoint else: MatchResult.Reduced(reduced)
                        else: tryDisjoint
                else: tryDisjoint
            end matchSpeccedPatMat

            def matchLegacyPatMat(spec: MatchTypeCaseSpec.LegacyPatMat): MatchResult =
                caseLambda = constrained(spec.origMatchCase, ast.tpd.EmptyTree)._1.asInstanceOf[HKTypeLambda]
                self.caseLambda := caseLambda
                val defn.MatchCase(pat, body) = (caseLambda.resultType: @unchecked)

                def matches(canWidenAbstract: Boolean): Boolean =
                    saved = self.canWidenAbstract
                    savedPoisoned = self.poisoned
                    self.canWidenAbstract := canWidenAbstract
                    self.poisoned := Set.empty
                    try: necessarySubType(scrut, pat)
                    finally:
                        poisoned := self.poisoned
                        self.poisoned := savedPoisoned
                        self.canWidenAbstract := saved

                disjoint = provablyDisjoint(scrut, pat)

                def redux(canApprox: Boolean): MatchResult =
                    instances = paramInstances(canApprox)(Array.fill(caseLambda.paramNames.length)(NoType), pat)
                    match instantiateParams(instances)(body):
                    case Range(lo, hi):
                        MatchResult.NoInstance:
                            caseLambda.paramNames.zip(instances).collect:
                                case (name, Range(lo, hi)): (name, TypeBounds(lo, hi))
                    case redux: if disjoint: MatchResult.ReducedAndDisjoint else: MatchResult.Reduced(redux)

                if matches(canWidenAbstract = False): redux(canApprox = True)
                else if matches(canWidenAbstract = True): redux(canApprox = False)
                else if (disjoint):
                    # We found a proof that `scrut` and `pat` are incompatible.
                    # The search continues.
                    MatchResult.Disjoint
                else: MatchResult.Stuck
            end matchLegacyPatMat

            def matchMissingCaptures(spec: MatchTypeCaseSpec.MissingCaptures): MatchResult = MatchResult.Stuck

            def recur(remaining: List[MatchTypeCaseSpec]): Type =
                match remaining:
                case (cas: MatchTypeCaseSpec.LegacyPatMat) :: _ if sourceVersion.isAtLeast(SourceVersion.`3.4`):
                    errorText = MatchTypeTrace.illegalPatternText(scrut, cas)
                    ErrorType(reporting.MatchTypeLegacyPattern(errorText))
                case cas :: remaining1:
                    match matchCase(cas):
                    case MatchResult.Disjoint: recur(remaining1)
                    case MatchResult.Stuck:
                        MatchTypeTrace.stuck(scrut, cas, remaining1)
                        NoType
                    case MatchResult.NoInstance(fails):
                        MatchTypeTrace.noInstance(scrut, cas, fails)
                        NoType
                    case MatchResult.Reduced(tp): tp.simplified
                    case MatchResult.ReducedAndDisjoint:
                        # Empty types break the basic assumption that if a scrutinee and a
                        # pattern are disjoint it's OK to reduce passed that pattern. Indeed,
                        # empty types viewed as a set of value is always a subset of any other
                        # types. As a result, if a scrutinee both matches a pattern and is
                        # probably disjoint from it, we prevent reduction.
                        # See `tests/neg/6570.scala` and `6570-1.scala` for examples that
                        # exploit emptiness to break match type soundness.
                        MatchTypeTrace.emptyScrutinee(scrut)
                        NoType
                case Nil:
                    noCasesText = MatchTypeTrace.noMatchesText(scrut, cases)
                    pos = ctx.source.atSpan(ctx.owner.span)
                    isStableScrut = not scrut.isInstanceOf[TypeVar]
                    # Emit warn for user-facing term-level typing, and avoid intermediate / redundant reports
                    doEmit = pos.exists and ctx.owner.isTerm and isStableScrut and ctx.phase.isTyper
                    if doEmit: report.warning(reporting.MatchTypeNoCases(noCasesText), pos)
                    MatchTypeTrace.noMatches(scrut, cases)
                    NoType

            inFrozenConstraint(recur(cases))

open class ExplainingTypeComparer(initctx: Context, short: Boolean) extends TypeComparer(initctx):
    """ A type comparer that can record traces of subtype operations
        @param short  if true print only failing forward traces; never print successful
                      subtraces; never print backtraces starting with `<==`.
    """
    from .TypeComparer import *
    init(initctx)

    override open def explainingTypeComparer(short: Boolean) =
        if short == self.short: self else: ExplainingTypeComparer(comparerContext, short)

    private var indent := 0
    private val b = new StringBuilder
    private var lastForwardGoal: String | Null := None

    private def appendFailure(notes: List[Note]) =  # last was deepest goal that failed
        if lastForwardGoal != None:
            b.append(s"  = false")
            for case (note: printing.Showable) in notes: b.append(i": {note}")
            lastForwardGoal := None

    override open def traceIndented[T](str: String)(op: => T): T =
        str1 = str.replace(c'\n', c' ')
        if short and str1 == lastForwardGoal: op  # repeated goal, skip for clarity
        else:
            lastForwardGoal := str1
            curLength = b.length
            indent += 2
            b.append("\n").append(" " * indent).append("==> ").append(str1)
            res = op
            if short:
                match res:
                case False: appendFailure(errorNotes.map(_._2))
                case CompareResult.Fail(notes): appendFailure(notes)
                case _: b.length := curLength  # don't show successful subtraces
            else:
                b.append("\n").append(" " * indent).append("<== ").append(str1).append(" = ").append(show(res))
            indent -= 2
            res

    private def traceIndentedIfNotShort[T](str: String)(op: => T): T =
        if short: op else: traceIndented(str)(op)

    private def frozenNotice: String = if frozenConstraint: " in frozen constraint" else: ""

    override open def recur(tp1: Type, tp2: Type): Boolean =
        def moreInfo =
            if Config.verboseExplainSubtype or ctx.settings.verbose.value: s" {tp1.className} {tp2.className}"
            else: ""

        approx = approxState
        def approxStr = if short: "" else: approx.show
        traceIndented(s"{show(tp1)}  <:  {show(tp2)}{moreInfo}{approxStr}{frozenNotice}"):
            super.recur(tp1, tp2)

    override open def hasMatchingMember(name: Name, tp1: Type, tp2: RefinedType): Boolean =
        traceIndented(s"hasMatchingMember({show(tp1)} . {name}, {show(tp2.refinedInfo)}), member = {show(tp1.member(name).info)}"):
            super.hasMatchingMember(name, tp1, tp2)

    override open def lub(tp1: Type, tp2: Type, canConstrain: Boolean, isSoft: Boolean): Type =
        traceIndentedIfNotShort(s"lub({show(tp1)}, {show(tp2)}, canConstrain={canConstrain}, isSoft={isSoft})"):
            super.lub(tp1, tp2, canConstrain, isSoft)

    override open def glb(tp1: Type, tp2: Type): Type =
        traceIndentedIfNotShort(s"glb({show(tp1)}, {show(tp2)})")(super.glb(tp1, tp2))

    override open def addConstraint(param: TypeParamRef, bound: Type, fromBelow: Boolean)(using Context): Boolean =
        traceIndented(s"add constraint {show(param)} {if (fromBelow): ">:" else: "<:"} {show(bound)} {frozenNotice}, constraint = {show(ctx.typerState.constraint)}"):
            super.addConstraint(param, bound, fromBelow)

    override open def gadtAddBound(sym: Symbol, b: Type, isUpper: Boolean): Boolean =
        traceIndented(s"add GADT constraint {show(sym)} {if isUpper: "<:" else: ">:"} {show(b)} {frozenNotice}, GADT constraint = {show(ctx.gadt)}"):
            super.gadtAddBound(sym, b, isUpper)

    override open def subCaptures(refs1: CaptureSet, refs2: CaptureSet, vs: CaptureSet.VarState)(using Context): Boolean =
        traceIndented(i"subcaptures {refs1} <:< {refs2} in {vs.toString}"):
            super.subCaptures(refs1, refs2, vs)

    open def lastTrace(header: String): String =
        header + local:
            try: b.toString
            finally: b.clear()
