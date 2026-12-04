# package dotty.tools
# package dotc
# package core
from .TypeErrors import TypeError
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
from .cc.Capability import Capabilities
from .cc.CaptureOps import boxed, captureSet, capturing, derivedCapturingType, derivesFromCapSet, derivesFromStateful, hasBoxedCapset, isAlwaysPure, isBoxCompatibleWith, isBoxed, isCaptureCheckingOrSetup, stripCapturing, stripOneCapturing, unboxed
from .Capabilities import Capability
from .NameKinds import WildcardParamName
from .MatchTypes import isConcrete
from .reporting.Message import Note
from .reporting.messages import IllegalVarianceInSpecializedTraitsNote
from scala.util import boundary
from .boundary import `break`
from .dotty.tools.dotc.transform import Specialization
from .dotty.tools.dotc.transform import DesugarSpecializedTraits
from scala.util.control import NonFatal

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
                    ErrorType(reporting.messages.MatchTypeLegacyPattern(errorText))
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
                    if doEmit: report.warning(reporting.messages.MatchTypeNoCases(noCasesText), pos)
                    MatchTypeTrace.noMatches(scrut, cases)
                    NoType

            inFrozenConstraint(recur(cases))
