# package dotty.tools
# package dotc
# package core
from Contexts import *
from Types import *
from Symbols import *
from Names import *
from NameKinds import *
from Flags import *
from SymDenotations import *
from util.Spans import *
from util import Stats
from Decorators import *
from StdNames import *
from collection import mutable
from ast.tpd import *
from reporting import trace
from config.Printers import typr
from config import Feature
from typer.ProtoTypes import *
from typer import ForceDegree
from typer.Inferencing import *
from typer import IfBottom
from Annotations import Annotation
from cc import CapturingType, derivedCapturingType, CaptureSet, captureSet, isBoxed
from CaptureSet import IdentityCaptRefMap, VarState
from util import *
from scala.annotation.internal import sharable
from scala.annotation import threadUnsafe

object TypeOps:
    @sharable var track: Boolean := False  # for debugging

    def asSeenFrom(tp: Type, pre: Type, cls: Symbol)(using Context): Type =
        """ The type `tp` as seen from prefix `pre` and owner `cls`. See the spec
            for what this means.
        """
        # we only include 'tp' in the handleRecursive details because if we make it a fancy display,
        # the implementing closure is responsible for ~0.5% of all compiler allocations
        match pre:
        case (pre: QualSkolemType):
            # When a selection has an unstable qualifier, the qualifier type gets
            # wrapped in a `QualSkolemType` so that it may appear soundly as the
            # prefix of a path in the selection type.
            # However, we'd like to avoid referring to skolems when possible since
            # they're an extra level of indirection we usually don't need, so we
            # compute the type as seen from the widened prefix, and in the rare
            # cases where this leads to an approximated type we recompute it with
            # the skolemized prefix. See the i6199* tests for usecases.
            val widenedAsf = new AsSeenFromMap(pre.info, cls)
            val ret = widenedAsf.apply(tp)
            if widenedAsf.approxCount == 0: return ret
            Stats.record("asSeenFrom skolem prefix required")
        case _: ()
        new AsSeenFromMap(pre, cls).apply(tp)

    class AsSeenFromMap(pre: Type, cls: Symbol)(using Context) extends ApproximatingTypeMap:
        """ The TypeMap handling the asSeenFrom"""
        private[TypeOps] var approxCount: Int := 0
        """ The number of range approximations in invariant or contravariant positions
            performed by this TypeMap.
             - Incremented each time we produce a range.
             - Decremented each time we drop a prefix range by forwarding to a type alias
               or singleton type.
        """

        def apply(tp: Type): Type =
            ctx.handleRecursive("checking 'as seen from' for", tp):
                def toPrefix(pre: Type, cls: Symbol, thiscls: ClassSymbol): Type =
                    """ Map a `C.this` type to the right prefix. If the prefix is unstable, and
                        the current variance is <= 0, return a range.
                        @param  pre     The prefix
                        @param  cls     The class in which the `C.this` type occurs
                        @param  thiscls The prefix `C` of the `C.this` type.
                    """
                    #[>|>]# trace.conditionally(track, s"toPrefix({pre}, {cls}, {thiscls})", show = True) #[<|<]#:
                        if ((pre `eq` NoType) or (pre `eq` NoPrefix) or cls.`is`(PackageClass)): tp
                        else:
                            match pre:
                            case (pre: SuperType): toPrefix(pre.thistpe, cls, thiscls)
                            case _:
                                if (thiscls.derivesFrom(cls) and pre.baseType(thiscls).exists):
                                    if (variance <= 0 and not isLegalPrefix(pre)):
                                        approxCount += 1
                                        range(defn.NothingType, pre)
                                    else: pre
                                else if (pre.termSymbol.`is`(Package) and not thiscls.`is`(Package)):
                                    toPrefix(pre.select(nme.PACKAGE), cls, thiscls)
                                else: toPrefix(pre.baseType(cls).normalizedPrefix, cls.owner, thiscls)

                # All cases except for ThisType are the same as in Map. Inlined for performance
                # TODO: generalize the inlining trick?
                trace.conditionally(track, s"asSeen {tp.show} from ({pre.show}, {cls.show})", show = True):
                    #[ !!! DEBUG ]# match tp:
                    case (tp: NamedType):
                        val sym = tp.symbol
                        if sym.isStatic and not sym.maybeOwner.seesOpaques or (tp.prefix `eq` NoPrefix): tp
                        else: derivedSelect(tp, atVariance(variance `max` 0)(self(tp.prefix)))
                    case (tp: LambdaType): mapOverLambda(tp)  # special cased common case
                    case (tp: ThisType): toPrefix(pre, cls, tp.cls)
                    case (_: BoundType): tp
                    case _: mapOver(tp)

        override def reapply(tp: Type): Type =
            # derived infos have already been subjected to asSeenFrom, hence to need to apply the map again.
            tp

        override #[protected]# def useAlternate(tp: Type): Type =
            assert(approxCount > 0)
            approxCount -= 1
            tp

    def isLegalPrefix(pre: Type)(using Context): Boolean =
        # isLegalPrefix is relaxed after typer unless we're doing an implicit
        # search (this matters when doing summonInline in an inline def like in tests/pos/i17222.8.scala).
        pre.isStable or not ctx.phase.isTyper and ctx.mode.`is`(Mode.ImplicitsEnabled)

    def simplify(tp: Type, theMap: SimplifyMap | Null)(using Context): Type =
        """ Implementation of Types#simplified"""
        def mapOver = (if (theMap != None): theMap else: new SimplifyMap).mapOver(tp)
        match tp:
        case (tp: NamedType):
            if (tp.symbol.isStatic or (tp.prefix `eq` NoPrefix)): tp
            else:
                match tp.derivedSelect(simplify(tp.prefix, theMap)):
                case (tp1: NamedType) if tp1.denotationIsCurrent:
                    val tp2 = tp1.reduceProjection
                    #if (tp2 ne tp1) println(i"simplified $tp1 -> $tp2")
                    tp2
                case tp1: tp1
        case defn.MatchCase(pat, body): defn.MatchCase(simplify(pat, theMap), body)
        case (tp: AppliedType):
            match tp.tycon:
            case (tycon: TypeRef) if tp.isMatchAlias: isFullyDefined(tp, ForceDegree.all)
            case _: ()
            val normed = tp.tryNormalize
            if normed.exists: simplify(normed, theMap) else: tp.map(simplify(_, theMap))
        case (tp: TypeParamRef):
            val tvar = ctx.typerState.constraint.typeVarOfParam(tp)
            if tvar.exists: tvar else: tp
        case (_: ThisType) | (_: BoundType): tp
        case (tp: AliasingBounds): tp.derivedAlias(simplify(tp.alias, theMap))
        case AndType(l, r) if not ctx.mode.`is`(Mode.Type): simplify(l, theMap) & simplify(r, theMap)
        case OrType(l, r) as tp if not ctx.mode.`is`(Mode.Type):
            TypeComparer.lub(simplify(l, theMap), simplify(r, theMap), isSoft = tp.isSoft)
        # fuse types with same boxed status and outer boxed with any type
        case CapturingType(parent, refs) as tp:
            if not ctx.mode.`is`(Mode.Type) and refs.subCaptures(parent.captureSet, VarState.Separate) and (tp.isBoxed or not parent.isBoxed):
                simplify(parent, theMap)
            else: mapOver
        case AnnotatedType(parent, annot) as tp:
            val parent1 = simplify(parent, theMap)
            if annot.symbol == defn.UncheckedVarianceAnnot and not ctx.mode.`is`(Mode.Type) and not theMap.isInstanceOf[SimplifyKeepUnchecked]:
                parent1
            else: tp.derivedAnnotatedType(parent1, annot)
        case (_: MatchType):
            val normed = tp.tryNormalize
            if (normed.exists): simplify(normed, theMap) else: mapOver
        case (tp: MethodicType):
            # See documentation of `Types#simplified`
            val addTypeVars =
                new TypeMap:
                    val constraint = ctx.typerState.constraint

                    def apply(t: Type): Type =
                        match t:
                        case (t: TypeParamRef): constraint.typeVarOfParam(t).orElse(t)
                        case _: self.mapOver(t)

            addTypeVars(tp)
        case (tp: SkolemType):
            # Mapping over a skolem creates a new skolem which by definition won't
            # be =:= to the original one.
            tp
        case (tp: SuperType):
            # Mapping a supertype might re-balance an AndType which is not permitted since
            # we need the original order of parents for current super resolution.
            tp
        case _: mapOver

    class SimplifyMap(using Context) extends IdentityCaptRefMap:
        def apply(tp: Type): Type = simplify(tp, self)

    class SimplifyKeepUnchecked(using Context) extends SimplifyMap

    def orDominator(tp: Type)(using Context): Type =
        """ Approximate union type by intersection of its dominators.
            That is, replace a union type Tn | ... | Tn
            by the smallest intersection type of accessible base-class instances of T1,...,Tn.
            Example: Given

                trait C[+T]
                trait D
                class A extends C[A] with D
                class B extends C[B] with D with E

            we approximate `A | B` by `C[A | B] with D`.

            Before we do that, we try to find a common non-class supertype of T1 | ... | Tn
            in a "best effort", ad-hoc way by selectively widening types in `T1, ..., Tn`
            and stopping if the resulting union simplifies to a type that is not a disjunction.
        """
        def intersect(cs1: List[ClassSymbol], cs2: List[ClassSymbol]): List[ClassSymbol] =
            """ a faster version of cs1 intersect cs2"""
            val cs2AsSet = BaseClassSet(cs2)
            cs1.filter(cs2AsSet.contains)

        def orBaseClasses(tp: Type): List[ClassSymbol] =
            """ a version of Type#baseClasses that treats bottom types correctly"""
            match tp.stripTypeVar:
            case OrType(tp1, tp2):
                if tp1.isBottomType and (tp1 `frozen_<:<` tp2): orBaseClasses(tp2)
                else if tp2.isBottomType and (tp2 `frozen_<:<` tp1): orBaseClasses(tp1)
                else: intersect(orBaseClasses(tp1), orBaseClasses(tp2))
            case _: tp.baseClasses

        def dominators(cs: List[ClassSymbol], accu: List[ClassSymbol]): List[ClassSymbol] =
            """ The minimal set of classes in `cs` which derive all other classes in `cs`"""
            match (cs: @unchecked):
            case c :: rest:
                val accu1 = if accu.exists(_.derivesFrom(c)): accu else: c :: accu
                if (cs == c.baseClasses): accu1 else: dominators(rest, accu1)
            case Nil:  # this case can happen because after erasure we do not have a top class anymore
                assert(ctx.erasedTypes or ctx.reporter.errorsReported)
                defn.ObjectClass :: Nil

        def mergeRefinedOrApplied(tp1: Type, tp2: Type): Type =
            def fail = raise new AssertionError(i"Failure to join alternatives {tp1} and {tp2}")

            def fallback =
                match tp2:
                case AndType(tp21, tp22): mergeRefinedOrApplied(tp1, tp21) & mergeRefinedOrApplied(tp1, tp22)
                case _: fail

            if tp1 `eq` tp2: tp1
            else:
                match tp1:
                case RefinedType(parent1, name1, rinfo1) as tp1:
                    match tp2:
                    case RefinedType(parent2, `name1`, rinfo2):
                        tp1.derivedRefinedType(mergeRefinedOrApplied(parent1, parent2), name1, rinfo1 | rinfo2)
                    case _: fallback
                case AppliedType(tycon1, args1) as tp1:
                    match tp2:
                    case AppliedType(tycon2, args2):
                        tp1.derivedAppliedType(
                            mergeRefinedOrApplied(tycon1, tycon2),
                            TypeComparer.lubArgs(args1, args2, tycon1.typeParams)
                        )
                    case _: fallback
                case TypeRef(pre1, _) as tp1:
                    match tp2:
                    case TypeRef(pre2, _) as tp2 if tp1.name `eq` tp2.name: tp1.derivedSelect(pre1 | pre2)
                    case _: fallback
                case AndType(tp11, tp12): mergeRefinedOrApplied(tp11, tp2) & mergeRefinedOrApplied(tp12, tp2)
                case (tp1: TypeParamRef):
                    match tp2.stripTypeVar:
                    case (tp2: TypeParamRef) if tp1 == tp2: tp1
                    case _: fail
                case (tp1: TypeVar):
                    match tp2:
                    case (tp2: TypeVar) if tp1 == tp2: tp1
                    case (tp2: TypeParamRef) if tp1.stripTypeVar == tp2: tp2
                    case _: fail
                case _: fail

        def approximateOr(tp1: Type, tp2: Type): Type =
            def isClassRef(tp: Type): Boolean =
                match tp:
                case (tp: TypeRef): tp.symbol.isClass
                case (tp: AppliedType): isClassRef(tp.tycon)
                case (tp: RefinedType): isClassRef(tp.parent)
                case _: False

            # Step 1: Get RecTypes and ErrorTypes and CapturingTypes out of the way,
            match tp1:
            case (tp1: RecType): return tp1.rebind(approximateOr(tp1.parent, tp2))
            case CapturingType(parent1, refs1):
                return tp1.derivedCapturingType(approximateOr(parent1, tp2), refs1)
            case (err: ErrorType): return err
            case _: ()
            match tp2:
            case (tp2: RecType): return tp2.rebind(approximateOr(tp1, tp2.parent))
            case CapturingType(parent2, refs2):
                return tp2.derivedCapturingType(approximateOr(tp1, parent2), refs2)
            case (err: ErrorType): return err
            case _: ()

            # Step 2: Try to widen either side. This is tricky and incomplete.
            # An illustration is in test pos/padTo.scala: Here we need to compute the join of
            #
            #   `A | C` under the constraints `B >: A` and `C <: B`
            #
            # where `A, B, C` are type parameters.
            # Widening `A` to its upper bound would give `Any | C`, i.e. `Any`.
            # But widening `C` first would give `A | B` and then `B`.
            # So we need to widen `C` first. But how to decide this in general?
            # In the algorithm below, we try to widen both sides (once), and then proceed as follows:
            #
            #  2.0. If no widening succeeds, proceed with step 3.
            #  2.1. If only one widening succeeds, continue with that one.
            #  2.2. If the two widened types are in a subtype relationship, continue with the smaller one.
            #  2.3. If exactly one of the two types is a singleton type, continue with the widened singleton type.
            #  2.4. If the widened tp2 is a supertype of tp1, return widened tp2.
            #  2.5. If the widened tp1 is a supertype of tp2, return widened tp1.
            #  2.6. Otherwise, continue with widened tp1
            #
            # At steps 4-6 we lose possible solutions, since we have to make an
            # arbitrary choice which side to widen. A better solution would look at
            # the constituents of each operand (if the operand is an OrType again) and
            # try to widen them selectively in turn. But this might lead to a combinatorial
            # explosion of possibilities.
            #
            # Another approach could be to store information contained in lower bounds
            # on both sides. So if `B >: A` we'd also record that `A <: B` and therefore
            # widening `A` would yield `B` instead of `Any`, so we'd still be on the right track.
            # This looks feasible if lower bounds are type parameters, but tricky if they
            # are something else. We'd have to extract the strongest possible
            # constraint over all type parameters that is implied by a lower bound.
            # This looks related to an algorithmic problem arising in GADT matching.
            #
            # However, this alone is still not enough. There are other sources of incompleteness,
            # for instance arising from mis-aligned refinements.
            val tp1w =
                match tp1:
                case (tp1: TypeProxy) if not isClassRef(tp1): tp1.superType.widenExpr
                case _: tp1

            val tp2w =
                match tp2:
                case (tp2: TypeProxy) if not isClassRef(tp2): tp2.superType.widenExpr
                case _: tp2

            if ((tp1w `ne` tp1) or (tp2w `ne` tp2)):
                val isSingle1 = tp1.isInstanceOf[SingletonType]
                val isSingle2 = tp2.isInstanceOf[SingletonType]
                return:  # 2.1  # 2.1  # 2.2  # 2.2  # 2.3  # 2.3  # 2.4  # 2.5  # 2.6
                    if (tp2w `eq` tp2): orDominator(tp1w | tp2)
                    else if (tp1w `eq` tp1): orDominator(tp1 | tp2w)
                    else if (tp1w `frozen_<:<` tp2w): orDominator(tp1w | tp2)
                    else if (tp2w `frozen_<:<` tp1w): orDominator(tp1 | tp2w)
                    else if (isSingle1 and not isSingle2): orDominator(tp1w | tp2)
                    else if (isSingle2 and not isSingle1): orDominator(tp1 | tp2w)
                    else if (tp1 `frozen_<:<` tp2w): tp2w
                    else if (tp2 `frozen_<:<` tp1w): tp1w
                    else: orDominator(tp1w | tp2)

            def isAccessible(cls: ClassSymbol) =
                if cls.isOneOf(AccessFlags) or cls.privateWithin.exists:
                    cls.isAccessibleFrom(tp.baseType(cls).normalizedPrefix)
                else: True

            # Step 3: Intersect base classes of both sides
            val commonBaseClasses = orBaseClasses(tp).filterConserve(isAccessible)
            val doms = dominators(commonBaseClasses, Nil)
            def baseTp(cls: ClassSymbol): Type = tp.baseType(cls).mapReduceOr(identity)(mergeRefinedOrApplied)
            doms.map(baseTp).reduceLeft(AndType.apply)

        match tp:
        case (tp: OrType):
            match (tp.tp1.dealias, tp.tp2.dealias):
            case (AppliedType(tycon1, args1) as tp1, AppliedType(tycon2, args2) as tp2) if tycon1.typeSymbol == tycon2.typeSymbol and (tycon1 =:= tycon2):
                match mergeRefinedOrApplied(tp1, tp2):
                case (tp: AppliedType) if tp.isUnreducibleWild:
                    # fall back to or-dominators rather than inferring a type that would
                    # cause an unreducible type error later.
                    approximateOr(tp1, tp2)
                case tp: tp
            case (tp1, tp2): approximateOr(tp1, tp2)
        case _: tp

    def classBound(info: ClassInfo)(using Context): Type =
        """ An abstraction of a class info, consisting of
             - the intersection of its parents,
             - refined by all non-private fields, methods, and type members,
             - abstracted over all type parameters (into a type lambda)
             - where all references to `this` of the class are closed over in a RecType.
        """
        val cls = info.cls
        val parentType = info.parents.reduceLeft(TypeComparer.andType(_, _))
        def isRefinable(sym: Symbol) = not sym.`is`(Private) and not sym.isConstructor and not sym.isClass
        val (refinableDecls, missingDecls) = info.decls.toList.partition(isRefinable)

        def addRefinement(parent: Type, decl: Symbol) =
            val inherited =
                parentType.findMember(decl.name, cls.thisType, required = EmptyFlags, excluded = Private).suchThat:
                    decl.matches(_)

            val inheritedInfo = inherited.info
            val isPolyFunctionApply = decl.name == nme.apply and (parent <:< defn.PolyFunctionType)

            val needsRefinement =
                isPolyFunctionApply or:
                    if inheritedInfo.exists:
                        decl.info.widenExpr <:< inheritedInfo.widenExpr
                        and not (inheritedInfo.widenExpr <:< decl.info.widenExpr)
                    else: parent.derivesFrom(defn.SelectableClass)

            if needsRefinement: RefinedType(parent, decl.name, avoid(decl.info, missingDecls)) else: parent

        def close(tp: Type) =
            RecType.closeOver(rt => tp.subst(cls :: Nil, rt.recThis :: Nil).substThis(cls, rt.recThis))

        val raw = refinableDecls.foldLeft(parentType)(addRefinement)
        match HKTypeLambda.fromParams(cls.typeParams, raw):
        case (tl: HKTypeLambda): tl.derivedLambdaType(resType = close(tl.resType))
        case tp: close(tp)

    trait AvoidMap(using Context) extends AvoidWildcardsMap:
        """ An approximating map that drops NamedTypes matching `toAvoid` and wildcard types."""
        @threadUnsafe lazy val localParamRefs = mutable.Set.empty[Type]
        def toAvoid(tp: NamedType): Boolean

        override def isStaticPrefix(pre: Type)(using Context): Boolean =
            """ True iff all NamedTypes on this prefix are static"""
            match pre:
            case (pre: NamedType):
                val sym = pre.currentSymbol
                sym.`is`(Package) or sym.isStatic and isStaticPrefix(pre.prefix)
            case _: True

        override def apply(tp: Type): Type =
            match tp:
            case (tp: TermRef) if toAvoid(tp):
                match tp.info.widenExpr.dealiasKeepRefiningAnnots:
                case (info: SingletonType): apply(info)
                case info: range(defn.NothingType, apply(info))
            case (tp: TypeRef) if toAvoid(tp):
                match tp.info:
                case (info: AliasingBounds): apply(info.alias)
                case TypeBounds(lo, hi): range(atVariance(-variance)(apply(lo)), apply(hi))
                case (info: ClassInfo): range(defn.NothingType, apply(classBound(info)))
                case _: emptyRange  # should happen only in error cases
            case (tp: ThisType):
                # ThisType is only used inside a class.
                # Therefore, either they don't appear in the type to be avoided, or
                # it must be a class that encloses the block whose type is to be avoided.
                tp
            case (tp: LazyRef):
                if localParamRefs.contains(tp.ref): tp
                else if isExpandingBounds: emptyRange
                else: mapOver(tp)
            case (tl: HKTypeLambda):
                localParamRefs ++= tl.paramRefs
                mapOver(tl)
            case _: super.apply(tp)
        end apply

        override def derivedSelect(tp: NamedType, pre: Type) =
            """ Three deviations from standard derivedSelect:
                 1. We first try a widening conversion to the type's info with
                    the original prefix. Since the original prefix is known to
                    be a subtype of the returned prefix, this can improve results.
                 2. Then, if the approximation result is a singleton reference C#x.type, we
                    replace by the widened type, which is usually more natural.
                 3. Finally, we need to handle the case where the prefix type does not have a member
                    named `tp.name` anymmore. In that case, we need to fall back to Bot..Top.
            """
            if (pre `eq` tp.prefix): tp
            else:
                (if pre.isSingleton: NoType else: tryWiden(tp, tp.prefix)).orElse:
                    if (tp.isTerm and variance > 0 and not pre.isSingleton):
                        match tp.prefix:
                        case inlines.Inliner.OpaqueProxy(ref):
                            # Strip refinements on an opaque alias proxy
                            # Using pos/i22068 as an example,
                            # Inliner#addOpaqueProxies add the following opaque alias proxy:
                            #     val $proxy1: foos.type { type Foo[T] = String } =
                            #       foos.$asInstanceOf[foos.type { type Foo[T] = String }]
                            # Then when InlineCall#expand creates a typed Inlined,
                            # we type avoid any local bindings, which includes that opaque alias proxy.
                            # To avoid that the replacement is a non-singleton RefinedType,
                            # we drop the refinements too and return foos.type.
                            # That way, when we inline `def m1` and we calculate the asSeenFrom
                            # of `b1.and(..)` b1 doesn't have an unstable prefix.
                            derivedSelect(tp, ref)
                        case _: apply(tp.info.widenExpr)
                    else if (upper(pre).member(tp.name).exists): super.derivedSelect(tp, pre)
                    else: range(defn.NothingType, defn.AnyType)
    end AvoidMap

    def avoid(tp: Type, symsToAvoid: => List[Symbol], replacements: Map[Symbol, Type] = Map.empty)(using Context): Type =
        """ An upper approximation of the given type `tp` that does not refer to any symbol in `symsToAvoid`
            and does not contain any WildcardType.
            We need to approximate with ranges:

              term references to symbols in `symsToAvoid`,
              type references to symbols in `symsToAvoid`,

            Type variables that would be interpolated to a type that
            needs to be widened are replaced by the widened interpolation instance.

            TODO: Could we replace some or all usages of this method by
            `LevelAvoidMap` instead? It would be good to investigate this in details
            but when I tried it, avoidance for inlined trees broke because `TreeMap`
            does not update `ctx.nestingLevel` when entering a block so I'm leaving
            this as Future Work™.
        """
        val widenMap =
            new AvoidMap:
                @threadUnsafe lazy val forbidden = symsToAvoid.toSet
                def toAvoid(tp: NamedType) = forbidden.contains(tp.symbol)
                private var pendingTypeVars: List[TypeVar] := Nil

                override def apply(tp: Type): Type =
                    match tp:
                    case (tp: TermRef) if toAvoid(tp):
                        match replacements.get(tp.symbol):
                        case Some(replacement): replacement
                        case `None`: super.apply(tp)
                    case (tp: TypeVar) if mapCtx.typerState.constraint.contains(tp):
                        if pendingTypeVars.exists(_ `eq` tp): tp
                        else:
                            pendingTypeVars := tp :: pendingTypeVars

                            val lo =
                                TypeComparer.instanceType(tp.origin, fromBelow = variance > 0 or variance == 0 and tp.hasLowerBound, tp.widenPolicy)(using mapCtx)

                            val lo1 = apply(lo)
                            pendingTypeVars := pendingTypeVars.tail
                            if (lo1 `ne` lo): lo1 else: tp
                    case _: super.apply(tp)
                end apply

        widenMap(tp)

    type BoundsViolation = (Tree, String, Type)
    """ An argument bounds violation is a triple consisting of
         - the argument tree
         - a string "upper" or "lower" indicating which bound is violated
         - the violated bound
    """

    def boundsViolations(args: List[Tree], boundss: List[TypeBounds], instantiate: (Type, List[Type]) => Type, app: Type)(using Context): List[BoundsViolation] =
        """ The list of violations where arguments are not within bounds.
            @param  args          The arguments
            @param  boundss       The list of type bounds
            @param  instantiate   A function that maps a bound type and the list of argument types to a resulting type.
                                  Needed to handle bounds that refer to other bounds.
            @param  app           The applied type whose arguments are checked, or NoType if
                                  arguments are for a TypeApply.

            This is particularly difficult for F-bounds that also contain wildcard arguments (see below).
            In fact the current treatment for this sitiuation can so far only be classified as "not obviously wrong",
            (maybe it still needs to be revised).
        """
        withMode(Mode.CheckBoundsOrSelfType):
            val argTypes = args.tpes

            def skolemizeWildcardArgs(tps: List[Type], app: Type) =
                """ Replace all wildcards in `tps` with `<app>#<tparam>` where `<tparam>` is the
                    type parameter corresponding to the wildcard.
                """
                match app:
                case AppliedType(tycon: TypeRef, args) if tycon.typeSymbol.isClass and not Feature.migrateTo3:
                    tps.zipWithConserve(tycon.typeSymbol.typeParams): (tp, tparam) =>
                        match tp:
                        case (_: TypeBounds): app.select(tparam)
                        case _: tp
                case _: tps

            # Skolemized argument types are used to substitute in F-bounds.
            val skolemizedArgTypes = skolemizeWildcardArgs(argTypes, app)
            val violations = new mutable.ListBuffer[BoundsViolation]

            def checkOverlapsBounds(lo: Type, hi: Type, arg: Tree, bounds: TypeBounds): Unit =
                #println(i" = ${instantiate(bounds.hi, argTypes)}")

                var checkCtx := ctx  # the context to be used for bounds checking
                if (argTypes `ne` skolemizedArgTypes):  # some of the arguments are wildcards
                    def isLazyIn(sym: Symbol, tp: Type): Boolean =
                        """ Is there a `LazyRef(TypeRef(_, sym))` reference in `tp`?"""
                        def isReference(tp: Type) =
                            match tp:
                            case (tp: LazyRef): tp.ref.isInstanceOf[TypeRef] and tp.ref.typeSymbol == sym
                            case _: False

                        tp.existsPart(isReference, forceLazy = False)

                    val lazyRefs =
                        """ The argument types of the form `TypeRef(_, sym)` which appear as a LazyRef in `bounds`.
                            This indicates that the application is used as an F-bound for the symbol referred to in the LazyRef.
                        """
                        skolemizedArgTypes.collect:
                            case (tp: TypeRef) if isLazyIn(tp.symbol, bounds): tp.symbol

                    for sym in lazyRefs:
                        # If symbol `S` has an F-bound such as `C[?, S]` that contains wildcards,
                        # add a modifieed bound where wildcards are skolemized as a GADT bound for `S`.
                        # E.g. for `C[?, S]` we would add `C[C[?, S]#T0, S]` where `T0` is the first
                        # type parameter of `C`. The new bound is added as a GADT bound for `S` in
                        # `checkCtx`.
                        # This mirrors what we do for the bounds that are checked and allows us thus
                        # to bounds-check F-bounds with wildcards. A test case is pos/i6146.scala.

                        def massage(tp: Type): Type =
                            match tp:
                            case AppliedType(tycon, args) as tp: tp.derivedAppliedType(tycon, skolemizeWildcardArgs(args, tp))
                            case (tp: AndOrType): tp.derivedAndOrType(massage(tp.tp1), massage(tp.tp2))
                            case _: tp

                        def narrowBound(bound: Type, fromBelow: Boolean): Unit =
                            val bound1 = massage(bound)
                            if (bound1 `ne` bound):
                                if (checkCtx `eq` ctx): checkCtx := ctx.fresh.setFreshGADTBounds
                                if (not checkCtx.gadt.contains(sym)): checkCtx.gadtState.addToConstraint(sym)
                                checkCtx.gadtState.addBound(sym, bound1, fromBelow)
                                typr.println("install GADT bound $bound1 for when checking F-bounded $sym")

                        narrowBound(sym.info.loBound, fromBelow = True)
                        narrowBound(sym.info.hiBound, fromBelow = False)
                val hiBound = instantiate(bounds.hi, skolemizedArgTypes)
                val loBound = instantiate(bounds.lo, skolemizedArgTypes)

                def check(tp1: Type, tp2: Type, which: String, bound: Type)(using Context) =
                    val isSub = TypeComparer.isSubType(tp1, tp2)
                    if not isSub:
                        # inContext(ctx.fresh.setSetting(ctx.settings.verbose, true)):  // uncomment to enable moreInfo in ExplainingTypeComparer
                        TypeComparer.explaining: cmp =>
                            if not ctx.typerState.constraint.domainLambdas.isEmpty: typr.println(i"{ctx.typerState.constraint}")
                            if not ctx.gadt.symbols.isEmpty: typr.println(i"{ctx.gadt}")
                            typr.println(cmp.lastTrace(i"checkOverlapsBounds({lo}, {hi}, {arg}, {bounds})({which})"))
                        violations += (arg, which, bound)

                check(lo, hiBound, "upper", hiBound)(using checkCtx)
                check(loBound, hi, "lower", loBound)(using checkCtx)

            def loop(args: List[Tree], boundss: List[TypeBounds]): Unit =
                match args:
                case arg :: args1:
                    match boundss:
                    case bounds :: boundss1:
                        # Drop caps.Pure from a bound (1) at the top-level, (2) in an `&`, (3) under a type lambda.
                        def dropPure(tp: Type): Option[Type] =
                            match tp:
                            case AndType(tp1, tp2) as tp:
                                match dropPure(tp1):
                                case Some(tp1o):
                                    match dropPure(tp2):
                                    case Some(tp2o): Some(tp.derivedAndType(tp1o, tp2o))
                                    case `None`: Some(tp1o)
                                case `None`: dropPure(tp2)
                            case (tp: HKTypeLambda): [tp.derivedLambdaType(resType = rt) for rt in dropPure(tp.resType)]
                            case _: if tp.typeSymbol == defn.PureClass: `None` else: Some(tp)

                        val relevantBounds =
                            if Feature.ccEnabled: bounds
                            else:
                                # Drop caps.Pure from bound, it should be checked only when capture checking is enabled
                                dropPure(bounds.hi).matchWith:
                                    case Some(hi1): bounds.derivedTypeBounds(bounds.lo, hi1)
                                    case `None`: TypeBounds(bounds.lo, defn.AnyKindType)

                        match arg.tpe:
                        case TypeBounds(lo, hi): checkOverlapsBounds(lo, hi, arg, relevantBounds)
                        case tp: checkOverlapsBounds(tp, tp, arg, relevantBounds)
                        loop(args1, boundss1)
                    case _: ()
                case _: ()

            loop(args, boundss)
            violations.toList

    def refineUsingParent(parent: Type, child: Symbol, mixins: List[Type] = Nil)(using Context): Type =
        """ Refine child based on parent

            In child class definition, we have:

                class Child[Ts] extends path.Parent[Us] with Es
                object Child extends path.Parent[Us] with Es
                val child = new path.Parent[Us] with Es           // enum values

            Given a parent type `parent` and a child symbol `child`, we infer the prefix
            and type parameters for the child:

                prefix.child[Vs] <:< parent

            where `Vs` are fresh type variables and `prefix` is the symbol prefix with all
            non-module and non-package `ThisType` replaced by fresh type variables.

            If the subtyping is true, the instantiated type `p.child[Vs]` is
            returned. Otherwise, `NoType` is returned.
        """
        # <local child> is a place holder from Scalac, it is hopeless to instantiate it.
        #
        # Quote from scalac (from nsc/symtab/classfile/Pickler.scala):
        #
        #     ...When a sealed class/trait has local subclasses, a single
        #     <local child> class symbol is added as pickled child
        #     (instead of a reference to the anonymous class; that was done
        #     initially, but seems not to work, ...).
        #
        if (child.name == tpnme.LOCAL_CHILD): return child.typeRef
        val childTp = if (child.isTerm): child.termRef else: child.typeRef
        inContext(ctx.fresh.setExploreTyperState().setFreshGADTBounds.addMode(Mode.GadtConstraintInference)):
            instantiateToSubType(childTp, parent, mixins).dealias

    private def instantiateToSubType(tp1: NamedType, tp2: Type, mixins: List[Type])(using Context): Type =
        """ Instantiate type `tp1` to be a subtype of `tp2`

            Return the instantiated type if type parameters in this type
            in `tp1` can be instantiated such that `tp1 <:< tp2`.

            Otherwise, return NoType.
        """
        trace(i"instantiateToSubType({tp1}, {tp2}, {mixins})", typr):
            object TraverseTp2 extends TypeTraverser:
                """ Gather GADT symbols and singletons found in `tp2`, ie. the scrutinee."""
                val singletons = mutable.Map.empty[Symbol, SingletonType]
                val gadtSyms = new mutable.ListBuffer[Symbol]

                def traverse(tp: Type) =
                    ctx.handleRecursive("traverseTp2", tp):
                        val tpd = tp.dealias
                        if tpd `ne` tp: traverse(tpd)
                        else:
                            match tp:
                            case (tp: ThisType) if not singletons.contains(tp.tref.symbol) and not tp.tref.symbol.isStaticOwner:
                                singletons(tp.tref.symbol) := tp
                                traverseChildren(tp.tref)
                            case (tp: TermRef):
                                singletons(tp.typeSymbol) := tp
                                traverseChildren(tp)
                            case (tp: TypeRef) if not gadtSyms.contains(tp.symbol) and tp.symbol.isAbstractOrParamType:
                                gadtSyms += tp.symbol
                                traverseChildren(tp)
                                # traverse abstract type infos, to add any singletons
                                # for example, i16451.CanForward.scala, add `Namer.this`, from the info of the type parameter `A1`
                                # also, i19031.ci-reg2.scala, add `out`, from the info of the type parameter `A1` (from synthetic applyOrElse)
                                traverseChildren(tp.info)
                            case _: traverseChildren(tp)

            TraverseTp2.traverse(tp2)
            val singletons = TraverseTp2.singletons
            val gadtSyms = TraverseTp2.gadtSyms.toList
            val initialGadt = ctx.gadt

            # Prefix inference, given `p.C.this.Child`:
            #   1. return it as is, if `C.this` is found in `tp`, i.e. the scrutinee; or
            #   2. replace it with `X.Child` where `X <: p.C`, stripping ThisType in `p` recursively.
            #
            # See tests/patmat/i3938.scala, tests/pos/i15029.more.scala, tests/pos/i16785.scala
            class InferPrefixMap extends TypeMap:
                var prefixTVar: Type | Null := None

                def apply(tp: Type): Type =
                    match tp:
                    case (tp: TermRef) if singletons.contains(tp.symbol):
                        val v = singletons(tp.symbol)  # e.g. tests/pos/i19031.ci-reg2.scala, keep out
                        prefixTVar := v
                        v
                    case ThisType(tref) if not tref.symbol.isStaticOwner:
                        val symbol = tref.symbol
                        val compatibleSingleton = singletons.valuesIterator.find(_.underlying.derivesFrom(symbol))
                        if singletons.contains(symbol):
                            val v = singletons(symbol)  # e.g. tests/pos/i16785.scala, keep Outer.this
                            prefixTVar := v
                            v
                        else if compatibleSingleton.isDefined:
                            val v = compatibleSingleton.get
                            prefixTVar := v
                            v
                        else if symbol.`is`(Module): TermRef(self(tref.prefix), symbol.sourceModule)
                        else if (prefixTVar != None):
                            self(tref.applyIfParameterized(tref.typeParams.map(_ => WildcardType)))
                        else:
                            prefixTVar := WildcardType  # prevent recursive call from assigning it

                            # e.g. tests/pos/i15029.more.scala, create a TypeVar for `Instances`' B, so we can disregard `Ints`
                            val tvars =
                                tref.typeParams.map: tparam =>
                                    newTypeVar(tparam.paramInfo.bounds, DepParamName.fresh(tparam.paramName))

                            val tref2 = self(tref.applyIfParameterized(tvars))
                            val v = newTypeVar(TypeBounds.upper(tref2), DepParamName.fresh(tref.name))
                            prefixTVar := v
                            v
                    case tp: mapOver(tp)

            # In order for a child type S to qualify as a valid subtype of the parent
            # T, we need to test whether it is possible S <: T.
            #
            # The check is different from subtype checking due to type parameters and
            # `this`. We perform the following operations to approximate the parameters:
            #
            # 1. Replace type parameters in T with tvars
            # 2. Replace `A.this.C` with `A#C` (see tests/patmat/i12681.scala)
            # 3. Replace non-reducing MatchType with its bound
            #
            val approximateParent =
                new TypeMap:
                    val boundTypeParams = mutable.Map.empty[TypeRef, TypeVar]

                    def apply(tp: Type): Type =
                        match tp.dealias:
                        case (tp: MatchType):
                            val reduced = tp.reduced
                            if reduced.exists: tp else: mapOver(tp.bound)  # break cycles  # if the match type doesn't statically reduce
                        # then to avoid it failing the <:<
                        # we'll approximate by widening to its bounds

                        case (tp: TermRef) if singletons.contains(tp.symbol): singletons(tp.symbol)
                        case ThisType(tref: TypeRef) if not tref.symbol.isStaticOwner:
                            val symbol = tref.symbol
                            if singletons.contains(symbol): singletons(symbol) else: tref
                        case (tp: TypeRef) if not tp.symbol.isClass:
                            if initialGadt.contains(tp.symbol): tp
                            else:
                                match boundTypeParams.get(tp):
                                case `None`:
                                    val TypeBounds(lo, hi) = tp.underlying.bounds
                                    val tv = newTypeVar(TypeBounds(defn.NothingType, hi.topType))
                                    boundTypeParams(tp) := tv
                                    assert(tv <:< apply(hi))
                                    apply(lo) <:< tv  #  no assert, since bounds might conflict
                                    tv
                                case Some(tv): tv
                        case AppliedType(tycon: TypeRef, _) as tp if not tycon.dealias.typeSymbol.isClass and not tp.isMatchAlias:
                            # In tests/patmat/i3645g.scala, we need to tell whether it's possible
                            # that K1 <: K[Foo]. If yes, we issue a warning; otherwise, no
                            # warnings.
                            #
                            # - K1 <: K[Foo] is possible <==>
                            # - K[Int] <: K[Foo] is possible <==>
                            # - Int <: Foo is possible <==>
                            # - Int <: Module.Foo.Type is possible
                            #
                            # If we remove this special case, we will encounter the case Int <:
                            # X[Y], where X and Y are tvars. The subtype checking will simply
                            # return false. But depending on the bounds of X and Y, the subtyping
                            # can be true.
                            #
                            # As a workaround, we approximate higher-kinded type parameters with
                            # the value types that can be instantiated from its bounds.
                            #
                            # Note that `HKTypeLambda.resType` may contain TypeParamRef that are
                            # bound in the HKTypeLambda. This is fine, as the TypeComparer will
                            # recurse on the bounds of `TypeParamRef`.
                            val tyconBounds =
                                match initialGadt.bounds(tycon.symbol):
                                case (TypeBounds(_: HKTypeLambda, _) | TypeBounds(_, _: HKTypeLambda)) as tb: tb
                                case _: tycon.underlying

                            val bounds: TypeBounds =
                                match tyconBounds:
                                case TypeBounds(tl1: HKTypeLambda, tl2: HKTypeLambda): TypeBounds(tl1.resType, tl2.resType)
                                case TypeBounds(tl1: HKTypeLambda, tp2): TypeBounds(tl1.resType, tp2)
                                case TypeBounds(tp1, tl2: HKTypeLambda): TypeBounds(tp1, tl2.resType)

                            newTypeVar(bounds)
                        case tp: mapOver(tp)

            val inferThisMap = new InferPrefixMap
            val prefixInferredTp = inferThisMap(tp1)

            val tvars =
                match prefixInferredTp.etaExpand:
                case (eta: TypeLambda): constrained(eta)
                case _: Nil

            val protoTp1 = prefixInferredTp.appliedTo(tvars)
            val missingGadtSyms = gadtSyms.filterNot(initialGadt.contains)
            if missingGadtSyms.nonEmpty: ctx.gadtState.addToConstraint(missingGadtSyms)

            # If parent contains a reference to an abstract type, then we should
            # refine subtype checking to eliminate abstract types according to
            # variance. As this logic is only needed in exhaustivity check,
            # we manually patch subtyping check instead of changing TypeComparer.
            # See tests/patmat/i3645b.scala
            def parentQualify(tp1: Type, tp2: Type) =
                # This doesn't do what we want when a subclass inherits from a raw version of the superclass,
                # e.g., `class X<T>` having `A<String> extends X<String>` and `B extends X` as children.
                # Detect this and use the type anyway. See tests/warn/patmat-raw.
                def looksLikeRawType(t: Type): Boolean =
                    match t:
                    case AppliedType(_, args): args.forall(_.isInstanceOf[TypeBounds])
                    case _: t.typeParams.nonEmpty

                # If the parent is a raw type, the relationship is inverted.
                # Consider the `tests/warn/patmat-raw` case, where the `parent` of `TimedOut` is a raw `Event`, which we consider a supertype of `Event[String]`
                tp1.classSymbol.info.parents.exists: parent =>
                    (parent.argInfos.nonEmpty and approximateParent(parent) <:< tp2)
                    or (looksLikeRawType(parent) and tp2 <:< parent)

            def instantiate(): Type =
                # This bizarre loop fixes tests/pos/i16539.scala
                for tp in mixins.reverseIterator: protoTp1 <:< tp
                maximizeType(protoTp1, NoSpan)
                val inst = wildApprox(protoTp1)
                if inst.classSymbols.isEmpty:
                    # E.g. i21790, can't instantiate S#CA as a subtype of O.A, because O.CA isn't accessible
                    NoType
                else: inst

            if (protoTp1 <:< tp2): instantiate()
            else:
                val approxTp2 = approximateParent(tp2)
                if (protoTp1 <:< approxTp2 or parentQualify(protoTp1, approxTp2)): instantiate() else: NoType

    def nestedPairs(ts: List[Type])(using Context): Type =
        ts.foldRight(defn.EmptyTupleModule.termRef: Type)(defn.PairClass.typeRef.appliedTo(_, _))

    class StripTypeVarsMap(using Context) extends TypeMap:
        def apply(tp: Type) = mapOver(tp).stripTypeVar

    def suppressInto(using Context) =
        """ Map no-flip covariant occurrences of `into[T]` to `T @$into`"""
        new FollowAliasesMap:
            def apply(t: Type): Type =
                match t:
                case AppliedType(tycon: TypeRef, arg :: Nil) if variance >= 0 and defn.isInto(tycon.symbol):
                    AnnotatedType(arg, Annotation(defn.SilentIntoAnnot, util.Spans.NoSpan))
                case (_: MatchType) | (_: LazyRef): t
                case (_: AnnotatedType): mapOver(t)
                case _: mapFollowingAliases(t)

    def revealInto(using Context) =
        """ Map no-flip covariant occurrences of `T @$into` to `into[T]`"""
        new FollowAliasesMap:
            def apply(t: Type): Type =
                match t:
                case AnnotatedType(t1, ann) if variance >= 0 and ann.symbol == defn.SilentIntoAnnot:
                    AppliedType(defn.ConversionModule.termRef.select(defn.Conversion_into), #[ the external reference to the opaque type ]# t1 :: Nil)
                case (_: MatchType) | (_: LazyRef): t
                case (_: AnnotatedType): mapOver(t)
                case _: mapFollowingAliases(t)

    def stripTypeVars(tp: Type)(using Context): Type = new StripTypeVarsMap.apply(tp)
    """ Apply `Type.stripTypeVar` recursively."""

    def childPrefix(pre: Type, parent: Symbol, child: Symbol)(using Context): Type =
        """ computes a prefix for `child`, derived from its common prefix with `pre`
            - `pre` is assumed to be the prefix of `parent` at a given callsite.
            - `child` is assumed to be the sealed child of `parent`, and reachable according to `whyNotGenericSum`.
        """
        # Example, given this class hierarchy, we can see how this should work
        # when summoning a mirror for `wrapper.Color`:
        #
        # package example
        # object Outer3:
        #   class Wrapper:
        #     sealed trait Color
        #   val wrapper = new Wrapper
        #   object Inner:
        #     case object Red extends wrapper.Color
        #     case object Green extends wrapper.Color
        #     case object Blue extends wrapper.Color
        #
        #   summon[Mirror.SumOf[wrapper.Color]]
        #                       ^^^^^^^^^^^^^
        #       > pre = example.Outer3.wrapper.type
        #       > parent = sealed trait example.Outer3.Wrapper.Color
        #       > child = module val example.Outer3.Innner.Red
        #       > parentOwners = [example, Outer3, Wrapper] // computed from definition
        #       > childOwners = [example, Outer3, Inner] // computed from definition
        #       > parentRest = [Wrapper] // strip common owners from `childOwners`
        #       > childRest = [Inner] // strip common owners from `parentOwners`
        #       > commonPrefix = example.Outer3.type // i.e. parentRest has only 1 element, use 1st subprefix of `pre`.
        #       > childPrefix = example.Outer3.Inner.type // select all symbols in `childRest` from `commonPrefix`

        def subPrefixAt(pre: Type, limit: Int): Type =
            """ unwind the prefix into a sequence of sub-prefixes, selecting the one at `limit`
                @return `NoType` if there is an unrecognised prefix type.
            """
            def go(pre: Type, limit: Int): Type =  # EXIT: No More prefix
                if limit == 0: pre
                else:
                    match pre:
                    case (pre: ThisType): go(pre.tref.prefix, limit - 1)
                    case (pre: TermRef): go(pre.prefix, limit - 1)
                    case (_: SuperType) | NoPrefix: pre.ensuring(limit == 1)  # EXIT: can't rewind further than this
                    case _: NoType  # EXIT: unrecognized prefix

            go(pre, limit)
        end subPrefixAt

        def selectAll(pre: Type, suffix: Seq[Symbol]): Type =
            """ Successively select each symbol in the `suffix` from `pre`, such that they are reachable."""
            suffix.foldLeft(pre): (pre, sym) =>
                pre.select(if sym.isType and sym.`is`(Module): sym.sourceModule else: sym)

        def stripCommonPrefix(xs: List[Symbol], ys: List[Symbol]): (List[Symbol], List[Symbol]) =
            match (xs, ys):
            case (x :: xs1, y :: ys1) if x `eq` y: stripCommonPrefix(xs1, ys1)
            case _: (xs, ys)

        val (parentRest, childRest) =
            stripCommonPrefix(
                parent.owner.ownersIterator.toList.reverse,
                child.owner.ownersIterator.toList.reverse
            )
        val commonPrefix = subPrefixAt(pre, parentRest.size)  # unwind parent owners up to common prefix
        if commonPrefix.exists: selectAll(commonPrefix, childRest) else: NoType
    end childPrefix
end TypeOps
