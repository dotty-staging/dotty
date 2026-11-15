# package dotty.tools
# package dotc
# package typer
from core import *
from ast import *
from Contexts import *
from Types import *
from Flags import *
from Symbols import *
from ProtoTypes import *
import NameKinds.UniqueName
from util.Spans import *
from util import Stats, SimpleIdentityMap, SimpleIdentitySet, SrcPos
from Decorators import *
from config.Printers import gadts, typr
import annotation.tailrec
from reporting import *
import TypeAssigner.SkolemizedArgs
import collection.mutable
import scala.annotation.internal.sharable

object Inferencing:
    from tpd import *

    def isFullyDefined(tp: Type, force: ForceDegree.Value)(using Context): Boolean =
        withFreshTyperState(new IsFullyDefinedAccumulator(force).process(tp), x => x)
    """ Is type fully defined, meaning the type does not contain wildcard types
        or uninstantiated type variables. As a side effect, this will minimize
        any uninstantiated type variables, according to the given force degree,
        but only if the overall result of `isFullyDefined` is `true`.
        Variables that are successfully minimized do not count as uninstantiated.
    """

    def canDefineFurther(tp: Type)(using Context): Boolean =
        """ Try to fully define `tp`. Return whether constraint has changed.
            Any changed constraint is kept.
        """
        val prevConstraint = ctx.typerState.constraint
        isFullyDefined(tp, force = ForceDegree.failBottom)
        and (ctx.typerState.constraint `ne` prevConstraint)

    def fullyDefinedType(tp: Type, what: String, pos: SrcPos)(using Context): Type =
        """ The fully defined type, where all type variables are forced.
            Throws an error if type contains wildcards.
        """
        if isFullyDefined(tp, ForceDegree.all): tp
        else: raise new Error(i"internal error: type of {what} {tp} is not fully defined, pos = {pos}")

    def instantiateSelected(tp: Type, tvars: List[Type])(using Context): Unit =
        """ Instantiate selected type variables `tvars` in type `tp` in a special mode:
             1. If a type variable is constrained from below (i.e. constraint bound != given lower bound)
                it is minimized.
             2. Otherwise, if the type variable is constrained from above, it is maximized.
             3. Otherwise, if the type variable has a lower bound != Nothing, it is minimized.
             4. Otherwise, if the type variable has an upper bound != Any, it is maximized.
            If none of (1) - (4) applies, the type variable is left uninstantiated.
            The method is called to instantiate type variables before an implicit search.
        """
        if (tvars.nonEmpty):
            IsFullyDefinedAccumulator(local:
                new ForceDegree.Value(IfBottom.flip):
                    override def appliesTo(tvar: TypeVar) = tvars.contains(tvar)
            , minimizeSelected = True).process(tp)

    def instantiateDependent(tp: Type, paramss: List[List[Symbol]])(using Context): Unit =
        """ Instantiate any type variables in `tp` whose bounds contain a reference to
            one of the parameters in `paramss`.
        """
        val dependentVars =
            new TypeAccumulator[Set[TypeVar]]:
                def apply(tvars: Set[TypeVar], tp: Type) =
                    match tp:
                    case (tp: TypeVar) if not tp.isInstantiated and TypeComparer.bounds(tp.origin).namedPartsWith(ref => paramss.exists(_.contains(ref.symbol))).nonEmpty:
                        tvars + tp
                    case _: foldOver(tvars, tp)

        val depVars = dependentVars(Set.empty, tp)
        if (depVars.nonEmpty): instantiateSelected(tp, depVars.toList)

    def couldInstantiateTypeVar(tp: Type, applied: Boolean = False)(using Context): Boolean =
        """ If `tp` is top-level type variable with a lower bound in the current constraint,
            instantiate it from below. We also look for TypeVars in other places where
            their instantiation could uncover new type members. However that search is best
            effort only. It might miss type variables that appear in structures involving
            alias types and type projections.
            @param applied  Test is done in a `tryInsertImplicitOnQualifier` application.
                            In this case, we always try to instantiate TypeVars in type arguments.
                            If `applied` is false, we only try that in arguments that may affect
                            the result type.
        """
        match tp.dealias:
        case (tvar: TypeVar) if not tvar.isInstantiated and ctx.typerState.constraint.contains(tvar) and tvar.hasLowerBound:
            tvar.instantiate(fromBelow = True)
            True
        case AppliedType(tycon, args):
            # The argument in `args` that may potentially appear directly as result
            # and thereby influence the members of this type
            def argsInResult: List[Type] =
                match tycon.stripTypeVar:
                case (tycon: TypeRef):
                    match tycon.info:
                    case MatchAlias(_): args
                    case TypeBounds(_, upper: TypeLambda):
                        match upper.resultType:
                        case (ref: TypeParamRef) if ref.binder == upper:
                            args.lazyZip(upper.paramRefs).collect:
                                case (arg, pref) if pref `eq` ref: arg
                            .toList
                        case _: Nil
                    case _: Nil
                case _: Nil

            couldInstantiateTypeVar(tycon, applied)
            or (if applied: args else: argsInResult).exists(couldInstantiateTypeVar(_, applied))
        case RefinedType(parent, _, _): couldInstantiateTypeVar(parent, applied)
        case (tp: AndOrType):
            couldInstantiateTypeVar(tp.tp1, applied) or couldInstantiateTypeVar(tp.tp2, applied)
        case (tp: AnnotatedType): couldInstantiateTypeVar(tp.parent, applied)
        case _: False

    private class IsFullyDefinedAccumulator(force: ForceDegree.Value, minimizeSelected: Boolean = False)(using Context) extends TypeAccumulator[Boolean]:
        """ The accumulator which forces type variables using the policy encoded in `force`
            and returns whether the type is fully defined. The direction in which
            a type variable is instantiated is determined as follows:
             1. T is minimized if the constraint over T is only from below (i.e.
                constrained lower bound != given lower bound and
                constrained upper bound == given upper bound).
             2. T is maximized if the constraint over T is only from above (i.e.
                constrained upper bound != given upper bound and
                constrained lower bound == given lower bound).

            If (1) and (2) do not apply, and minimizeSelected is set:
             3. T is minimized if it has a lower bound (different from Nothing) in the
                current constraint (the bound might come from T's declaration).
             4. Otherwise, T is maximized if it has an upper bound (different from Any)
                in the current constraint (the bound might come from T's declaration).
             5. Otherwise, T is not instantiated at all.

            If (1) and (2) do not apply, and minimizeSelected is not set:
             6: T is maximized if it appears only contravariantly in the given type,
                or if forceDegree is `flipBottom` and T has no lower bound different from Nothing.
             7. Otherwise, T is minimized.

            The instantiation for (6) and (7) is done in two phases:
            1st Phase: Try to instantiate minimizable type variables to
            their lower bound. Record whether successful.
            2nd Phase: If first phase was successful, instantiate all remaining type variables
            to their upper bound.

            Instance types can be improved by replacing covariant occurrences of Nothing
            with fresh type variables, if `force` allows this in its `canImprove` implementation.
        """
        private def improve(tvar: TypeVar) =
            """ Replace toplevel-covariant occurrences (i.e. covariant without double flips)
                of Nothing by fresh type variables. Double-flips are not covered to be
                conservative and save a bit of time on traversals; we could probably
                generalize that if we see use cases.
                For singleton types and references to module classes: try to
                improve the widened type. For module classes, the widened type
                is the intersection of all its non-transparent parent types.
            """
            new TypeMap:
                def apply(t: Type) =
                    trace(i"improve {t}", show = True):
                        def tryWidened(widened: Type): Type =
                            val improved = apply(widened)
                            if improved `ne` widened: improved else: mapOver(t)

                        if variance > 0:
                            match t:
                            case (t: TypeRef):
                                if t.symbol == defn.NothingClass:
                                    val notExactlyNothing = LazyRef(_ => defn.NothingType)
                                    val bounds = TypeBounds(notExactlyNothing, defn.AnyType)
                                    # The new type variale has a slightly disguised lower bound Nothing.
                                    # This foils the `isExactlyNothing` test in `hasLowerBound` and
                                    # therefore makes the new type variable have a lower bound. That way,
                                    # we favor in `apply` below instantiating from below to `Nothing` instead
                                    # of from above to `Any`. That avoids a spurious flip of the original `Nothing`
                                    # instance to `Any`. See i21275 for a test case.
                                    newTypeVar(bounds, nestingLevel = tvar.nestingLevel)
                                else if t.symbol.`is`(ModuleClass):
                                    tryWidened:
                                        t.parents.filter(not _.isTransparent()).foldLeft(defn.AnyType: Type)(TypeComparer.andType(_, _))
                                else: mapOver(t)
                            case (t: TermRef): tryWidened(t.widen)
                            case _: mapOver(t)
                        else: t

                # Don't map Nothing arguments for higher-kinded types; we'd get the wrong kind */
                override def mapArg(arg: Type, tparam: ParamInfo): Type =
                    if tparam.paramInfo.isLambdaSub: arg else: super.mapArg(arg, tparam)
        end improve

        private def instantiate(tvar: TypeVar, fromBelow: Boolean): Boolean =
            """ Instantiate type variable with possibly improved computed instance type.
                @return  true if variable was instantiated with improved type, which
                         in this case should not be instantiated further, false otherwise.
            """
            if fromBelow and force.canImprove(tvar):
                val inst = tvar.typeToInstantiateWith(fromBelow = True)
                if isFullyDefined(inst, ForceDegree.none):
                    # need to recursively check before improving, since improving adds type vars
                    # which should not be instantiated at this point
                    val better = improve(tvar)(inst)
                    if better <:< TypeComparer.fullUpperBound(tvar.origin):
                        typr.println(i"forced instantiation of invariant {tvar.origin} = {inst}, improved to {better}")
                        tvar.instantiateWith(better)
                        return True
            val inst = tvar.instantiate(fromBelow)
            typr.println(i"forced instantiation of {tvar.origin} = {inst}")
            False

        private var toMaximize: List[TypeVar] := Nil

        def apply(x: Boolean, tp: Type): Boolean =
            trace(i"isFullyDefined({tp}, {force})", typr):
                ctx.handleRecursive("check fully defined", tp):
                    val tpd = tp.dealias
                    if tpd `ne` tp: apply(x, tpd)
                    else:
                        match tp:
                        case (_: WildcardType) | (_: ProtoType): False
                        case (tvar: TypeVar) if not tvar.isInstantiated:
                            force.appliesTo(tvar) and ctx.typerState.constraint.contains(tvar) and:
                                var fail := False
                                var skip := False
                                match instDecision(tvar, variance, minimizeSelected, force.ifBottom):
                                case Decision.Min: skip := instantiate(tvar, fromBelow = True)
                                case Decision.Max: skip := instantiate(tvar, fromBelow = False)
                                case Decision.Skip: ()  # hold off instantiating unbounded unconstrained variable
                                case Decision.Fail: fail := True
                                case Decision.ToMax: toMaximize ::= tvar
                                not fail and (skip or foldOver(x, tvar))
                        case tp: foldOver(x, tp)

        def process(tp: Type): Boolean =
            # Maximize type vars in the order they were visited before */
            def maximize(tvars: List[TypeVar]): Unit =
                match tvars:
                case tvar :: tvars1:
                    maximize(tvars1)
                    if not tvar.isInstantiated: instantiate(tvar, fromBelow = False)
                case nil: ()

            apply(True, tp) and:
                toMaximize.isEmpty or:
                    maximize(toMaximize)
                    toMaximize := Nil  # Do another round since the maximizing instances
                    process(tp)  # might have type uninstantiated variables themselves.

    def approximateGADT(tp: Type)(using Context): Type =
        val map = new ApproximateGadtAccumulator
        val res = map(tp)
        assert(not map.failed)
        res

    private class ApproximateGadtAccumulator(using Context) extends TypeMap:
        """ Approximates a type to get rid of as many GADT-constrained abstract types as possible."""
        var failed := False

        def apply(tp: Type): Type =
            """ GADT approximation proceeds differently from type variable approximation.

               Essentially, what we're doing is we're inferring a type ascription that
               will remove as many GADT-constrained types as possible. This means that
               we want to approximate type T to type S in such a way that no matter how
               GADT-constrained types are instantiated, T <: S. In other words, the
               relationship _necessarily_ must hold.

               We accomplish that by:
                 - replacing covariant occurrences with upper GADT bound
                 - replacing contravariant occurrences with lower GADT bound
                 - leaving invariant occurrences alone

               Examples:
                 - If we have GADT cstr A <: Int, then for all A <: Int, Option[A] <: Option[Int].
                   Therefore, we can approximate Option[A] ~~ Option[Int].
                 - If we have A >: S <: T, then for all such A, A => A <: S => T. This
                   illustrates that it's fine to differently approximate different
                   occurrences of same type.
                 - If we have A <: Int and F <: [A] => Option[A] (note the invariance),
                   then we should approximate F[A] ~~ Option[A]. That is, we should
                   respect the invariance of the type constructor.
                 - If we have A <: Option[B] and B <: Int, we approximate A ~~
                   Option[B]. That is, we don't recurse into already approximated
                   types. Since GADT approximation is (for now) only used for member
                   selection, this behaviour is expected, as nested types cannot affect
                   member selection (note that given/extension lookup doesn't need GADT
                   approx, see gadt-approximation-interaction.scala).
            """
            match tp.dealias:
            case TypeRef(qual, nme) as tp if variance != 0 and ctx.gadt.contains(tp.symbol):
                val sym = tp.symbol
                val res = ctx.gadtState.approximation(sym, fromBelow = variance < 0)
                gadts.println(i"approximated {tp}  ~~  {res}")
                res
            case (_: WildcardType) | (_: ProtoType):
                failed := True
                NoType
            case tp: mapOver(tp)

        def process(tp: Type): Type = apply(tp)

    def replaceSingletons(tp: Type)(using Context): Unit =
        """ For all type parameters occurring in `tp`:
            If the bounds of `tp` in the current constraint are equal wrt =:=,
            instantiate the type parameter to the lower bound's approximation
            (approximation because of possible F-bounds).
        """
        val tr =
            new TypeTraverser:
                def traverse(tp: Type): Unit =
                    match tp:
                    case (param: TypeParamRef):
                        val constraint = accCtx.typerState.constraint
                        match constraint.entry(param):
                        case TypeBounds(lo, hi) if (hi `frozen_<:<` lo):
                            val inst = TypeComparer.approximation(param, fromBelow = True)
                            typr.println(i"replace singleton {param} := {inst}")
                            accCtx.typerState.constraint := constraint.replace(param, inst)
                        case _: ()
                    case _: ()
                    traverseChildren(tp)

        tr.traverse(tp)

    def inferTypeParams(tree: Tree, pt: Type)(using Context): Tree =
        """ If `tree` has a type lambda type, infer its type parameters by comparing with expected type `pt`"""
        match tree.tpe:
        case (tl: TypeLambda):
            val (tl1, tvars) = constrained(tl, tree)
            val tree1 = AppliedTypeTree(tree.withType(tl1), tvars.map(_.wrapInTypeTree(tree)))
            tree1.tpe <:< pt
            if isFullyDefined(tree1.tpe, force = ForceDegree.failBottom): tree1 else: EmptyTree
        case _: tree

    def isSkolemFree(tp: Type)(using Context): Boolean = not tp.existsPart(_.isInstanceOf[SkolemType])

    def tvarsInParams(tree: Tree, locked: TypeVars)(using Context): List[TypeVar] =
        """ The list of uninstantiated type variables bound by some prefix of type `T` or
            by arguments of an application prefix, which occur at least once as a formal type parameter
            of an application either from a prefix or an argument of an application node.
            Considered prefixes are:
              - The function `f` of an application node `f(e1, .., en)`
              - The function `f` of a type application node `f[T1, ..., Tn]`
              - The prefix `p` of a selection `p.f`.
              - The result expression `e` of a block `{s1; .. sn; e}`.
        """
        def boundVars(tree: Tree, acc: List[TypeVar]): List[TypeVar] =
            match tree:
            case Apply(fn, args):
                val argTpVars = args.flatMap(boundVars(_, Nil))
                boundVars(fn, acc ++ argTpVars)
            case TypeApply(fn, targs):
                val tvars =
                    targs.filter(_.isInstanceOf[InferredTypeTree]).tpes.collect:
                        case (tvar: TypeVar) if not tvar.isInstantiated and ctx.typerState.ownedVars.contains(tvar) and not locked.contains(tvar):
                            tvar

                boundVars(fn, acc ::: tvars)
            case Select(pre, _): boundVars(pre, acc)
            case Block(_, expr): boundVars(expr, acc)
            case _: acc

        def occurring(tree: Tree, toTest: List[TypeVar], acc: List[TypeVar]): List[TypeVar] =
            if (toTest.isEmpty): acc
            else:
                match tree:
                case Apply(fn, args):
                    val argsOcc = args.flatMap(occurring(_, toTest, Nil))
                    val argsNocc = toTest.filterNot(argsOcc.contains)
                    match fn.tpe.widen:
                    case (mtp: MethodType):
                        val (occ, nocc) = argsNocc.partition(tvar => mtp.paramInfos.exists(tvar.occursIn))
                        occurring(fn, nocc, occ ::: argsOcc ::: acc)
                    case _: occurring(fn, argsNocc, argsOcc ::: acc)
                case TypeApply(fn, targs): occurring(fn, toTest, acc)
                case Select(pre, _): occurring(pre, toTest, acc)
                case Block(_, expr): occurring(expr, toTest, acc)
                case _: acc

        occurring(tree, boundVars(tree, Nil), Nil)

    private def instDirection(param: TypeParamRef)(using Context): Int =
        """ The instantiation direction for given poly param computed
            from the constraint:
            @return   1 (maximize) if constraint is uniformly from above,
                     -1 (minimize) if constraint is uniformly from below,
                      0 if unconstrained, or constraint is from below and above.
        """
        val constrained = TypeComparer.fullBounds(param)
        val original = param.binder.paramInfos(param.paramNum)
        val cmp = TypeComparer
        val approxBelow = if (not cmp.isSubTypeWhenFrozen(constrained.lo, original.lo)): 1 else: 0
        val approxAbove = if (not cmp.isSubTypeWhenFrozen(original.hi, constrained.hi)): 1 else: 0
        #println(i"instDirection($param) = $approxAbove - $approxBelow  original=[$original] constrained=[$constrained]")
        approxAbove - approxBelow

    enum Decision:
        case Min, Max, ToMax, Skip, Fail
    """ The instantiation decision for given poly param computed from the constraint."""

    private def instDecision(tvar: TypeVar, v: Int, minimizeSelected: Boolean, ifBottom: IfBottom)(using Context): Decision =
        from Decision import *
        val direction = instDirection(tvar.origin)

        val dec =
            if minimizeSelected:
                if direction <= 0 and tvar.hasLowerBound: Min
                else if direction >= 0 and tvar.hasUpperBound: Max
                else: Skip
            else if direction != 0: if direction < 0: Min else: Max
            else if tvar.hasLowerBound: if v >= 0: Min else: ToMax
            else:
                match ifBottom:
                # What's left are unconstrained tvars with at most a non-Any param upperbound:
                # * IfBottom.flip will always maximise to the param upperbound, for all variances
                # * IfBottom.fail will fail the IFD check, for covariant or invariant tvars, maximise contravariant tvars
                # * IfBottom.ok will minimise to Nothing covariant and unbounded invariant tvars, and max to Any the others
                case IfBottom.ok: if v > 0 or v == 0 and not tvar.hasUpperBound: Min else: ToMax  # prefer upper bound if one is given
                case IfBottom.fail: if v >= 0: Fail else: ToMax
                case ifBottom_flip: ToMax

        #println(i"instDecision($tvar, v=v, minimizedSelected=$minimizeSelected, $ifBottom) dir=$direction = $dec")
        dec

    def companionRef(tp: Type)(using Context): Type =
        """ Following type aliases and stripping refinements and annotations, if one arrives at a
            class type reference where the class has a companion module, a reference to
            that companion module. Otherwise NoType
        """
        match tp.underlyingClassRef(refinementOK = True):
        case (tp: TypeRef):
            val companion = tp.classSymbol.companionModule
            if (companion.exists): companion.termRef.asSeenFrom(tp.prefix, companion.owner) else: NoType
        case _: NoType

    def maximizeType(tp: Type, span: Span)(using Context): List[Symbol] =
        """ Instantiate undetermined type variables so that type `tp` is maximized.
            @return   The list of type symbols that were created
                      to instantiate undetermined type variables that occur non-variantly
        """
        Stats.record("maximizeType")
        val vs = variances(tp)
        val patternBindings = new mutable.ListBuffer[(Symbol, TypeParamRef)]
        val gadtBounds = ctx.gadt.symbols.map(ctx.gadt.bounds(_).nn)
        vs.underlying `foreachBinding` local:
            (tvar, v) =>
                if not tvar.isInstantiated:
                    # if the tvar is covariant/contravariant (v == 1/-1, respectively) in the input type tp
                    # then it is safe to instantiate if it doesn't occur in any of the GADT bounds.
                    # Eg neg/i14983 the C in Node[+C] occurs in GADT bound X >: List[C] so maximising to Node[Any] is unsound
                    # Eg pos/precise-pattern-type the T in Tree[-T] doesn't occur in any GADT bound so can maximise to Tree[Type]
                    val safeToInstantiate = v != 0 and gadtBounds.forall(not tvar.occursIn(_))
                    if safeToInstantiate: tvar.instantiate(fromBelow = v == -1)
                    else:
                        val bounds = TypeComparer.fullBounds(tvar.origin)
                        if (bounds.hi `frozen_<:<` bounds.lo) or bounds.hi.classSymbol.`is`(Final):
                            tvar.instantiate(fromBelow = False)
                        else:
                            # We do not add the created symbols to GADT constraint immediately, since they may have inter-dependencies.
                            # Instead, we simultaneously add them later on.
                            val wildCard =
                                newPatternBoundSymbol(UniqueName.fresh(tvar.origin.paramName), bounds, span, addToGadt = False)

                            tvar.instantiateWith(wildCard.typeRef)
                            patternBindings += (wildCard, tvar.origin)

        val res =
            patternBindings.toList.map: (boundSym, origin) =>
                # substitute bounds of pattern bound variables to deal with possible F-bounds
                for (wildCard, param) in patternBindings:
                    boundSym.info := boundSym.info.substParam(param, wildCard.typeRef)
                # also substitute in any GADT bounds
                # e.g. in i22879, replace the `T` in `X <: Iterable[T]` with the pattern bound `T$1`
                ctx.gadtState.replace(origin, boundSym.typeRef)
                boundSym

        # We add the created symbols to GADT constraint here.
        if (res.nonEmpty): ctx.gadtState.addToConstraint(res)
        res

    def variances(tp: Type, pt: Type = WildcardType)(using Context): VarianceMap[TypeVar] =
        """ All occurrences of type vars in `tp` that satisfy predicate
            `include` mapped to their variances (-1/0/1) in both `tp` and
            `pt.finalResultType`, where
            -1 means: only contravariant occurrences
            +1 means: only covariant occurrences
            0 means: mixed or non-variant occurrences

            We need to take the occurrences in `pt` into account because a type
            variable created when typing the current tree might only appear in the
            bounds of a type variable in the expected type, for example when
            `ConstraintHandling#legalBound` creates type variables when approximating
            a bound.

            Note: We intentionally use a relaxed version of variance here,
            where the variance does not change under a prefix of a named type
            (the strict version makes prefixes invariant). This turns out to be
            better for type inference. In a nutshell, if a type variable occurs
            like this:

               (U? >: x.type) # T

            we want to instantiate U to x.type right away. No need to wait further.
        """
        Stats.record("variances")
        val constraint = ctx.typerState.constraint

        object accu extends TypeAccumulator[VarianceMap[TypeVar]]:
            def setVariance(v: Int) = variance := v

            def apply(vmap: VarianceMap[TypeVar], t: Type): VarianceMap[TypeVar] =
                match t:
                case (t: TypeVar) if not t.isInstantiated and accCtx.typerState.constraint.contains(t):
                    vmap.recordLocalVariance(t, variance)
                case _: foldOver(vmap, t)

        def propagate(vmap: VarianceMap[TypeVar]): VarianceMap[TypeVar] =
            """ Include in `vmap` type variables occurring in the constraints of type variables
                already in `vmap`. Specifically:
                 - if `tvar` is covariant in `vmap`, include all variables in its lower bound
                   (because they influence the minimal solution of `tvar`),
                 - if `tvar` is contravariant in `vmap`, include all variables in its upper bound
                   at flipped variances (because they influence the maximal solution of `tvar`),
                 - if `tvar` is nonvariant in `vmap`, include all variables in its upper and lower
                   bounds as non-variant.
                Do this in a fixpoint iteration until `vmap` stabilizes.
            """
            var vmap1 := vmap
            def traverse(tp: Type) = vmap1 := accu(vmap1, tp)
            vmap.underlying.foreachBinding: (tvar, v) =>
                val param = tvar.origin
                match constraint.entry(param):
                case TypeBounds(lo, hi):
                    accu.setVariance(v)
                    if v >= 0:
                        traverse(lo)
                        constraint.lower(param).foreach(p => traverse(constraint.typeVarOfParam(p)))
                    if v <= 0:
                        traverse(hi)
                        constraint.upper(param).foreach(p => traverse(constraint.typeVarOfParam(p)))
                case _: ()
            if (vmap1 == vmap): vmap else: propagate(vmap1)

        propagate(accu(accu(VarianceMap.empty, tp), pt.finalResultType))

    private def derivedOnDealias(tp: Type)(transform: Type => Type)(using Context) =
        """ Run the transformation after dealiasing but return the original type if it was a no-op."""
        val dealiased = tp.dealias
        val transformed = transform(dealiased)
        if transformed `eq` dealiased: tp else: transformed  # return the original type, not the result of dealiasing

    def captureWildcards(tp: Type)(using Context): Type =
        " Replace every top-level occurrence of a wildcard type argument by\n a fresh skolem type. The skolem types are of the form \\$i.CAP, where\n \\$i is a skolem of type `scala.internal.TypeBox`, and `CAP` is its\n type member. See the documentation of `TypeBox` for a rationale why we do this."
        derivedOnDealias(tp):
            case AppliedType(tycon, args) as tp if tp.hasWildcardArg:
                val tparams = tycon.typeParamSymbols

                val args1 =
                    args.zipWithConserve(tparams.map(_.paramInfo.substApprox(tparams, args))):
                        case (TypeBounds(lo, hi), bounds):
                            val skolem =
                                SkolemType(defn.TypeBoxClass.typeRef.appliedTo(lo | bounds.loBound, hi & bounds.hiBound))

                            TypeRef(skolem, defn.TypeBox_CAP)
                        case (arg, _): arg

                if tparams.isEmpty: tp else: tp.derivedAppliedType(tycon, args1)
            case (tp: AndOrType): tp.derivedAndOrType(captureWildcards(tp.tp1), captureWildcards(tp.tp2))
            case (tp: RefinedType): tp.derivedRefinedType(parent = captureWildcards(tp.parent))
            case (tp: RecType): tp.derivedRecType(captureWildcards(tp.parent))
            case (tp: LazyRef): captureWildcards(tp.ref)
            case (tp: AnnotatedType): tp.derivedAnnotatedType(captureWildcards(tp.parent), tp.annot)
            case FlexibleType(hi) as tp: tp.derivedFlexibleType(captureWildcards(hi))
            case _: tp

    def hasCaptureConversionArg(tp: Type)(using Context): Boolean =
        match tp:
        case FlexibleType(hi): hasCaptureConversionArg(hi)
        case (tp: AppliedType): tp.args.exists(_.typeSymbol == defn.TypeBox_CAP)
        case _: False

trait Inferencing:
    val self: Typer
    from Inferencing import *
    from tpd import *

    def interpolateTypeVars(tree: Tree, pt: Type, locked: TypeVars)(using Context): {tree} =
        """ Interpolate undetermined type variables in the widened type of this tree.
            @param tree    the tree whose type is interpolated
            @param pt      the expected result type
            @param locked  the set of type variables of the current typer state that cannot be interpolated
                           at the present time
            Eligible for interpolation are all type variables owned by the current typerstate
            that are not in `locked` and whose `nestingLevel` is `>= ctx.nestingLevel`.
            Type variables occurring co- (respectively, contra-) variantly in the tree type
            or expected type are minimized (respectively, maximized). Non occurring type variables are minimized if they
            have a lower bound different from Nothing, maximized otherwise. Type variables appearing
            non-variantly in the type are left untouched.

            Note that even type variables that do not appear directly in a type, can occur with
            some variance in the type, because of the constraints. E.g if `X` occurs co-variantly in `T`
            and we have a constraint

                Y <: X

            Then `Y` also occurs co-variantly in `T` because it needs to be minimized in order to constrain
            `T` the least. See `variances` for more detail.
        """
        val state = ctx.typerState
        # Note that some variables in `locked` might not be in `state.ownedVars`
        # anymore if they've been garbage-collected, so we can't use
        # `state.ownedVars.size > locked.size` as an early check to avoid computing
        # `qualifying`.

        val ownedVars = state.ownedVars
        if (ownedVars != locked) and not ownedVars.isEmpty:
            val qualifying = (ownedVars -- locked).toList
            if (not qualifying.isEmpty):
                typr.println:
                    i"interpolate {tree}: {tree.tpe.widen} in {state}, pt = {pt}, owned vars = {state.ownedVars.toList}%, %, qualifying = {qualifying.toList}%, %, previous = {locked.toList}%, % / {state.constraint}"
                val resultAlreadyConstrained = tree.isInstanceOf[Apply] or tree.tpe.isInstanceOf[MethodOrPoly]
                if (not resultAlreadyConstrained): constrainResult(tree.symbol, tree.tpe, pt)
                # This is needed because it could establish singleton type upper bounds. See i2998.scala.

                val tp = tree.tpe.widen
                # Avoid interpolating variables occurring in tree's type if typerstate has unreported errors.
                # Reason: The errors might reflect unsatisfiable constraints. In that
                # case interpolating without taking account the constraints risks producing
                # nonsensical types that then in turn produce incomprehensible errors.
                # An example is in neg/i1240.scala. Without the condition in the next code line
                # we get for
                #
                #      val y: List[List[String]] = List(List(1))
                #
                #     i1430.scala:5: error: type mismatch:
                #     found   : Int(1)
                #     required: Nothing
                #     val y: List[List[String]] = List(List(1))
                #                                           ^
                # With the condition, we get the much more sensical:
                #
                #     i1430.scala:5: error: type mismatch:
                #     found   : Int(1)
                #     required: String
                #     val y: List[List[String]] = List(List(1))
                if state.reporter.hasUnreportedErrors: return tree
                instantiateTypeVars(tp, pt, qualifying, tree)
        tree
    end interpolateTypeVars

    def instantiateTypeVars(tp: Type, pt: Type, qualifying: List[TypeVar], tree: Tree = EmptyTree)(using Context): Unit =
        trace(i"instantiateTypeVars({tp}, {pt}, {qualifying}, {tree})", typr):
            val state = ctx.typerState
            def constraint = state.constraint
            val vs = variances(tp, pt)

            type ToInstantiate = List[(TypeVar, Int)]
            """ Values of this type report type variables to instantiate with variance indication:
                  +1  variable appears covariantly, can be instantiated from lower bound
                  -1  variable appears contravariantly, can be instantiated from upper bound
                   0  variable does not appear at all, can be instantiated from either bound
            """

            val toInstantiate: ToInstantiate =
                val buf = new mutable.ListBuffer[(TypeVar, Int)]
                for tvar in qualifying:
                    if not tvar.isInstantiated and constraint.contains(tvar) and tvar.nestingLevel >= ctx.nestingLevel:
                        constrainIfDependentParamRef(tvar, tree)
                        if not tvar.isInstantiated:
                            # isInstantiated needs to be checked again, since previous interpolations could already have
                            # instantiated `tvar` through unification.
                            val v = vs.computedVariance(tvar)
                            if v == None: buf += (tvar, 0)
                            else if v.intValue != 0: buf += (tvar, v.intValue)
                            else:
                                comparing: cmp =>
                                    if not cmp.levelOK(tvar.nestingLevel, ctx.nestingLevel):
                                        # Invariant: The type of a tree whose enclosing scope is level
                                        # N only contains type variables of level <= N.
                                        typr.println:
                                            i"instantiate nonvariant {tvar} of level {tvar.nestingLevel} to a type variable of level <= {ctx.nestingLevel}, {constraint}"
                                        cmp.atLevel(ctx.nestingLevel, tvar.origin)
                                    else: typr.println(i"no interpolation for nonvariant {tvar} in {state}")
                # constrainIfDependentParamRef could also have instantiated tvars added to buf before the check
                buf.filterNot(_._1.isInstantiated).toList
            end toInstantiate

            def typeVarsIn(xs: ToInstantiate): TypeVars = SimpleIdentitySet(xs.iterator.map(_._1))

            def filterByDeps(tvs0: ToInstantiate): ToInstantiate =
                """ Filter list of proposed instantiations so that they don't constrain further
                    the current constraint.
                """
                val excluded = #[ ignore dependencies from other variables that are being instantiated ]# typeVarsIn(tvs0)

                def step(tvs: ToInstantiate): ToInstantiate =
                    match tvs:
                    case ((tvar, v) as hd) :: tvs1 as tvs:
                        def aboveOK = not constraint.dependsOn(tvar, excluded, co = True)
                        def belowOK = not constraint.dependsOn(tvar, excluded, co = False)
                        if v == 0 and not aboveOK: step((tvar, 1) :: tvs1)
                        else if v == 0 and not belowOK: step((tvar, -1) :: tvs1)
                        else if v == -1 and not aboveOK or v == 1 and not belowOK:
                            typr.println:
                                i"drop {tvar}, {v} in {tp}, {pt}, qualifying = {qualifying.toList}, tvs0 = {tvs0.toList}%, %, excluded = {excluded.toList}, {constraint}"
                            step(tvs1)
                        else: #[ no conflict, keep the instantiation proposal ]# tvs.derivedCons(hd, step(tvs1))
                    case Nil: Nil

                val tvs1 = step(tvs0)
                if tvs1 `eq` tvs0: tvs1 else: filterByDeps(tvs1)  # filter again with smaller excluded set
            end filterByDeps

            def doInstantiate(tvs: ToInstantiate): Unit =
                """ Instantiate all type variables in `tvs` in the indicated directions,
                    as described in the doc comment of `ToInstantiate`.
                    If a type variable A is instantiated from below, and there is another
                    type variable B in `buf` that is known to be smaller than A, wait and
                    instantiate all other type variables before trying to instantiate A again.
                    Dually, wait instantiating a type variable from above as long as it has
                    upper bounds in `buf`.

                    This is done to avoid loss of precision when forming unions. An example
                    is in i7558.scala:

                        type Tr[+V1, +O1 <: V1]
                        extension [V2, O2 <: V2](tr: Tr[V2, O2]) def sl: Tr[V2, O2] = ???
                        def as[V3, O3 <: V3](tr: Tr[V3, O3]) : Tr[V3, O3] = tr.sl

                     Here we interpolate at some point V2 and O2 given the constraint

                        V2 >: V3, O2 >: O3, O2 <: V2

                     where O3 and V3 are type refs with O3 <: V3.
                     If we interpolate V2 first to V3 | O2, the widenUnion algorithm will
                     instantiate O2 to V3, leading to the final constraint

                        V2 := V3, O2 := V3

                     But if we instantiate O2 first to O3, and V2 next to V3, we get the
                     more flexible instantiation

                        V2 := V3, O2 := O3
                """
                def tryInstantiate(tvs: ToInstantiate): ToInstantiate =
                    """ Try to instantiate `tvs`, return any suspended type variables"""
                    match tvs:
                    case ((tvar, v) as hd) :: tvs1:
                        val fromBelow = v == 1 or (v == 0 and tvar.hasLowerBound)
                        typr.println:
                            i"interpolate{if v == 0: " non-occurring" else: ""} {tvar} in {state} in {tree}: {tp}, fromBelow = {fromBelow}, {constraint}"
                        if tvar.isInstantiated: tryInstantiate(tvs1)
                        else:
                            val suspend =
                                tvs1.exists: (following, _) =>
                                    if fromBelow: constraint.isLess(following.origin, tvar.origin)
                                    else: constraint.isLess(tvar.origin, following.origin)

                            if suspend:
                                typr.println(i"suspended: {hd}")
                                hd :: tryInstantiate(tvs1)
                            else:
                                tvar.instantiate(fromBelow)
                                tryInstantiate(tvs1)
                    case Nil: Nil

                if tvs.nonEmpty: doInstantiate(tryInstantiate(tvs))
            end doInstantiate

            doInstantiate(filterByDeps(toInstantiate))
    end instantiateTypeVars

    private def constrainIfDependentParamRef(tvar: TypeVar, call: Tree)(using Context): Unit =
        """ If `tvar` represents a parameter of a dependent method type in the current `call`
            approximate it from below with the type of the actual argument. Skolemize that
            type if necessary to make it a Singleton.
        """
        if tvar.origin.paramName.`is`(NameKinds.DepParamName):
            match representedParamRef(tvar.origin):
            case (ref: TermParamRef):
                def findArg(tree: Tree)(using Context): Option[(Tree, Apply)] =
                    match tree:
                    case Apply(fn, args) as app:
                        if fn.tpe.widen `eq` ref.binder:
                            if ref.paramNum < args.length: Some((args(ref.paramNum), app)) else: `None`
                        else: findArg(fn)
                    case TypeApply(fn, _): findArg(fn)
                    case Block(_, expr): findArg(expr)
                    case Inlined(_, _, expr): findArg(expr)
                    case _: `None`

                match findArg(call):
                case Some((arg, app)):
                    var argType := arg.tpe.widenIfUnstable
                    if not argType.isSingleton:
                        argType :=
                            match app.getAttachment(SkolemizedArgs):
                            case Some(mapping):
                                match mapping.get(arg):
                                case Some(SkolemType(at) as sk):
                                    assert(argType `frozen_=:=` at)
                                    sk
                                case _: SkolemType(argType)
                            case _: SkolemType(argType)
                    argType <:< tvar
                case _: ()
            case _: ()
    end constrainIfDependentParamRef

@sharable object ForceDegree:
    """ An enumeration controlling the degree of forcing in "is-fully-defined" checks."""
    class Value(val ifBottom: IfBottom):
        def appliesTo(tv: TypeVar): Boolean = True
        """ Does `tv` need to be instantiated?"""

        def canImprove(tv: TypeVar): Boolean = False
        """ Should we try to improve the computed instance type by replacing bottom types
            with fresh type variables?
        """

        override def toString = s"ForceDegree.Value({ifBottom})"
    end Value

    val none: Value =
        new Value(IfBottom.ok):
            override def appliesTo(tv: TypeVar) = False
            override def toString = "ForceDegree.none"

    val all: Value =
        new Value(IfBottom.ok):
            override def toString = "ForceDegree.all"

    val failBottom: Value =
        new Value(IfBottom.fail):
            override def toString = "ForceDegree.failBottom"

    val flipBottom: Value =
        new Value(IfBottom.flip):
            override def toString = "ForceDegree.flipBottom"
end ForceDegree

enum IfBottom:
    case ok, fail, flip
