# package dotty.tools
# package dotc
# package core
from .Types import *
from .Contexts import *
from .Symbols import *
from .Decorators import *
from .TypeApplications import *
from .util import SimpleIdentitySet, SimpleIdentityMap
from .collection import mutable
from .printing import Printer
from .printing.Texts import *
from .config import Config
from .config.Printers import constr
from .reflect import ClassTag
from .annotation import tailrec
from .annotation.internal import sharable
from .cc import CapturingType
from .cc.CaptureOps import derivedCapturingType
from scala.compiletime import uninitialized

object OrderingConstraint:
    private inline val optimizeReplace = True
    """ If true, use reverse dependencies in `replace` to avoid checking the bounds
        of all parameters in the constraint. This can speed things up, but there are some
        rare corner cases where reverse dependencies miss a parameter. Specifically,
        if a constraint contains a free reference to TypeParam P and afterwards the
        same P is added as a bound variable to the constraint, a backwards link would
        then become necessary at this point but is missing. This causes two CB projects
        to fail when reverse dependencies are checked (parboiled2 and perspective).
        In these rare cases `replace` could behave differently when optimized. However,
        no deviation was found in the two projects. It is not clear what the "right"
        behavior of `replace` should be in these cases. Normally, PolyTypes added
        to constraints are supposed to be fresh, so that would mean that the behavior
        with optimizeReplace = true would be correct. But the previous behavior without
        reverse dependency checking corresponds to `optimizeReplace = false`. This behavior
        makes sense if we assume that the added polytype was simply added too late, so we
        want to establish the link between newly bound variable and pre-existing reference.
    """

    private type ArrayValuedMap[T] = SimpleIdentityMap[TypeLambda, Array[T]]

    private type ParamBounds = ArrayValuedMap[Type]
    """ The type of `OrderingConstraint#boundsMap`"""

    private type ParamOrdering = ArrayValuedMap[List[TypeParamRef]]
    """ The type of `OrderingConstraint#lowerMap`, `OrderingConstraint#upperMap`"""

    private abstract class ConstraintLens[T <: AnyRef: ClassTag]:
        """ A lens for updating a single entry array in one of the three constraint maps"""
        def entries(c: OrderingConstraint, poly: TypeLambda): Array[T] | Null
        def updateEntries(c: OrderingConstraint, poly: TypeLambda, entries: Array[T])(using Context): OrderingConstraint
        def initial: T

        def apply(c: OrderingConstraint, poly: TypeLambda, idx: Int): T =
            es = entries(c, poly)
            if (es == None): initial else: es(idx)

        def update(prev: OrderingConstraint, current: OrderingConstraint, poly: TypeLambda, idx: Int, entry: T)(using Context): OrderingConstraint =
            """ The `current` constraint but with the entry for `param` updated to `entry`.
                `current` is used linearly. If it is different from `prev` then `current` is
                known to be dead after the call. Hence it is OK to update destructively
                parts of `current` which are not shared by `prev`.
            """
            var es := entries(current, poly)
            # TODO: investigate why flow typing is not working on `es`
            if (es != None and (es.nn(idx) `eq` entry)): current
            else:
                result =
                    if (es == None):
                        es := Array.fill(poly.paramNames.length)(initial)
                        updateEntries(current, poly, es.nn)
                    else:
                        prev_es = entries(prev, poly)
                        if (prev_es == None or (es.nn `ne` prev_es)): current  # can re-use existing entries array.
                        else:
                            es := es.nn.clone
                            updateEntries(current, poly, es.nn)

                es.nn(idx) := entry
                result

        def update(prev: OrderingConstraint, current: OrderingConstraint, param: TypeParamRef, entry: T)(using Context): OrderingConstraint =
            update(prev, current, param.binder, param.paramNum, entry)

        def map(prev: OrderingConstraint, current: OrderingConstraint, poly: TypeLambda, idx: Int, f: T => T)(using Context): OrderingConstraint =
            update(prev, current, poly, idx, f(apply(current, poly, idx)))

        def map(prev: OrderingConstraint, current: OrderingConstraint, param: TypeParamRef, f: T => T)(using Context): OrderingConstraint =
            map(prev, current, param.binder, param.paramNum, f)

    private val boundsLens: ConstraintLens[Type] =
        new ConstraintLens[Type]:
            def entries(c: OrderingConstraint, poly: TypeLambda): Array[Type] | Null = c.boundsMap(poly)

            def updateEntries(c: OrderingConstraint, poly: TypeLambda, entries: Array[Type])(using Context): OrderingConstraint =
                c.newConstraint(boundsMap = c.boundsMap.updated(poly, entries))

            def initial = NoType

    private val lowerLens: ConstraintLens[List[TypeParamRef]] =
        new ConstraintLens[List[TypeParamRef]]:
            def entries(c: OrderingConstraint, poly: TypeLambda): Array[List[TypeParamRef]] | Null =
                c.lowerMap(poly)

            def updateEntries(c: OrderingConstraint, poly: TypeLambda, entries: Array[List[TypeParamRef]])(using Context): OrderingConstraint =
                c.newConstraint(lowerMap = c.lowerMap.updated(poly, entries))

            def initial = Nil

    private val upperLens: ConstraintLens[List[TypeParamRef]] =
        new ConstraintLens[List[TypeParamRef]]:
            def entries(c: OrderingConstraint, poly: TypeLambda): Array[List[TypeParamRef]] | Null =
                c.upperMap(poly)

            def updateEntries(c: OrderingConstraint, poly: TypeLambda, entries: Array[List[TypeParamRef]])(using Context): OrderingConstraint =
                c.newConstraint(upperMap = c.upperMap.updated(poly, entries))

            def initial = Nil

    @sharable val empty =
        new OrderingConstraint(
            SimpleIdentityMap.empty,
            SimpleIdentityMap.empty,
            SimpleIdentityMap.empty,
            SimpleIdentitySet.empty
        )

from .OrderingConstraint import *

open class OrderingConstraint(private val boundsMap: ParamBounds, private val lowerMap: ParamOrdering, private val upperMap: ParamOrdering, private val hardVars: TypeVars) extends Constraint:
    """ Constraint over undetermined type parameters that keeps separate maps to
        reflect parameter orderings.
        @param boundsMap a map from TypeLambda to arrays.
                     Each array contains twice the number of entries as there a type parameters
                     in the TypeLambda. The first half of the array contains the type bounds that constrain the
                     lambda's type parameters. The second half might contain type variables that
                     track the corresponding parameters, or is left empty (filled with nulls).
                     An instantiated type parameter is represented by having its instance type in
                     the corresponding array entry. The dual use of arrays for poly params
                     and typevars is to save space and hopefully gain some speed.

        @param lowerMap a map from TypeLambdas to arrays. Each array entry corresponds
                     to a parameter P of the type lambda; it contains all constrained parameters
                     Q that are known to be smaller than P, i.e. Q <: P.
        @param upperMap a map from TypeLambdas to arrays. Each array entry corresponds
                     to a parameter P of the type lambda; it contains all constrained parameters
                     Q that are known to be greater than P, i.e. P <: Q.
        @param hardVars a set of type variables that are marked as hard and therefore will not
                     undergo a `widenUnion` when instantiated to their lower bound.
    """
    private val thisConstraint: {self} = self
    from .UnificationDirection import *
    type This = OrderingConstraint

    private def newConstraint(boundsMap: ParamBounds = self.boundsMap, lowerMap: ParamOrdering = self.lowerMap, upperMap: ParamOrdering = self.upperMap, hardVars: TypeVars = self.hardVars)(using Context): OrderingConstraint =
        """ A new constraint with given maps and given set of hard typevars"""
        if boundsMap.isEmpty and lowerMap.isEmpty and upperMap.isEmpty: empty
        else:
            result = new OrderingConstraint(boundsMap, lowerMap, upperMap, hardVars)
            if ctx.run != None: ctx.run.nn.recordConstraintSize(result, result.boundsMap.size)
            result.coDeps := self.coDeps
            result.contraDeps := self.contraDeps
            result

    # ----------- Basic indices --------------------------------------------------

    private def paramCount(entries: Array[Type]) = entries.length >> 1
    """ The number of type parameters in the given entry array"""

    private def typeVar(entries: Array[Type], n: Int): Type | Null =
        """ The type variable corresponding to parameter numbered `n`, null if none was created"""
        entries(paramCount(entries) + n)

    open def entry(param: TypeParamRef): Type =
        """ The `boundsMap` entry corresponding to `param`"""
        entries = boundsMap(param.binder)
        if (entries == None): NoType else: entries(param.paramNum)

    # ----------- Contains tests --------------------------------------------------

    open def contains(pt: TypeLambda): Boolean = boundsMap(pt) != None

    open def contains(param: TypeParamRef): Boolean =
        entries = boundsMap(param.binder)
        entries != None and isBounds(entries(param.paramNum))

    open def contains(tvar: TypeVar): Boolean =
        origin = tvar.origin
        entries = boundsMap(origin.binder)
        pnum = origin.paramNum
        entries != None and isBounds(entries(pnum)) and (typeVar(entries, pnum) `eq` tvar)

    # ---------- Dependency handling ----------------------------------------------

    open def lower(param: TypeParamRef): List[TypeParamRef] =
        lowerLens(self, param.binder, param.paramNum)

    open def upper(param: TypeParamRef): List[TypeParamRef] =
        upperLens(self, param.binder, param.paramNum)

    open def minLower(param: TypeParamRef): List[TypeParamRef] =
        all = lower(param)
        all.filterNot(p => all.exists(isLess(p, _)))

    open def minUpper(param: TypeParamRef): List[TypeParamRef] =
        all = upper(param)
        all.filterNot(p => all.exists(isLess(_, p)))

    open def exclusiveLower(param: TypeParamRef, butNot: TypeParamRef): List[TypeParamRef] =
        lower(param).filterNot(isLess(_, butNot))

    open def exclusiveUpper(param: TypeParamRef, butNot: TypeParamRef): List[TypeParamRef] =
        upper(param).filterNot(isLess(butNot, _))

    open def bounds(param: TypeParamRef)(using Context): TypeBounds =
        e = entry(param)
        if (e.exists): e.bounds else: param.binder.paramInfos(param.paramNum)

    # ---------- Info related to TypeParamRefs -------------------------------------------

    open def isLess(param1: TypeParamRef, param2: TypeParamRef): Boolean =
        upper(param1).contains(param2)

    open def nonParamBounds(param: TypeParamRef)(using Context): TypeBounds = entry(param).bounds

    open def typeVarOfParam(param: TypeParamRef): Type =
        entries = boundsMap(param.binder)
        if entries == None: NoType
        else:
            tvar = typeVar(entries, param.paramNum)
            if tvar == None: NoType else: tvar

    # ------------- Type parameter dependencies ----------------------------------------

    private type ReverseDeps = SimpleIdentityMap[TypeParamRef, SimpleIdentitySet[TypeParamRef]]

    private var coDeps: ReverseDeps := SimpleIdentityMap.empty
    """ A map that associates type parameters of this constraint with all other type
        parameters that refer to them in their bounds covariantly, such that, if the
        type parameter is instantiated to a larger type, the constraint would be narrowed
        (i.e. solution set changes other than simply being made larger).
    """

    private var contraDeps: ReverseDeps := SimpleIdentityMap.empty
    """ A map that associates type parameters of this constraint with all other type
        parameters that refer to them in their bounds contravariantly, such that, if the
        type parameter is instantiated to a smaller type, the constraint would be narrowed.
        (i.e. solution set changes other than simply being made smaller).
    """

    extension (deps: ReverseDeps):
        open def at(param: TypeParamRef): SimpleIdentitySet[TypeParamRef] =
            """ Null-safe indexing"""
            result = deps(param)
            if None == result: SimpleIdentitySet.empty else: result  # swapped operand order important since `==` is overloaded in `SimpleIdentitySet`

    override open def dependsOn(tv: TypeVar, `except`: TypeVars, co: Boolean)(using Context): Boolean =
        def origin(tv: TypeVar) =
            assert(not instType(tv).exists)
            tv.origin

        param = origin(tv)
        excluded = `except`.map(origin)
        val qualifies: TypeParamRef => Boolean = not excluded.contains(_)

        def test(deps: ReverseDeps, lens: ConstraintLens[List[TypeParamRef]]) =
            deps.at(param).exists(qualifies)
            or lens(self, tv.origin.binder, tv.origin.paramNum).exists(qualifies)

        if co: test(coDeps, upperLens) else: test(contraDeps, lowerLens)

    private trait ConstraintAwareTraversal[T] extends TypeAccumulator[T]:
        """ Modify traversals in two respects:
             - when encountering an application C[Ts], where C is a type variable or parameter
               that has an instantiation in this constraint, assume the type parameters of
               the instantiation instead of the type parameters of C when traversing the
               arguments Ts. That can make a difference for the variance in which an argument
               is traversed. Example constraint:

                   constrained types: C[X], A
                   A >: C[B]
                   C := Option

               Here, B is traversed with variance +1 instead of 0. Test case: pos/t3152.scala

             - When typing a prefx, don't avoid negative variances. This matters only for the
               corner case where a parameter is instantiated to Nothing (see comment in
               TypeAccumulator#applyToPrefix). When determining instantiation directions in
               interpolations (which is what dependency variances are for), it can be ignored.
        """
        #[protected]# def hasBounds(param: TypeParamRef): Boolean = entry(param).isInstanceOf[TypeBounds]
        """ Does `param` have bounds in the current constraint?"""

        override def tyconTypeParams(tp: AppliedType)(using Context): List[ParamInfo] =
            def tparams(tycon: Type): List[ParamInfo] =
                match tycon:
                case (tycon: TypeVar) if not tycon.isPermanentlyInstantiated: tparams(tycon.origin)
                case (tycon: TypeParamRef) if not hasBounds(tycon):
                    entryParams = entry(tycon).typeParams
                    if entryParams.nonEmpty: entryParams else: tp.tyconTypeParams
                case _: tp.tyconTypeParams

            tparams(tp.tycon)

        override def applyToPrefix(x: T, tp: NamedType): T = self(x, tp.prefix)
    end ConstraintAwareTraversal

    private class Adjuster(srcParam: TypeParamRef, ignoreBinding: TypeParamRef | Null)(using Context) extends TypeTraverser, ConstraintAwareTraversal[Unit]:
        """ A type traverser that adjust dependencies originating from a given type
            @param ignoreBinding  if not null, a parameter that is assumed to be still uninstantiated.
                                  This is necessary to handle replacements.
        """
        var add: Boolean := compiletime.uninitialized
        val seen = mutable.Set.empty[LazyRef]

        override #[protected]# def hasBounds(param: TypeParamRef) =
            (param `eq` ignoreBinding) or super.hasBounds(param)

        def update(deps: ReverseDeps, referenced: TypeParamRef): ReverseDeps =
            prev = deps.at(referenced)
            newSet = if add: prev + srcParam else: prev - srcParam
            if newSet.isEmpty: deps.remove(referenced) else: deps.updated(referenced, newSet)

        def traverse(t: Type) =
            ctx.handleRecursive("adjust", t):
                match t:
                case (param: TypeParamRef):
                    if hasBounds(param):
                        if variance >= 0: coDeps := update(coDeps, param)
                        if variance <= 0: contraDeps := update(contraDeps, param)
                    else: traverse(entry(param))
                case (tp: LazyRef):
                    if not seen.contains(tp):
                        seen += tp
                        traverse(tp.ref)
                case _: traverseChildren(t)
    end Adjuster

    open def adjustDeps(entry: Type | Null, prevEntry: Type | Null, srcParam: TypeParamRef, ignoreBinding: TypeParamRef | Null = None)(using Context): {self} =
        """ Adjust dependencies to account for the delta of previous entry `prevEntry`
            and the new bound `entry` for the type parameter `srcParam`.
        """
        adjuster = new Adjuster(srcParam, ignoreBinding)

        def adjustReferenced(bound: Type, isLower: Boolean, add: Boolean) =
            """ Adjust reverse dependencies of all type parameters referenced by `bound`
                @param  isLower `bound` is a lower bound
                @param  add     if true, add referenced variables to dependencies, otherwise drop them.
            """
            adjuster.variance := if isLower: 1 else: -1
            adjuster.add := add
            adjuster.seen.clear()
            adjuster.traverse(bound)

        def adjustDelta(bound: Type, prevBound: Type, isLower: Boolean, baseCase: => Boolean): Boolean =
            """ Use an optimized strategy to adjust dependencies to account for the delta
                of previous bound `prevBound` and new bound `bound`: If `prevBound` is some
                and/or prefix of `bound`, and `baseCase` is true, just add the new parts of `bound`.
                @param  isLower `bound` and `prevBound` are lower bounds
                @return true iff the delta strategy succeeded, false if it failed in which case
                        the constraint is left unchanged.
            """
            if bound `eq` prevBound: baseCase
            else:
                match bound:
                case (bound: AndOrType):
                    adjustDelta(bound.tp1, prevBound, isLower, baseCase) and:
                        adjustReferenced(bound.tp2, isLower, add = True)
                        True
                case _: False

        def adjustBounds(bounds: TypeBounds, add: Boolean) =
            """ Add or remove dependencies referenced in `bounds`.
                @param add   if true, dependencies are added, otherwise they are removed
            """
            adjustReferenced(bounds.lo, isLower = True, add)
            adjustReferenced(bounds.hi, isLower = False, add)

        match entry:
        case TypeBounds(lo, hi) as entry:
            match prevEntry:
            case TypeBounds(plo, phi) as prevEntry:
                if not adjustDelta(lo, plo, isLower = True, adjustDelta(hi, phi, isLower = False, True)):
                    adjustBounds(prevEntry, add = False)
                    adjustBounds(entry, add = True)
            case _: adjustBounds(entry, add = True)
        case _:
            match prevEntry:
            case (prevEntry: TypeBounds): adjustBounds(prevEntry, add = False)
            case _: ()
            dropDeps(srcParam)  # srcParam is instantiated, so its dependencies can be dropped
        self
    end adjustDeps

    open def adjustDeps(poly: TypeLambda, entries: Array[Type], add: Boolean)(using Context): {self} =
        """ Adjust dependencies to account for adding or dropping all `entries` associated
            with `poly`.
            @param add   if true, entries is added, otherwise it is dropped
        """
        for n in 0 `until` paramCount(entries):
            if add: adjustDeps(entries(n), NoType, poly.paramRefs(n))
            else: adjustDeps(NoType, entries(n), poly.paramRefs(n))
        self

    open def dropDeps(param: TypeParamRef)(using Context): Unit =
        """ Remove all reverse dependencies of `param`"""
        coDeps := coDeps.remove(param)
        contraDeps := contraDeps.remove(param)

    open def depsToString(using Context): String =
        """ A string representing the two dependency maps"""
        def depsStr(deps: ReverseDeps): String =
            def depStr(param: TypeParamRef) = i"{param} --> {deps.at(param).toList}%, %"
            if deps.isEmpty: "" else: i"\n     {deps.toList.map((k, v) => depStr(k))}%\n     %"

        i" co-deps:{depsStr(coDeps)}\n contra-deps:{depsStr(contraDeps)}\n"

    # ---------- Adding TypeLambdas --------------------------------------------------

    private def stripParams(tp: Type, todos: mutable.ListBuffer[(OrderingConstraint, TypeParamRef) => OrderingConstraint], isUpper: Boolean)(using Context): Type =
        """ The bound type `tp` without constrained parameters which are clearly
            dependent. A parameter in an upper bound is clearly dependent if it appears
            in a hole of a context H given by:

                H = []
                    H & T
                    T & H

            (the idea is that a parameter P in a H context is guaranteed to be a supertype of the
             bounded parameter.)
            Analogously, a parameter in a lower bound is clearly dependent if it appears
            in a hole of a context H given by:

                L = []
                    L | T
                    T | L

            "Clearly dependent" is not synonymous with "dependent" in the sense
            it is defined in `dependentParams`. Dependent parameters are handled
            in `updateEntry`. The idea of stripping off clearly dependent parameters
            and to handle them separately is for efficiency, so that type expressions
            used as bounds become smaller.

            TODO: try to do without stripping? It would mean it is more efficient
            to pull out full bounds from a constraint.

            @param isUpper   If true, `bound` is an upper bound, else a lower bound.
        """
        match tp:
        case (param: TypeParamRef) if contains(param):
            todos += (if isUpper: order(_, _, param) else: order(_, param, _))
            NoType
        case (tp: TypeBounds):
            lo1 = stripParams(tp.lo, todos, not isUpper).orElse(defn.NothingType)
            hi1 = stripParams(tp.hi, todos, isUpper).orElse(tp.topType)
            tp.derivedTypeBounds(lo1, hi1)
        case (tp: AndType) if isUpper:
            tp1 = stripParams(tp.tp1, todos, isUpper)
            tp2 = stripParams(tp.tp2, todos, isUpper)
            if (tp1.exists): if (tp2.exists): tp.derivedAndType(tp1, tp2) else: tp1 else: tp2
        case (tp: OrType) if not isUpper:
            tp1 = stripParams(tp.tp1, todos, isUpper)
            tp2 = stripParams(tp.tp2, todos, isUpper)
            if (tp1.exists): if (tp2.exists): tp.derivedOrType(tp1, tp2) else: tp1 else: tp2
        case _: tp

    open def add(poly: TypeLambda, tvars: List[TypeVar])(using Context): This =
        assert(not contains(poly))
        nparams = poly.paramNames.length
        entries1 = new Array[Type](nparams * 2)
        poly.paramInfos.copyToArray(entries1, 0)
        tvars.copyToArray(entries1, nparams)
        newConstraint(boundsMap = self.boundsMap.updated(poly, entries1)).init(poly)

    private def init(poly: TypeLambda)(using Context): This =
        """ Split dependent parameters off the bounds for parameters in `poly`.
            Update all bounds to be normalized and update ordering to account for
            dependent parameters.
        """
        var current := self
        todos = new mutable.ListBuffer[(OrderingConstraint, TypeParamRef) => OrderingConstraint]
        var i := 0
        dropWildcards = AvoidWildcardsMap()
        while (i < poly.paramNames.length):
            param = poly.paramRefs(i)
            bounds = dropWildcards(nonParamBounds(param))
            stripped = stripParams(bounds, todos, isUpper = True)
            current := boundsLens.update(self, current, param, stripped)
            while todos.nonEmpty:
                current := todos.head(current, param)
                todos.dropInPlace(1)
            i += 1
        current.adjustDeps(poly, current.boundsMap(poly).nn, add = True).checkWellFormed()

    # ---------- Updates ------------------------------------------------------------

    open def validBoundFor(param: TypeParamRef, bound: Type, isUpper: Boolean)(using Context): Type =
        def recur(tp: Type): Type =
            match tp:
            case (tp: AndOrType):
                r1 = recur(tp.tp1)
                r2 = recur(tp.tp2)
                if (r1 `eq` tp.tp1) and (r2 `eq` tp.tp2): tp
                else:
                    tp.matchWith:
                        case (tp: OrType): TypeComparer.lub(r1, r2, isSoft = tp.isSoft)
                        case _: r1 & r2
            case (tp: TypeParamRef):
                if tp `eq` param: if isUpper: defn.AnyType else: defn.NothingType
                else:
                    match entry(tp):
                    case NoType: tp
                    case TypeBounds(lo, hi): if lo `eq` hi: recur(lo) else: tp
                    case inst: recur(inst)
            case (tp: TypeVar):
                underlying1 = recur(tp.underlying)
                if underlying1 `ne` tp.underlying: underlying1 else: tp
            case CapturingType(parent, refs): tp.derivedCapturingType(recur(parent), refs)
            case FlexibleType(hi) as tp: tp.derivedFlexibleType(recur(hi))
            case (tp: AnnotatedType): tp.derivedAnnotatedType(recur(tp.parent), tp.annot)
            case _:
                tp1 = tp.dealiasKeepAnnots
                if tp1 `ne` tp:
                    tp2 = recur(tp1)
                    if tp2 `ne` tp1: tp2 else: tp
                else: tp

        recur(bound)
    end validBoundFor

    open def validBoundsFor(param: TypeParamRef, bounds: TypeBounds)(using Context): Type =
        bounds.derivedTypeBounds(
            validBoundFor(param, bounds.lo, isUpper = False),
            validBoundFor(param, bounds.hi, isUpper = True)
        )

    open def order(current: This, param1: TypeParamRef, param2: TypeParamRef, direction: UnificationDirection = NoUnification)(using Context): This =
        """ Add the fact `param1 <: param2` to the constraint `current` and propagate
            `<:<` relationships between parameters ("edges") but not bounds.
        """
        # /!\ Careful here: we're adding constraints on `current`, not `this`, so
        # think twice when using an instance method! We only need to pass `this` as
        # the `prev` argument in methods on `ConstraintLens`.
        # TODO: Refactor this code to take `prev` as a parameter and add
        # constraints on `this` instead?
        if param1 == param2 or current.isLess(param1, param2): current
        else:
            assert(current.contains(param1), i"{param1}")
            assert(current.contains(param2), i"{param2}")
            unifying = direction != NoUnification

            newUpper =
                up = current.exclusiveUpper(param2, param1)
                if unifying:
                    # Since param2 <:< param1 already holds now, filter out param1 to avoid adding
                    #   duplicated orderings.
                    filtered = up.filterNot(_ `eq` param1)
                    # Only add bounds for param2 if it will be kept in the constraint after unification.
                    if direction == KeepParam2: param2 :: filtered else: filtered
                else: param2 :: up

            newLower =
                lower = current.exclusiveLower(param1, param2)
                if unifying:
                    # Similarly, filter out param2 from lowerly-ordered parameters
                    #   to avoid duplicated orderings.
                    filtered = lower.filterNot(_ `eq` param2)
                    # Only add bounds for param1 if it will be kept in the constraint after unification.
                    if direction == KeepParam1: param1 :: filtered else: filtered
                else: param1 :: lower

            current1 = newLower.foldLeft(current)(upperLens.map(self, _, _, newUpper ::: _))
            current2 = newUpper.foldLeft(current1)(lowerLens.map(self, _, _, newLower ::: _))
            current2
    end order

    private def dependentParams(tp: Type, isUpper: Boolean)(using Context): List[TypeParamRef] =
        """ The list of parameters P such that, for a fresh type parameter Q:

              Q <: tp  implies  Q <: P      and isUpper = true, or
              tp <: Q  implies  P <: Q      and isUpper = false
        """
        match tp:
        case (param: TypeParamRef) if contains(param):
            param :: (if (isUpper): upper(param) else: lower(param))
        case (tp: AndType) if isUpper:
            dependentParams(tp.tp1, isUpper).setUnion(dependentParams(tp.tp2, isUpper))
        case (tp: OrType) if not isUpper:
            dependentParams(tp.tp1, isUpper).intersect(dependentParams(tp.tp2, isUpper))
        case EtaExpansion(tycon): dependentParams(tycon, isUpper)
        case _: Nil

    private def updateEntry(current: This, param: TypeParamRef, newEntry: Type)(using Context): This =
        if Config.checkNoWildcardsInConstraint: assert(not newEntry.containsWildcardTypes)
        oldEntry = current.entry(param)

        var current1 :=
            boundsLens.update(self, current, param, newEntry).adjustDeps(newEntry, oldEntry, param)

        match newEntry:
        case TypeBounds(lo, hi):
            for p in dependentParams(lo, isUpper = False): current1 := order(current1, p, param)
            for p in dependentParams(hi, isUpper = True): current1 := order(current1, param, p)
        case _: ()
        current1

    open def updateEntry(param: TypeParamRef, tp: Type)(using Context): This =
        updateEntry(self, param, tp).checkWellFormed()

    open def addLess(param1: TypeParamRef, param2: TypeParamRef, direction: UnificationDirection)(using Context): This =
        order(self, param1, param2, direction).checkWellFormed()

    # ---------- Replacements and Removals -------------------------------------

    open def replace(param: TypeParamRef, tp: Type)(using Context): OrderingConstraint =
        """ A new constraint which is derived from this constraint by removing
            the type parameter `param` from the domain and replacing all top-level occurrences
            of the parameter elsewhere in the constraint by type `tp`.
        """
        replacement = tp.dealiasKeepAnnots.stripTypeVar
        if param == replacement: self.checkWellFormed()
        else:
            assert(replacement.isValueTypeOrLambda)
            replacedTypeVar = typeVarOfParam(param)

            #println(i"replace $param with $replacement in $this")

            def mapReplacedTypeVarTo(to: Type) =
                new TypeMap:
                    override def apply(t: Type): Type = if (t `eq` replacedTypeVar) and t.exists: to else: mapOver(t)

            coDepsOfParam = coDeps.at(param)
            contraDepsOfParam = contraDeps.at(param)
            var current := updateEntry(self, param, replacement)
            # Need to update param early to avoid infinite recursion on instantiation.
            # See i16311.scala for a test case. On the other hand, for the purposes of
            # dependency adjustment, we need to pretend that `param` is still unbound.
            # We achieve that by passing a `ignoreBinding = param` to `adjustDeps` below.

            def removeParamFrom(ps: List[TypeParamRef]) = ps.filterConserve(param `ne` _)
            for lo in lower(param): current := upperLens.map(self, current, lo, removeParamFrom)
            for hi in upper(param): current := lowerLens.map(self, current, hi, removeParamFrom)

            def replaceParamIn(other: TypeParamRef) =
                oldEntry = current.entry(other)

                newEntry =
                    match oldEntry.substParam(param, replacement):
                    case (tp: TypeBounds): current.validBoundsFor(other, tp)
                    case tp: tp

                current := boundsLens.update(self, current, other, newEntry)
                var oldDepEntry := oldEntry
                var newDepEntry := newEntry
                match replacedTypeVar:
                case (tvar: TypeVar):  # `isInstantiated` would use ctx.typerState.constraint rather than the current constraint
                    if tvar.isPermanentlyInstantiated:
                        # If the type variable has been instantiated, we need to forget about
                        # the instantiation for old dependencies.
                        # I.e. to find out what the old entry was, we should not follow
                        # the newly instantiated type variable but assume the type variable's origin `param`.
                        # An example where this happens is if `replace` is called from TypeVar's `instantiateWith`.
                        oldDepEntry := mapReplacedTypeVarTo(param)(oldDepEntry)
                    else:
                        # If the type variable has not been instantiated, we need to replace references to it
                        # in the new entry by `replacement`. Otherwise we would get stuck in an uninstantiated
                        # type variable.
                        # An example where this happens is if `replace` is called from unify.
                        newDepEntry := mapReplacedTypeVarTo(replacement)(newDepEntry)
                case _: ()
                if oldDepEntry `ne` newDepEntry:
                    current.adjustDeps(newDepEntry, oldDepEntry, other, ignoreBinding = param)
            end replaceParamIn

            if optimizeReplace:
                current.foreachParam: (p, i) =>
                    other = p.paramRefs(i)
                    match entry(other):
                    case (_: TypeBounds):
                        if coDepsOfParam.contains(other) or contraDepsOfParam.contains(other): replaceParamIn(other)
                    case _: replaceParamIn(other)
            else:
                current.foreachParam: (p, i) =>
                    other = p.paramRefs(i)
                    if other != param: replaceParamIn(other)
            if isRemovable(param.binder): current := current.remove(param.binder)
            current.dropDeps(param)
            match replacedTypeVar:
            case (replacedTypeVar: TypeVar) if isHard(replacedTypeVar):
                current := current.hardenTypeVars(replacement)
            case _: ()
            current.checkWellFormed()
    end replace

    open def hardenTypeVars(tp: Type)(using Context): OrderingConstraint =
        match tp.dealiasKeepRefiningAnnots:
        case (tp: TypeVar) if contains(tp.origin): withHard(tp)
        case (tp: TypeParamRef) if contains(tp): hardenTypeVars(typeVarOfParam(tp))
        case (tp: AndOrType): hardenTypeVars(tp.tp1).hardenTypeVars(tp.tp2)
        case FlexibleType(hi): hardenTypeVars(hi)
        case _: self

    open def remove(pt: TypeLambda)(using Context): This =
        def removeFromOrdering(po: ParamOrdering) =
            def removeFromBoundss(key: TypeLambda, bndss: Array[List[TypeParamRef]]): Array[List[TypeParamRef]] =
                bndss1 = bndss.map(_.filterConserve(_.binder `ne` pt))
                if (bndss.corresponds(bndss1)(_ `eq` _)): bndss else: bndss1

            po.remove(pt).mapValuesNow(removeFromBoundss)

        hardVars1 = pt.paramRefs.foldLeft(hardVars)((hvs, param) => hvs - typeVarOfParam(param))
        newConstraint(boundsMap.remove(pt), removeFromOrdering(lowerMap), removeFromOrdering(upperMap), hardVars1).adjustDeps(pt, boundsMap(pt).nn, add = False).checkWellFormed()

    open def isRemovable(pt: TypeLambda): Boolean =
        entries = boundsMap(pt).nn

        @tailrec def allRemovable(last: Int): Boolean =
            if (last < 0): True
            else:
                match typeVar(entries, last):
                case (tv: TypeVar): tv.isPermanentlyInstantiated and allRemovable(last - 1)
                case _: False

        allRemovable(paramCount(entries) - 1)

    # ----------- Joins -----------------------------------------------------

    # Since TypeVars are allocated in bulk for each type lambda, we only have
    # to check the first one to find out if some of them are different.
    open def hasConflictingTypeVarsFor(tl: TypeLambda, that: Constraint): Boolean =
        contains(tl) and that.contains(tl)
        and (self.typeVarOfParam(tl.paramRefs(0)) `ne` that.typeVarOfParam(tl.paramRefs(0)))

    open def subst(`from`: TypeLambda, to: TypeLambda)(using Context): OrderingConstraint =
        def swapKey[T](m: ArrayValuedMap[T]) =
            info = m(`from`)
            if info == None: m else: m.remove(`from`).updated(to, info)

        var current := newConstraint(swapKey(boundsMap), swapKey(lowerMap), swapKey(upperMap))
        def subst[T <: Type](x: T): T = x.subst(`from`, to).asInstanceOf[T]
        current.foreachParam: (p, i) =>
            current := boundsLens.map(self, current, p, i, subst)
            current := lowerLens.map(self, current, p, i, _.map(subst))
            current := upperLens.map(self, current, p, i, _.map(subst))
        constr.println(i"renamed {self} to {current}")
        current.checkWellFormed()

    open def isHard(tv: TypeVar) = hardVars.contains(tv)
    open def withHard(tv: TypeVar)(using Context) = newConstraint(hardVars = self.hardVars + tv)

    open def instType(tvar: TypeVar): Type =
        match entry(tvar.origin):
        case (_: TypeBounds): NoType
        case (tp: TypeParamRef): typeVarOfParam(tp).orElse(tp)
        case tp: tp

    open def ensureFresh(tl: TypeLambda)(using Context): TypeLambda =
        if (contains(tl)):
            var paramInfos := tl.paramInfos
            if (tl.isInstanceOf[HKLambda]):
                # HKLambdas are hash-consed, need to create an artificial difference by adding
                # a LazyRef to a bound.
                val TypeBounds(lo, hi) :: pinfos1 = (tl.paramInfos: @unchecked)
                paramInfos := TypeBounds(lo, LazyRef.of(hi)) :: pinfos1
            ensureFresh(tl.newLikeThis(tl.paramNames, paramInfos, tl.resultType))
        else: tl

    open def checkConsistentVars()(using Context): Unit =
        for param in domainParams:
            match typeVarOfParam(param):
            case (tvar: TypeVar): assert(tvar.origin == param, i"mismatch {tvar}, {param}")
            case _: ()

    open def occursAtToplevel(param: TypeParamRef, inst: Type)(using Context): Boolean =
        def occurs(tp: Type)(using Context): Boolean =
            match tp:
            case (tp: AndOrType): occurs(tp.tp1) or occurs(tp.tp2)
            case (tp: TypeParamRef):
                (tp `eq` param) or entry(tp).matchWith:
                    case NoType: False
                    case TypeBounds(lo, hi): (lo `eq` hi) and occurs(lo)
                    case inst: occurs(inst)
            case (tp: TypeVar): occurs(tp.underlying)
            case TypeBounds(lo, hi): occurs(lo) or occurs(hi)
            case _:
                tp1 = tp.dealias
                (tp1 `ne` tp) and occurs(tp1)

        occurs(inst)
    end occursAtToplevel

    # ---------- Exploration --------------------------------------------------------

    open def domainLambdas: List[TypeLambda] = boundsMap.keys

    open def domainParams: List[TypeParamRef] =
        [poly.paramRefs(n) for (poly, entries) in boundsMap.toList for n in 0 `until` paramCount(entries) if entries(n).exists]

    open def forallParams(p: TypeParamRef => Boolean): Boolean =
        boundsMap.forallBinding: (poly, entries) =>
            not 0.until(paramCount(entries)).exists(i => isBounds(entries(i)) and not p(poly.paramRefs(i)))

    open def foreachParam(p: (TypeLambda, Int) => Unit): Unit =
        boundsMap.foreachBinding((poly, entries) => 0.until(poly.paramNames.length).foreach(p(poly, _)))

    open def foreachTypeVar(op: TypeVar => Unit): Unit =
        boundsMap.foreachBinding: (poly, entries) =>
            var i := 0
            limit = paramCount(entries)
            while i < limit:
                match typeVar(entries, i):
                case (tv: TypeVar) if not tv.isPermanentlyInstantiated: op(tv)
                case _: ()
                i += 1

    private var myUninstVars: mutable.ArrayBuffer[TypeVar] | Null := None

    open def uninstVars: collection.Seq[TypeVar] =
        """ The uninstantiated typevars of this constraint"""
        match myUninstVars:
        case (uv: mutable.ArrayBuffer[TypeVar]) if not uv.exists(_.isPermanentlyInstantiated): uv
        case _:
            res = new mutable.ArrayBuffer[TypeVar]
            myUninstVars := res
            boundsMap.foreachBinding: (poly, entries) =>
                for i in 0 `until` paramCount(entries):
                    match typeVar(entries, i):
                    case (tv: TypeVar) if not tv.isPermanentlyInstantiated and isBounds(entries(i)): res += tv
                    case _: ()
            res

    # ---------- Checking -----------------------------------------------

    open def checkWellFormed()(using Context): {self} =
        def checkBackward(deps: ReverseDeps, depsName: String, v: Int)(using Context): Unit =
            """ Check that each dependency A -> B in coDeps and contraDeps corresponds to
                a reference to A at the right variance in the entry of B.
            """
            deps.foreachBinding: (param, params) =>
                for srcParam in params:
                    assert(
                        contains(srcParam) and occursAtVariance(param, v, `in` = entry(srcParam)),
                        i"wrong {depsName} backwards reference {param} -> {srcParam} in {thisConstraint}"
                    )

        def checkForward(srcParam: TypeParamRef)(using Context) =
            """ A type traverser that checks that all references bound in the constraint
                are accounted for in coDeps and/or contraDeps.
            """
            class _anonymous_ extends TypeTraverser, ConstraintAwareTraversal[Unit]:
                val seen = mutable.Set.empty[LazyRef]

                def traverse(t: Type): Unit =
                    match t:
                    case (param: TypeParamRef) if param `ne` srcParam:
                        def check(deps: ReverseDeps, directDeps: List[TypeParamRef], depsName: String) =
                            assert(
                                deps.at(param).contains(srcParam) or directDeps.contains(srcParam),
                                i"missing {depsName} backwards reference {param} -> {srcParam} in {thisConstraint}"
                            )

                        match entry(param):
                        case (_: TypeBounds):
                            if variance >= 0: check(contraDeps, upper(param), "contra")
                            if variance <= 0: check(coDeps, lower(param), "co")
                        case tp: traverse(tp)
                    case (tp: LazyRef):
                        if not seen.contains(tp):
                            seen += tp
                            traverse(tp.ref)
                    case _: traverseChildren(t)

            _anonymous_()

        def occursAtVariance(param: TypeParamRef, v: Int, `in`: Type)(using Context): Boolean =
            """ Does `param` occur at variance `v` or else at variance 0 in entry `in`?"""
            test =
                class _anonymous_ extends TypeAccumulator[Boolean], ConstraintAwareTraversal[Boolean]:
                    def apply(x: Boolean, t: Type): Boolean =
                        if x: True
                        else:
                            match t:
                            case (t: TypeParamRef):
                                match entry(t):
                                case (_: TypeBounds): t == param and (variance == 0 or variance == v)
                                case e: apply(x, e)
                            case _: foldOver(x, t)

                _anonymous_()

            test(False, `in`)

        if Config.checkConstraintsNonCyclic:
            domainParams.foreach: param =>
                inst = entry(param)
                assert(
                    not isLess(param, param),
                    s"cyclic ordering involving {param} in {self.show}, upper = {inst}"
                )
                assert(not occursAtToplevel(param, inst), s"cyclic bound for {param}: {inst.show} in {self.show}")
        if Config.checkConstraintDeps or ctx.settings.YcheckConstraintDeps.value:
            checkBackward(coDeps, "co", -1)
            checkBackward(contraDeps, "contra", +1)
            domainParams.foreach(p => if contains(p): checkForward(p).traverse(entry(p)))
        self
    end checkWellFormed

    override open def checkClosed()(using Context): Unit =
        def isFreeTypeParamRef(tp: Type) =
            match tp:
            case TypeParamRef(binder: TypeLambda, _): not contains(binder)
            case _: False

        def checkClosedType(tp: Type | Null, where: String) =
            if tp != None:
                assert(
                    not tp.existsPart(isFreeTypeParamRef),
                    i"unclosed constraint: {self} refers to {tp} in {where}"
                )

        boundsMap.foreachBinding((_, tps) => tps.foreach(checkClosedType(_, "bounds")))
        lowerMap.foreachBinding((_, paramss) => paramss.foreach(_.foreach(checkClosedType(_, "lower"))))
        upperMap.foreachBinding((_, paramss) => paramss.foreach(_.foreach(checkClosedType(_, "upper"))))
    end checkClosed

    # ---------- Printing -----------------------------------------------------

    override open def toText(printer: Printer): Text = printer.toText(self)

    override open def toString: String =
        def entryText(tp: Type): String =
            match tp:
            case (tp: TypeBounds): tp.toString
            case _: " := " + tp

        constrainedText = " constrained types = " + domainLambdas.mkString("\n")

        boundsText =
            "\n bounds = " + local:
                assocs =
                    [s"{param.binder.paramNames(param.paramNum)}: {entryText(entry(param))}" for param in domainParams]

                assocs.mkString("\n")

        depsText = "\n coDeps = " + coDeps + "\n contraDeps = " + contraDeps
        constrainedText + boundsText + depsText
