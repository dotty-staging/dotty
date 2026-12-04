# package dotty.tools
# package dotc
# package core
from .TypeErrors import TypeError
from .Contexts import *
from .Decorators import *
from .Symbols import *
from .Types import *
from .NameKinds import UniqueName
from .config.Printers import gadts, gadtsConstr
from .util import SimpleIdentitySet, SimpleIdentityMap
from .printing import *
from scala.annotation import tailrec
from scala.annotation.internal import sharable
from scala.collection import mutable

object GadtConstraint:
    @sharable val empty: GadtConstraint =
        GadtConstraint(OrderingConstraint.empty, SimpleIdentityMap.empty, SimpleIdentityMap.empty, False)

    # .ensuring(containsNoInternalTypes(_))

    #.showing(i"gadt bounds $sym: $result", gadts)
    #.ensuring(containsNoInternalTypes(_))

    # drop any lower param that is a GADT symbol
    # and is upper-bounded by the original parameter
    # e.g. in pos/i14287.min:
    #   case Foo.Bar[B$1](Foo.Bar[B$2](x)) => Foo.Bar(x)
    # after pattern type constraining:
    # B$1 had info <: X   and fullBounds >: B$2 <: X, and
    # B$2 had info <: B$1 and fullBounds <: B$1
    # If we keep these fullBounds, it would be a bidirectional definition.
    # So instead we can use the info of B$2 to drop the lower-bound of B$1
    # and return non-bidirectional bounds B$1 <: X and B$2 <: B$1.

    # like fullLowerBound

    # Any as the upper bound means "no bound", but if F is higher-kinded,
    # Any & F = F[_]; this is wrong for us so we need to short-circuit

    object GadtState:
        def apply(gadt: GadtConstraint): GadtState = ProperGadtState(gadt)

    sealed trait GadtState:
        val self: ConstraintHandling  # Hide ConstraintHandling within GadtConstraintHandling
        def gadt: GadtConstraint
        def gadt_=(g: GadtConstraint): Unit

        override #[protected]# def legalBound(param: TypeParamRef, rawBound: Type, isUpper: Boolean)(using Context): Type =
            # GADT constraints never involve wildcards and are not propagated outside
            # the case where they're valid, so no approximating is needed.
            rawBound

        def addToConstraint(sym: Symbol)(using Context): Boolean = addToConstraint(sym :: Nil)
        """ Add symbols to constraint, correctly handling inter-dependencies.

           @see [[ConstraintHandling.addToConstraint]]
        """

        def addToConstraint(params: List[Symbol])(using Context): Boolean =
            from .NameKinds import DepParamName

            poly1 =
                PolyType(params.map(sym => DepParamName.fresh(sym.name.toTypeName)))(pt =>
                    params.map: param =>
                        # In bound type `tp`, replace the symbols in dependent positions with their internal TypeParamRefs.
                        # The replaced symbols will be later picked up in `ConstraintHandling#addToConstraint`
                        # and used as orderings.
                        def substDependentSyms(tp: Type, isUpper: Boolean)(using Context): Type =
                            def loop(tp: Type) = substDependentSyms(tp, isUpper)
                            match tp:
                            case AndType(tp1, tp2) as tp if not isUpper: tp.derivedAndType(loop(tp1), loop(tp2))
                            case OrType(tp1, tp2) as tp if isUpper: tp.derivedOrType(loop(tp1), loop(tp2))
                            case (tp: NamedType):
                                match params.indexOf(tp.symbol):
                                case -1:
                                    match gadt.internalize(tp):
                                    case (tv: TypeVar): tv.origin
                                    case _: tp
                                case i: pt.paramRefs(i)
                            case tp: tp

                        if not param.info.exists: raise TypeError(em"illegal recursive reference involving {param}")
                        tb = param.info.bounds
                        tb.derivedTypeBounds(
                            lo = substDependentSyms(tb.lo, isUpper = False),
                            hi = substDependentSyms(tb.hi, isUpper = True)
                        )
                , pt => defn.AnyType)

            tvars =
                params.lazyZip(poly1.paramRefs).map: (sym, paramRef) =>
                    tv = TypeVar(paramRef, creatorState = None)
                    gadt := gadt.add(sym, tv)
                    tv

            # The replaced symbols are picked up here.
            addToConstraint(poly1, tvars).showing(
                i"added to constraint: [{poly1}] {params}%, % gadt = {gadt}",
                gadts
            )

        def addBound(sym: Symbol, bound: Type, isUpper: Boolean)(using Context): Boolean =
            """ Further constrain a symbol already present in the constraint."""
            val symTvar: TypeVar =
                match gadt.stripInternalTypeVar(gadt.tvarOrError(sym)):
                case (tv: TypeVar): tv
                case inst:
                    gadts.println(i"instantiated: {sym} -> {inst}")
                    return if isUpper: isSub(inst, bound) else: isSub(bound, inst)

            internalizedBound = gadt.stripInternalTypeVar(gadt.internalize(bound))
            saved = constraint

            result =
                match internalizedBound:
                case (boundTvar: TypeVar):
                    if boundTvar `eq` symTvar: True
                    else if isUpper: addLess(symTvar.origin, boundTvar.origin)
                    else: addLess(boundTvar.origin, symTvar.origin)
                case bound: addBoundTransitively(symTvar.origin, bound, isUpper)

            gadts.println:
                descr = if isUpper: "upper" else: "lower"
                op = if isUpper: "<:" else: ">:"
                i"adding {descr} bound {sym} {op} {bound} = {result}"
            if constraint `ne` saved: gadt := gadt.withWasConstrained
            result

        def replace(param: TypeParamRef, tp: Type)(using Context) = gadt := gadt.replace(param, tp)

        def approximation(sym: Symbol, fromBelow: Boolean, maxLevel: Int = Int.MaxValue)(using Context): Type =
            """ See [[ConstraintHandling.approximation]]"""
            approximation(gadt.tvarOrError(sym).origin, fromBelow, maxLevel).matchWith:
                case (tpr: TypeParamRef):
                    # Here we do externalization when the returned type is a TypeParamRef,
                    #  b/c ConstraintHandling.approximation may return internal types when
                    #  the type variable is instantiated. See #15531.
                    gadt.externalize(tpr)
                case tp: tp
            .showing(i"approximating {sym} ~> {result}", gadts)

        def fresh: GadtState = GadtState(gadt)

        def restore(gadt: GadtConstraint): Unit = self.gadt := gadt
        """ Restore the GadtConstraint state."""

        inline def rollbackGadtUnless(inline op: Boolean): Boolean =
            saved = gadt
            var result := False
            try: result := op
            finally: if not result: restore(saved)
            result

        # ---- Protected/internal -----------------------------------------------

        override #[protected]# def constraint = gadt.constraint
        override #[protected]# def constraint_=(c: Constraint) = gadt := gadt.withConstraint(c)

        override #[protected]# def isSub(tp1: Type, tp2: Type)(using Context): Boolean =
            TypeComparer.isSubType(tp1, tp2)

        override #[protected]# def isSame(tp1: Type, tp2: Type)(using Context): Boolean =
            TypeComparer.isSameType(tp1, tp2)

        override def nonParamBounds(param: TypeParamRef)(using Context): TypeBounds =
            gadt.nonParamBounds(param)

        override def fullLowerBound(param: TypeParamRef)(using Context): Type = gadt.fullLowerBound(param)
        override def fullUpperBound(param: TypeParamRef)(using Context): Type = gadt.fullUpperBound(param)
        # ---- Debug ------------------------------------------------------------

        override def constr = gadtsConstr

    # Hide ConstraintHandling within GadtState
    private[core] open class ProperGadtState(private var myGadt: GadtConstraint) extends ConstraintHandling, GadtState:
        open def gadt: GadtConstraint = myGadt
        open def gadt_=(gadt: GadtConstraint): Unit = myGadt := gadt

open class GadtConstraint #[private]# (private val myConstraint: Constraint, private val mapping: SimpleIdentityMap[Symbol, TypeVar], private val reverseMapping: SimpleIdentityMap[TypeParamRef, Symbol], private val wasConstrained: Boolean) extends Showable:
    """ Represents GADT constraints currently in scope"""
    open def constraint: Constraint = myConstraint
    open def symbols: List[Symbol] = mapping.keys
    open def withConstraint(c: Constraint) = copy(myConstraint = c)
    open def withWasConstrained = copy(wasConstrained = True)

    open def add(sym: Symbol, tv: TypeVar): GadtConstraint =
        copy(mapping = mapping.updated(sym, tv), reverseMapping = reverseMapping.updated(tv.origin, sym))

    open def replace(param: TypeParamRef, tp: Type)(using Context) =
        var constr := constraint
        for poly in constraint.domainLambdas:
            for paramRef in poly.paramRefs:
                entry0 = constr.entry(paramRef)
                entry1 = entry0.substParam(param, tp)
                if entry1 `ne` entry0: constr := constr.updateEntry(paramRef, entry1)
        withConstraint(constr)

    open def isLess(sym1: Symbol, sym2: Symbol)(using Context): Boolean =
        """ Is `sym1` ordered to be less than `sym2`?"""
        constraint.isLess(tvarOrError(sym1).origin, tvarOrError(sym2).origin)

    open def fullBounds(sym: Symbol)(using Context): TypeBounds | Null =
        """ Full bounds of `sym`, including TypeRefs to other lower/upper symbols.

           @note this performs subtype checks between ordered symbols.
                 Using this in isSubType can lead to infinite recursion. Consider `bounds` instead.
        """
        match mapping(sym):
        case None: None
        case (tv: TypeVar): fullBounds(tv.origin)

    open def bounds(sym: Symbol)(using Context): TypeBounds | Null =
        """ Immediate bounds of `sym`. Does not contain lower/upper symbols (see [[fullBounds]])."""
        match mapping(sym):
        case None: None
        case (tv: TypeVar):
            def retrieveBounds: TypeBounds = externalize(constraint.bounds(tv.origin)).bounds
            retrieveBounds

    open def contains(sym: Symbol)(using Context): Boolean = mapping(sym) != None
    """ Is the symbol registered in the constraint?

       @note this is true even if the symbol is constrained to be equal to another type, unlike [[Constraint.contains]].
    """

    open def isNarrowing: Boolean = wasConstrained
    """ GADT constraint narrows bounds of at least one variable"""

    open def fullBounds(param: TypeParamRef)(using Context): TypeBounds =
        nonParamBounds(param).derivedTypeBounds(fullLowerBound(param), fullUpperBound(param))

    open def nonParamBounds(param: TypeParamRef)(using Context): TypeBounds =
        externalize(constraint.nonParamBounds(param)).bounds

    open def fullLowerBound(param: TypeParamRef)(using Context): Type =
        _self_ = externalize(param)
        constraint.minLower(param).foldLeft(nonParamBounds(param).lo): (acc, loParam) =>
            match externalize(loParam):
            case (lo: TypeRef) if lo.symbol.isPatternBound and lo.info.hiBound.frozen_<:<(_self_): acc
            case lo: acc | lo

    open def fullUpperBound(param: TypeParamRef)(using Context): Type =
        _self_ = externalize(param)
        constraint.minUpper(param).foldLeft(nonParamBounds(param).hi): (acc, hiParam) =>
            match externalize(hiParam):
            case (hi: TypeRef) if hi.symbol.isPatternBound and _self_.frozen_<:<(hi.info.loBound): acc
            case hi:
                if acc.isAny: hi else: acc & hi

    open def externalize(tp: Type, theMap: TypeMap | Null = None)(using Context): Type =
        match tp:
        case (param: TypeParamRef):
            match reverseMapping(param):
            case (sym: Symbol): sym.typeRef
            case None: param
        case (tp: TypeAlias): tp.derivedAlias(externalize(tp.alias, theMap))
        case tp: (if theMap == None: ExternalizeMap() else: theMap).mapOver(tp)

    private class ExternalizeMap(using Context) extends TypeMap:
        def apply(tp: Type): Type = externalize(tp, self)(using mapCtx)

    open def tvarOrError(sym: Symbol)(using Context): TypeVar =
        match mapping(sym):
        case None: raise new AssertionError(i"not a constrainable symbol: {sym}")
        case m: m

    @tailrec def stripInternalTypeVar(tp: Type): Type =
        match tp:
        case (tv: TypeVar):
            inst = constraint.instType(tv)
            if inst.exists: stripInternalTypeVar(inst) else: tv
        case _: tp

    open def internalize(tp: Type)(using Context): Type =
        match tp:
        case (nt: NamedType):
            ntTvar = mapping(nt.symbol)
            if ntTvar == None: tp else: ntTvar
        case _: tp

    private def containsNoInternalTypes(tp: Type, theAcc: TypeAccumulator[Boolean] | Null = None)(using Context): Boolean =
        match tp:
        case (tpr: TypeParamRef): not reverseMapping.contains(tpr)
        case (tv: TypeVar): not reverseMapping.contains(tv.origin)
        case tp:
            (if (theAcc != None): theAcc else: new ContainsNoInternalTypesAccumulator).foldOver(True, tp)

    private class ContainsNoInternalTypesAccumulator(using Context) extends TypeAccumulator[Boolean]:
        override def apply(x: Boolean, tp: Type): Boolean = x and containsNoInternalTypes(tp, self)

    override open def toText(printer: Printer): Texts.Text = printer.toText(self)

    open def debugBoundsDescription(using Context): String = i"{self}\n{constraint}"
    """ Provides more information than toText, by showing the underlying Constraint details."""

    private def copy(myConstraint: Constraint = myConstraint, mapping: SimpleIdentityMap[Symbol, TypeVar] = mapping, reverseMapping: SimpleIdentityMap[TypeParamRef, Symbol] = reverseMapping, wasConstrained: Boolean = wasConstrained): GadtConstraint =
        GadtConstraint(myConstraint, mapping, reverseMapping, wasConstrained)
end GadtConstraint
