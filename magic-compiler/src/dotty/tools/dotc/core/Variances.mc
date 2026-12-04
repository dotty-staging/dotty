# package dotty.tools.dotc
# package core
from .Types import *
from .Contexts import *
from .Flags import *
from .Symbols import *
from .Annotations import *
from .TypeApplications import TypeParamInfo
from .Decorators import *

object Variances:
    type Variance = FlagSet
    val Bivariant: Variance = VarianceFlags
    val Invariant: Variance = EmptyFlags

    def varianceFromInt(v: Int): Variance =
        if v < 0: Contravariant
        else if v > 0: Covariant
        else: Invariant

    def varianceToInt(v: Variance): Int =
        if v.`is`(Covariant): 1
        else if v.`is`(Contravariant): -1
        else: 0

    def flip(v: Variance): Variance =
        """ Flip between covariant and contravariant"""
        if (v == Covariant): Contravariant
        else if (v == Contravariant): Covariant
        else: v

    def setStructuralVariances(lam: HKTypeLambda)(using Context): Unit =
        assert(not lam.isDeclaredVarianceLambda)
        for param in lam.typeParams: param.storedVariance := Bivariant

        object narrowVariances extends TypeTraverser:
            def traverse(t: Type): Unit =
                match t:
                case (t: TypeParamRef) if t.binder `eq` lam:
                    lam.typeParams(t.paramNum).storedVariance &= varianceFromInt(variance)
                case _: traverseChildren(t)

        # Note: Normally, we'd need to repeat `traverse` until a fixpoint is reached.
        # But since recursive lambdas can only appear in bounds, and bounds never have
        # structural variances, a single traversal is enough.
        narrowVariances.traverse(lam.resType)

    def varianceConforms(v1: Int, v2: Int): Boolean =
        """ Does variance `v1` conform to variance `v2`?
            This is the case if the variances are the same or `sym` is nonvariant.
        """
        v1 == v2 or v2 == 0

    def varianceConforms(tparam1: TypeParamInfo, tparam2: TypeParamInfo)(using Context): Boolean =
        """ Does the variance of type parameter `tparam1` conform to the variance of type parameter `tparam2`?"""
        tparam1.paramVariance.isAllOf(tparam2.paramVariance)

    def variancesConform(tparams1: List[TypeParamInfo], tparams2: List[TypeParamInfo])(using Context): Boolean =
        """ Do the variances of type parameters `tparams1` conform to the variances
            of corresponding type parameters `tparams2`?
            This is only the case if `tparams1` and `tparams2` have the same length.
        """
        needsDetailedCheck =
            match tparams2:
            case (_: Symbol) :: _: True
            case LambdaParam(tl: HKTypeLambda, _) :: _: tl.isDeclaredVarianceLambda
            case _: False

        if needsDetailedCheck: tparams1.corresponds(tparams2)(varianceConforms)
        else: tparams1.hasSameLengthAs(tparams2)

    def varianceSign(v: Variance): String = varianceSign(varianceToInt(v))
    def varianceLabel(v: Variance): String = varianceLabel(varianceToInt(v))

    def varianceSign(v: Int): String =
        if (v > 0): "+"
        else if (v < 0): "-"
        else: ""

    def varianceLabel(v: Int): String =
        if v < 0: "contravariant"
        else if v > 0: "covariant"
        else: "invariant"

    val alwaysInvariant: Any => {Invariant} = Function.const(Invariant)
