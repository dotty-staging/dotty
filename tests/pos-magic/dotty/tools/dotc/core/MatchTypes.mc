# package dotty.tools
# package dotc
# package core
from .Types import *
from .Contexts import *
from .Symbols import *
from .Flags import *
from .Decorators import *

object MatchTypes:
    #[ Concreteness checking
     *
     * When following a baseType and reaching a non-wildcard, in-variant-pos type capture,
     * we have to make sure that the scrutinee is concrete enough to uniquely determine
     * the values of the captures. This comes down to checking that we do not follow any
     * upper bound of an abstract type.
     *
     * See notably neg/wildcard-match.scala for examples of this.
     *
     * See neg/i13780.scala, neg/i13780-1.scala and neg/i19746.scala for
     * ClassCastException reproducers if we disable this check.
    ]#
    def isConcrete(tp: Type)(using Context): Boolean =
        tp1 = tp.normalized
        match tp1:
        case (tp1: TypeRef):
            if tp1.symbol.isClass: True
            else:
                match tp1.info:
                case (info: AliasingBounds): isConcrete(info.alias)
                case _: False
        case (tp1: AppliedType): isConcrete(tp1.tycon) and isConcrete(tp1.superType)
        case (tp1: HKTypeLambda): True
        case (tp1: TermRef): not tp1.symbol.`is`(Param) and isConcrete(tp1.underlying)
        case (_: (ParamRef | MatchType)): False
        case (tp1: TypeProxy): isConcrete(tp1.underlying)
        case (tp1: AndOrType): isConcrete(tp1.tp1) and isConcrete(tp1.tp2)
        case _: False
    end isConcrete
end MatchTypes
