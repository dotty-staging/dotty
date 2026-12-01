# package dotty.tools.dotc
# package transform
from .ast import tpd
from .core import *
from .Contexts import *
from .Symbols import *
from .Types import *
from .Flags import *
from .Phases import *
from .DenotTransformers import *
from .MegaPhase import *
from .TreeExtractors import *
from .ValueClasses import *

open class VCElideAllocations extends MiniPhase, IdentityDenotTransformer:
    """ This phase elides unnecessary value class allocations

        For a value class V defined as:
          class V(val underlying: U) extends AnyVal
        we avoid unnecessary allocations:
           new V(u1) == new V(u2) => u1 == u2   provided V does not redefine `equals`
          (new V(u)).underlying() => u
    """
    from .tpd import *
    override open def phaseName: String = VCElideAllocations.name
    override open def description: String = VCElideAllocations.description
    override open def runsAfter: Set[String] = Set(ElimErasedValueType.name)

    override open def transformApply(tree: Apply)(using Context): Tree =
        def hasUserDefinedEquals(tp: Type): Boolean =
            eql = atPhase(erasurePhase)(defn.Any_equals.matchingMember(tp.typeSymbol.thisType))
            eql.owner != defn.AnyClass and not eql.`is`(Synthetic)

        match tree:
        # new V(u1) == new V(u2) => u1 == u2, unless V defines its own equals.
        # (We don't handle != because it has been eliminated by InterceptedMethods)
        case BinaryOp(NewWithArgs(tp1, List(u1)), op, NewWithArgs(tp2, List(u2))) if (tp1 `eq` tp2) and (op `eq` defn.Any_==) and isDerivedValueClass(tp1.typeSymbol) and not hasUserDefinedEquals(tp1):
            # == is overloaded in primitive classes
            u1.equal(u2)
        # (new V(u)).underlying() => u
        case ValueClassUnbox(NewWithArgs(_, List(u))): u
        case _: tree

object VCElideAllocations:
    val name: String = "vcElideAllocations"
    val description: String = "peep-hole optimization to eliminate unnecessary value class allocations"
