# package dotty.tools.dotc
# package transform
from .MegaPhase import *
from .core.DenotTransformers import *
from .core.Contexts import *
from .ast import tpd

open class TransformWildcards extends MiniPhase, IdentityDenotTransformer:
    """ This phase transforms wildcards in valdefs with their default value.
        In particular for every valdef that is declared:
          `val x : T = _` to `val x : T = <zero of T>`
    """
    from .tpd import cpy as _, *
    override open def phaseName: String = TransformWildcards.name
    override open def description: String = TransformWildcards.description

    override open def checkPostCondition(tree: Tree)(using Context): Unit =
        match tree:
        case (vDef: ValDef): assert(not tpd.isWildcardArg(vDef.rhs))
        case _: ()

    override open def transformValDef(tree: ValDef)(using Context): Tree =
        if (ctx.owner.isClass): tree else: cpy.ValDef(tree)(rhs = tree.rhs.wildcardToDefault)

object TransformWildcards:
    val name: String = "transformWildcards"
    val description: String = "replace wildcards with default values"
