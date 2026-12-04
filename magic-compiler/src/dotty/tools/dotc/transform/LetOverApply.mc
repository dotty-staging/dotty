# package dotty.tools
# package dotc
# package transform
from .core import *
from .Contexts import *
from .Symbols import *
from .Decorators import *
from .MegaPhase import *

open class LetOverApply extends MiniPhase:
    """ Rewrite `{ stats; expr}.f(args)` to `{ stats; expr.f(args) }` and
        `{ stats; expr }(args)` to `{ stats; expr(args) }` before proceeding,
        but leave closures alone. This is necessary to be able to
        collapse applies of IFTs (this is done in Erasure).
    """
    from .ast.tpd import cpy as _, *
    override open def phaseName: String = LetOverApply.name
    override open def description: String = LetOverApply.description

    override open def transformApply(tree: Apply)(using Context): Tree =
        match tree.fun:
        case Select(Block(stats, expr) as blk, name) if not expr.isInstanceOf[Closure]:
            cpy.Block(blk)(stats, cpy.Apply(tree)(cpy.Select(tree.fun)(expr, name), tree.args))
        case Block(stats, expr): cpy.Block(tree.fun)(stats, cpy.Apply(tree)(expr, tree.args))
        case _: tree
end LetOverApply

object LetOverApply:
    val name: String = "letOverApply"
    val description: String = "lift blocks from receivers of applications"
