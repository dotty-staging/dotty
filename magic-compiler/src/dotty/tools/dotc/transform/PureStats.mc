# package dotty.tools.dotc
# package transform
from .ast import Trees, tpd
from .core import *
from .core.Decorators import *
from .MegaPhase import *
from .Types import *
from .Contexts import *
from .Flags import *
from .DenotTransformers import *
from .Symbols import *
from .StdNames import *
from .Trees import *

object PureStats:
    val name: String = "pureStats"
    val description: String = "remove pure statements in blocks"

open class PureStats extends MiniPhase:
    """ Remove pure statements in blocks"""
    from .tpd import cpy as _, *
    override open def phaseName: String = PureStats.name
    override open def description: String = PureStats.description
    override open def runsAfter: Set[String] = Set(Erasure.name)

    override open def transformBlock(tree: Block)(using Context): Tree =
        stats =
            tree.stats.mapConserve:
                case Typed(Block(stats, expr), _) if isPureExpr(expr): Thicket(stats)
                case stat if not stat.symbol.isConstructor and isPureExpr(stat): EmptyTree
                case stat: stat

        if stats `eq` tree.stats: tree else: cpy.Block(tree)(Trees.flatten(stats), tree.expr)
