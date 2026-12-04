# package dotty.tools
# package dotc
# package transform
from .ast.Trees import *
from .ast import tpd
from .core import *
from .Contexts import *
from .Types import *
from .Decorators import *
from .Symbols import *
from .DenotTransformers import *
from .SymDenotations import *
from .Scopes import *
from .StdNames import *
from .NameOps import *
from .Names import *
from .MegaPhase import MiniPhase
from .inlines.Inliner import isElideableExpr

open class SpecializeTuples extends MiniPhase:
    """ Specializes Tuples by replacing tuple construction and selection trees.

       Specifically:
       1. Replaces `(1, 1)` (which is `Tuple2.apply[Int, Int](1, 1)`) and
          `new Tuple2[Int, Int](1, 1)` with `new Tuple2$mcII$sp(1, 1)`.
       2. Replaces `(_: Tuple2[Int, Int])._1` with `(_: Tuple2[Int, Int])._1$mcI$sp`
    """
    from .tpd import cpy as _, *
    override open def phaseName: String = SpecializeTuples.name
    override open def description: String = SpecializeTuples.description

    override open def transformApply(tree: Apply)(using Context): Tree =
        match tree:
        case Apply(TypeApply(fun: NameTree, targs), args) if fun.symbol.name == nme.apply and fun.symbol.exists and defn.isSpecializableTuple(fun.symbol.owner.companionClass, targs.map(_.tpe)) and isElideableExpr(tree):
            cpy.Apply(tree)(Select(New(defn.SpecializedTuple(fun.symbol.owner.companionClass, targs.map(_.tpe)).typeRef), nme.CONSTRUCTOR), args).withType:
                tree.tpe
        case Apply(TypeApply(fun: NameTree, targs), args) if fun.symbol.name == nme.CONSTRUCTOR and fun.symbol.exists and defn.isSpecializableTuple(fun.symbol.owner, targs.map(_.tpe)) and isElideableExpr(tree):
            cpy.Apply(tree)(Select(New(defn.SpecializedTuple(fun.symbol.owner, targs.map(_.tpe)).typeRef), nme.CONSTRUCTOR), args).withType:
                tree.tpe
        case _: tree
    end transformApply

    override open def transformSelect(tree: Select)(using Context): Tree =
        match tree:
        case Select(qual, (nme._1 | nme._2) as name):
            match qual.tpe.widenDealias:
            case AppliedType(tycon, args) if defn.isSpecializableTuple(tycon.classSymbol, args):
                argIdx = if name == nme._1: 0 else: 1
                # Keep the specialized accessor for performance, then adapt back to the original expected type.
                Select(qual, name.specializedName(args(argIdx) :: Nil)).ensureConforms(tree.tpe)
            case _: tree
        case _: tree
end SpecializeTuples

object SpecializeTuples:
    val name: String = "specializeTuples"
    val description: String = "replaces tuple construction and selection trees"
