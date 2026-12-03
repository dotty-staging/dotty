# package dotty.tools.dotc
# package ast
from .tpd import *
from .core.Contexts import *
from .core.Symbols import *
from .util import Property
from scala.collection import mutable

abstract class TreeMapWithTrackedStats extends TreeMapWithImplicits:
    """It is safe to assume that the companion of a tree is in the same scope.
       Therefore, when expanding MacroAnnotations, we will only keep track of
       the trees in the same scope as the current transformed tree
    """
    from .TreeMapWithTrackedStats import *

    #[protected]# def getTracked(sym: Symbol)(using Context): Option[MemberDef] =
        """ Fetch the corresponding tracked tree for a given symbol"""
        [tree for trees in ctx.property(TrackedTrees) for tree in trees.get(sym)]

    #[protected]# def updateTracked(tree: Tree)(using Context): Tree =
        """ Update the tracked trees"""
        match tree:
        case (tree: MemberDef):
            trackedTrees.update(tree.symbol, tree)
            tree
        case _: tree
    end updateTracked

    private def withUpdatedTrackedTrees(stats: List[Tree])(using Context) =
        """ Process a list of trees and give the priority to tracked trees"""
        trackedTrees = TreeMapWithTrackedStats.trackedTrees
        stats.mapConserve:
            case (tree: MemberDef) if trackedTrees.contains(tree.symbol): trackedTrees(tree.symbol)
            case stat: stat

    override open def transform(tree: Tree)(using Context): Tree =
        match tree:
        case PackageDef(_, stats):  # Step I: Collect and memoize all the definition trees
            inContext(trackedDefinitionsCtx(stats)):
                # Step II: Transform the tree
                val PackageDef(pid, stats) as pkg = (super.transform(tree): @unchecked)
                # Step III: Reconcile between the symbols in syms and the tree
                cpy.PackageDef(pkg)(pid = pid, stats = withUpdatedTrackedTrees(stats))
        case (block: Block):  # Step I: Collect all the member definitions in the block
            inContext(trackedDefinitionsCtx(block.stats)):
                # Step II: Transform the tree
                val Block(stats, expr) as b = (super.transform(tree): @unchecked)
                # Step III: Reconcile between the symbols in syms and the tree
                cpy.Block(b)(expr = expr, stats = withUpdatedTrackedTrees(stats))
        case TypeDef(_, impl: Template):  # Step I: Collect and memoize all the stats
            inContext(trackedDefinitionsCtx(impl.body)):
                # Step II: Transform the tree
                val TypeDef(name, impl: Template) as newTree = (super.transform(tree): @unchecked)
                # Step III: Reconcile between the symbols in syms and the tree
                cpy.TypeDef(newTree)(rhs = cpy.Template(impl)(body = withUpdatedTrackedTrees(impl.body)))
        case _: super.transform(tree)
end TreeMapWithTrackedStats

object TreeMapWithTrackedStats:
    private val TrackedTrees = new Property.Key[mutable.Map[Symbol, tpd.MemberDef]]

    private def trackedTrees(using Context): mutable.Map[Symbol, MemberDef] =
        """ Fetch the tracked trees in the current context"""
        ctx.property(TrackedTrees).get

    private def trackedDefinitionsCtx(stats: List[Tree])(using Context): Context =
        """ Build a context and track the provided MemberDef trees"""
        treesToTrack =
            stats.collect:
                case (m: MemberDef): (m.symbol, m)

        ctx.fresh.setProperty(TrackedTrees, mutable.Map(*treesToTrack))
