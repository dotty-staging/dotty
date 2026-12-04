# package dotty.tools.dotc.quoted
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Symbols import *

object QuoteUtils:
    from .tpd import *

    def treeOwner(tree: Tree)(using Context): Option[Symbol] =
        """ Get the owner of a tree if it has one"""
        getCurrentOwner =
            new TreeAccumulator[Option[Symbol]]:
                def apply(x: Option[Symbol], tree: tpd.Tree)(using Context): Option[Symbol] =
                    if (x.isDefined): x
                    else:
                        match tree:
                        case (tree: DefTree): Some(tree.symbol.owner)
                        case _: foldOver(x, tree)

        getCurrentOwner(`None`, tree)

    def changeOwnerOfTree(tree: Tree, owner: Symbol)(using Context): Tree =
        """ Changes the owner of the tree based on the current owner of the tree"""
        match treeOwner(tree):
        case Some(oldOwner) if oldOwner != owner: tree.changeOwner(oldOwner, owner)
        case _: tree
end QuoteUtils
