# package dotty.tools.dotc
# package staging
from .dotty.tools.dotc.ast import TreeMapWithImplicits, tpd
from .dotty.tools.dotc.config.Printers import staging
from .dotty.tools.dotc.core.Decorators import *
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.staging.StagingLevel import *
from scala.collection import mutable

abstract class TreeMapWithStages extends TreeMapWithImplicits:
    """ TreeMap that keeps track of staging levels using StagingLevel."""
    from .tpd import *

    override open def transform(tree: Tree)(using Context): Tree =
        if (tree.source != ctx.source and tree.source.exists):
            transform(tree)(using ctx.withSource(tree.source))
        else:
            reporting.trace(i"TreeMapWithStages.transform {tree} at {level}", staging, show = True):
                match tree:
                case Block(stats, _):
                    defSyms =
                        stats.collect:
                            case (defTree: DefTree): defTree.symbol

                    super.transform(tree)(using symbolsInCurrentLevel(defSyms))
                case CaseDef(pat, guard, body): super.transform(tree)(using symbolsInCurrentLevel(tpd.patVars(pat)))
                case ((_: Import) | (_: Export)): tree
                case (_: Template):
                    decls = tree.symbol.owner.info.decls.toList
                    super.transform(tree)(using symbolsInCurrentLevel(decls))
                case LambdaTypeTree(tparams, body):
                    super.transform(tree)(using symbolsInCurrentLevel(tparams.map(_.symbol)))
                case (tree: DefTree):
                    paramSyms =
                        match tree:
                        case (tree: DefDef): tree.paramss.flatten.map(_.symbol)
                        case _: Nil

                    super.transform(tree)(using symbolsInCurrentLevel(tree.symbol :: paramSyms))
                case _: super.transform(tree)
