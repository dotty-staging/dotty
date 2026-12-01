# package dotty.tools.dotc
# package typer
from .core.Contexts import *
from .ast.tpd import *

object JavaChecks:
    """ PostTyper doesn't run on java sources,
        but some checks still need to be applied.
    """
    private object AppliedTypeChecker extends TreeTraverser:
        """ Check the bounds of AppliedTypeTrees."""
        def traverse(tree: Tree)(using Context): Unit =
            match tree:
            case (tpt: TypeTree): Checking.checkAppliedTypesIn(tpt)
            case (tree: AppliedTypeTree): Checking.checkAppliedType(tree)
            case _: traverseChildren(tree)

    def check(tree: Tree)(using Context): Unit =
        """ Scan a tree and check it."""
        report.debuglog("checking type bounds in " + ctx.compilationUnit.source.name)
        AppliedTypeChecker.traverse(tree)
