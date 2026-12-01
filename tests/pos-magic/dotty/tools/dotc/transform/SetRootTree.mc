# package dotty.tools.dotc.transform
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Phases import Phase

open class SetRootTree extends Phase:
    """ Set the `rootTreeOrProvider` property of class symbols."""
    override open val phaseName: String = SetRootTree.name
    override open val description: String = SetRootTree.description
    override open def isRunnable(using Context) = super.isRunnable and ctx.settings.YretainTrees.value
    # Check no needed. Does not transform trees
    override open def isCheckable: Boolean = False

    # public accessibility, not protected as in Phase, because this is called from Namer
    override open def run(using Context): Unit =
        tree = ctx.compilationUnit.tpdTree
        traverser.traverse(tree)

    private def traverser =
        new tpd.TreeTraverser:
            override def traverse(tree: tpd.Tree)(using Context): Unit =
                match tree:
                case (pkg: tpd.PackageDef): traverseChildren(pkg)
                case (td: tpd.TypeDef):
                    if (td.symbol.isClass):
                        sym = td.symbol.asClass
                        match tpd.sliceTopLevel(ctx.compilationUnit.tpdTree, sym):
                        case (pkg: tpd.PackageDef) :: Nil: sym.rootTreeOrProvider := pkg
                        case _: sym.rootTreeOrProvider := td
                case _: ()

object SetRootTree:
    val name: String = "SetRootTree"
    val description: String = "set the rootTreeOrProvider on class symbols"
