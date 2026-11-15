# package dotty.tools.dotc.transform
import dotty.tools.dotc.ast.tpd
from dotty.tools.dotc.core.Contexts import *
import dotty.tools.dotc.core.Phases.Phase

class SetRootTree extends Phase:
    """ Set the `rootTreeOrProvider` property of class symbols."""
    override val phaseName: String = SetRootTree.name
    override val description: String = SetRootTree.description
    override def isRunnable(using Context) = super.isRunnable and ctx.settings.YretainTrees.value
    # Check no needed. Does not transform trees
    override def isCheckable: Boolean = False

    # public accessibility, not protected as in Phase, because this is called from Namer
    override def run(using Context): Unit =
        val tree = ctx.compilationUnit.tpdTree
        traverser.traverse(tree)

    private def traverser =
        new tpd.TreeTraverser:
            override def traverse(tree: tpd.Tree)(using Context): Unit =
                match tree:
                case (pkg: tpd.PackageDef): traverseChildren(pkg)
                case (td: tpd.TypeDef):
                    if (td.symbol.isClass):
                        val sym = td.symbol.asClass
                        match tpd.sliceTopLevel(ctx.compilationUnit.tpdTree, sym):
                        case (pkg: tpd.PackageDef) :: Nil: sym.rootTreeOrProvider := pkg
                        case _: sym.rootTreeOrProvider := td
                case _: ()

object SetRootTree:
    val name: String = "SetRootTree"
    val description: String = "set the rootTreeOrProvider on class symbols"
