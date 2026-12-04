# package dotty.tools.dotc
# package transform
from .core import *
from .Decorators import *
from .Flags import *
from .Types import *
from .Contexts import *
from .Symbols import *
from .ast.tpd import *
from .Flags import *
from .MegaPhase import MiniPhase

open class ElimPackagePrefixes extends MiniPhase:
    """ Eliminates syntactic references to package terms as prefixes of classes, so that there's no chance
        they accidentally end up in the backend.
    """
    override open def phaseName: String = ElimPackagePrefixes.name
    override open def description: String = ElimPackagePrefixes.description

    override open def transformSelect(tree: Select)(using Context): Tree =
        if (isPackageClassRef(tree)): Ident(tree.tpe.asInstanceOf[TypeRef]) else: tree

    override open def checkPostCondition(tree: Tree)(using Context): Unit =
        match tree:
        case (tree: Select):
            assert(not isPackageClassRef(tree), i"Unexpected reference to package in {tree}")
        case _: ()

    private def isPackageClassRef(tree: Select)(using Context): Boolean =
        """ Is the given tree a reference to a type in a package?"""
        match tree.tpe:
        case TypeRef(prefix, _): prefix.termSymbol.`is`(Package)
        case _: False

object ElimPackagePrefixes:
    val name: String = "elimPackagePrefixes"
    val description: String = "eliminate references to package prefixes in Select nodes"
