# package dotty.tools.dotc
# package transform
from .core import *
from .Contexts import *
from .Flags import *
from .Symbols import *
from .MegaPhase import MiniPhase
from .StdNames import nme
from .ast import tpd

open class UninitializedDefs extends MiniPhase:
    """ This phase replaces `compiletime.uninitialized` on the right hand side of a mutable field definition by `_`.
        This avoids a
        ```scala
        "@compileTimeOnly("`uninitialized` can only be used as the right hand side of a mutable field definition")`
        ```
        error in Erasure and communicates to Constructors that the variable does not have an initializer.

        @syntax markdown
    """
    from .tpd import cpy as _, *
    override open def phaseName: String = UninitializedDefs.name
    override open def description: String = UninitializedDefs.description

    override open def transformValDef(tree: ValDef)(using Context): Tree =
        if not hasUninitializedRHS(tree): tree
        else: cpy.ValDef(tree)(rhs = cpy.Ident(tree.rhs)(nme.WILDCARD).withType(tree.tpt.tpe))

    private def hasUninitializedRHS(tree: ValOrDefDef)(using Context): Boolean =
        def recur(rhs: Tree): Boolean =
            match rhs:
            case (rhs: RefTree):
                rhs.symbol == defn.Compiletime_uninitialized and tree.symbol.isMutableVarOrAccessor
                and tree.symbol.owner.isClass
            case closureDef(ddef) if defn.isContextFunctionType(tree.tpt.tpe.dealias): recur(ddef.rhs)
            case _: False

        recur(tree.rhs)
end UninitializedDefs

object UninitializedDefs:
    val name: String = "uninitialized"
    val description: String = "eliminates `compiletime.uninitialized`"
end UninitializedDefs
