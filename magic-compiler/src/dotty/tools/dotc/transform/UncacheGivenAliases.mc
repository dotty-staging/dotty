# package dotty.tools.dotc
# package transform
from .MegaPhase import *
from .core.DenotTransformers import IdentityDenotTransformer
from .core.Symbols import *
from .core.Contexts import *
from .core.Types import *
from .core.Flags import *
from .ast import tpd

object UncacheGivenAliases:
    val name: String = "uncacheGivenAliases"
    val description: String = "avoid caching RHS of simple parameterless given aliases"

open class UncacheGivenAliases extends MiniPhase, IdentityDenotTransformer:
    """ This phase optimizes alias givens represented as lazy vals to be uncached
        if that does not change runtime behavior. A definition does not need to be
        cached if its right hand side has a stable type and is of one of them forms

          this
          this.y
          y
    """
    private val thisPhase: {self} = self
    from .tpd import cpy as _, *
    override open def phaseName: String = UncacheGivenAliases.name
    override open def description: String = UncacheGivenAliases.description

    private def needsCache(sym: Symbol, rhs: Tree)(using Context): Boolean =
        match rhs.tpe:
        case TermRef(NoPrefix, _) as rhsTpe if rhsTpe.isStable: False
        case TermRef(pre: ThisType, _) as rhsTpe if rhsTpe.isStable and pre.cls == sym.owner.enclosingClass:
            False
        case (rhsTpe: ThisType): False
        case _: True

    override open def transformValDef(tree: ValDef)(using Context): Tree =
        """ Transform

              lazy given val x = rhs

            to

              def x = rhs

            provided `rhs` has a stable type and is of one of them forms

              this
              this.y
              y
        """
        sym = tree.symbol
        if sym.isAllOf(LazyGiven) and not needsCache(sym, tree.rhs):
            sym.copySymDenotation(initFlags = sym.flags &~ Lazy | Method, info = ExprType(sym.info)).installAfter:
                thisPhase
            cpy.DefDef(tree)(tree.name, Nil, tree.tpt, tree.rhs)
        else: tree
end UncacheGivenAliases
