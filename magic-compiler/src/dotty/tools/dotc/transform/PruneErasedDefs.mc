# package dotty.tools.dotc
# package transform
from .core import *
from .Contexts import *
from .DenotTransformers import SymTransformer
from .Flags import *
from .SymDenotations import *
from .Symbols import *
from .typer import RefChecks
from .MegaPhase import MiniPhase

open class PruneErasedDefs extends MiniPhase, SymTransformer:
    """ This phase makes all erased term members of classes private so that they cannot
        conflict with non-erased members. This is needed so that subsequent phases like
        ResolveSuper that inspect class members work correctly and so that we do not
        generate bridges for such members. See pos/i23451.scala for a test case.
    """
    override open def phaseName: String = PruneErasedDefs.name
    override open def description: String = PruneErasedDefs.description
    override open def changesMembers: Boolean = True  # makes erased members private
    override open def runsAfterGroupsOf: Set[String] = Set(RefChecks.name, ExplicitOuter.name)

    override open def transformSym(sym: SymDenotation)(using Context): SymDenotation =
        if not sym.`is`(Private) and sym.isEffectivelyErased and sym.isTerm and sym.owner.isClass:
            sym.copySymDenotation(initFlags = sym.flags | Private)
        else: sym

object PruneErasedDefs:
    val name: String = "pruneErasedDefs"
    val description: String = "drop erased definitions and simplify erased expressions"
end PruneErasedDefs
