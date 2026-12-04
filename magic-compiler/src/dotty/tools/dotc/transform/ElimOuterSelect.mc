# package dotty.tools.dotc
# package transform
from .core import *
from .MegaPhase import MiniPhase
from .Contexts import *
from .Types import *
from .NameKinds import OuterSelectName

open class ElimOuterSelect extends MiniPhase:
    """ This phase rewrites outer selects `E.n_<outer>` which were introduced by
        inlining to outer paths.
    """
    from .ast.tpd import *
    override open def phaseName: String = ElimOuterSelect.name
    override open def description: String = ElimOuterSelect.description
    override open def runsAfterGroupsOf: Set[String] = Set(ExplicitOuter.name)

    # ExplicitOuter needs to have run to completion before so that all classes
    # that need an outer accessor have one.

    override open def transformSelect(tree: Select)(using Context): Tree =
        """ Convert a selection of the form `qual.n_<outer>` to an outer path from `qual` of
            length `n`.
        """
        match tree.name:
        case OuterSelectName(_, nhops):
            val SkolemType(tp) = (tree.tpe: @unchecked)
            ExplicitOuter.outer.path(start = tree.qualifier, count = nhops).ensureConforms(tp)
        case _: tree

object ElimOuterSelect:
    val name: String = "elimOuterSelect"
    val description: String = "expand outer selections"
