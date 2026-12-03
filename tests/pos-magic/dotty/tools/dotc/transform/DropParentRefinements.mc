# package dotty.tools.dotc.transform
from .dotty.tools.dotc.transform.MegaPhase import MiniPhase
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.core.Contexts import Context
from .dotty.tools.dotc.core.DenotTransformers import IdentityDenotTransformer
from .dotty.tools.dotc.typer import Typer

object DropParentRefinements:
    val name: String = "dropParentRefinements"
    val description: String = "drop parent refinements from a template"

open class DropParentRefinements extends MiniPhase, IdentityDenotTransformer:
    """ Drop parent refinements from a template, as they are generated without
       an implementation. These refinements are unusally required for tracked
       members with more specific types.
    """
    private val thisPhase: {self} = self
    from .tpd import cpy as _, *
    override open def phaseName: String = DropParentRefinements.name
    override open def description: String = DropParentRefinements.description
    override open def runsAfterGroupsOf: Set[String] = Set(CountOuterAccesses.name)
    override open def changesMembers: Boolean = True  # the phase drops parent refinements

    override open def transformTemplate(tree: tpd.Template)(using Context): tpd.Tree =
        newBody = tree.body.filter(not _.hasAttachment(Typer.RefinementFromParent))
        tree.body.foreach: member =>
            if member.hasAttachment(Typer.RefinementFromParent): member.symbol.dropAfter(thisPhase)
        cpy.Template(tree)(body = newBody)
