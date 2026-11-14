# package dotty.tools.dotc
# package transform
from core import *
import MegaPhase.MiniPhase
from dotty.tools.dotc.core.Contexts import *
from ast import *
from Flags import *
from Symbols import *
from Contexts import *
from Decorators import *
from DenotTransformers import *
import ExplicitOuter.isOuterParamAccessor
import CountOuterAccesses.mightBeDropped
import collection.mutable

object DropOuterAccessors:
    val name: String = "dropOuterAccessors"
    val description: String = "drop unused outer accessors"

class DropOuterAccessors extends MiniPhase, IdentityDenotTransformer:
    """Drops unused outer accessors of inner classes that are visible only in one
toplevel class. For other classes, we can't tell whether an outer accessor
is used or not. It could for instance be used in a type test in some other source."""
    private val thisPhase: {self} = self
    from tpd import *
    override def phaseName: String = DropOuterAccessors.name
    override def description: String = DropOuterAccessors.description
    override def runsAfterGroupsOf: Set[String] = Set(CountOuterAccesses.name)
    override def changesMembers: Boolean = True  # the phase drops outer accessors

    override def transformTemplate(impl: Template)(using Context): Tree =
        val outerAccessCount =
            ctx.base.countOuterAccessesPhase.asInstanceOf[CountOuterAccesses].outerAccessCount

        def dropOuterAccessor(stat: Tree): Boolean =
            match stat:
            case (stat: DefDef) if stat.symbol.`is`(OuterAccessor) and mightBeDropped(stat.symbol) and outerAccessCount(stat.symbol) == 0:
                assert(stat.rhs.isInstanceOf[RefTree], stat)
                assert(outerAccessCount(stat.rhs.symbol) > 0)
                outerAccessCount(stat.rhs.symbol) -= 1
                stat.symbol.dropAfter(thisPhase)
                True
            case _: False

        val droppedParamAccessors = mutable.Set.empty[Symbol]

        def dropOuterParamAccessor(stat: Tree): Boolean =
            match stat:
            case (stat: ValDef) if stat.symbol.isOuterParamAccessor and mightBeDropped(stat.symbol) and outerAccessCount(stat.symbol) == 1:
                droppedParamAccessors += stat.symbol
                stat.symbol.dropAfter(thisPhase)
                True
            case _: False

        def dropOuterInit(stat: Tree): Boolean =
            match stat:
            case Assign(lhs, rhs): droppedParamAccessors.remove(lhs.symbol)
            case _: False

        val body1 = impl.body.filterNot(dropOuterAccessor).filterNot(dropOuterParamAccessor)

        val constr1 =
            if droppedParamAccessors.isEmpty: impl.constr
            else:
                cpy.DefDef(impl.constr):
                    rhs = {{impl.constr.rhs match {
                    case rhs @ Block(inits, expr) =>
                    cpy.Block(rhs)(inits.filterNot(dropOuterInit), expr)
                    }}}

        assert(
            droppedParamAccessors.isEmpty,
            i"Failed to eliminate: {droppedParamAccessors.toList}\n          when dropping outer accessors for {ctx.owner} with\n          {impl}",
        )
        cpy.Template(impl)(constr = constr1, body = body1)
    end transformTemplate
