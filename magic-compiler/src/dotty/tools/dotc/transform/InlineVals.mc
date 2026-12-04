# package dotty.tools
# package dotc
# package transform
from .core import *
from .Contexts import *
from .Decorators import *
from .Symbols import *
from .Flags import *
from .Types import *
from .MegaPhase import MiniPhase
from .inlines import Inlines
from .ast import tpd

open class InlineVals extends MiniPhase:
    """ Check that `tree.rhs` can be right hand-side of an `inline` value definition."""
    from .ast.tpd import *
    override open def phaseName: String = InlineVals.name
    override open def description: String = InlineVals.description

    override open def checkPostCondition(tree: Tree)(using Context): Unit =
        if not ctx.erasedTypes:
            match tree:
            case (tree: ValDef): checkInlineConformant(tree)
            case _: ()

    override open def transformValDef(tree: ValDef)(using Context): Tree =
        checkInlineConformant(tree)
        tree

    private def checkInlineConformant(tree: ValDef)(using Context): Unit =
        """ Check that `tree.rhs` can be right hand-side of an `inline` value definition."""
        if tree.symbol.`is`(Inline, butNot = DeferredOrTermParamOrAccessor) and not Inlines.inInlineMethod:
            rhs = tree.rhs
            tpt = tree.tpt
            match tpt.tpe.widenTermRefExpr.dealiasKeepOpaques.normalized:
            case (tp: ConstantType):
                if not isPureExpr(rhs):
                    def details =
                        if enclosingInlineds.nonEmpty or rhs.isInstanceOf[tpd.Inlined]: i" but was: {rhs}" else: ""

                    report.error(em"inline value must be pure{details}", rhs.srcPos)
            case tp:
                if tp.typeSymbol.`is`(Opaque):
                    report.error(
                        em"The type of an `inline val` cannot be an opaque type.\n\nTo inline, consider using `inline def` instead",
                        rhs
                    )
                else if tp.derivesFrom(defn.UnitClass):
                    report.error(
                        em"`inline val` of type `Unit` is not supported.\n\nTo inline a `Unit` consider using `inline def`",
                        rhs
                    )
                else if tp.derivesFrom(defn.StringClass) or defn.ScalaValueClasses().exists(tp.derivesFrom(_)):
                    pos = if tpt.span.isZeroExtent: rhs.srcPos else: tpt.srcPos
                    report.error(em"inline value must have a literal constant type", pos)
                else if tp.derivesFrom(defn.NullClass):
                    report.error(
                        em"`inline val` with `null` is not supported.\n\nTo inline a `null` consider using `inline def`",
                        rhs
                    )
                else:
                    report.error(
                        em"inline value must contain a literal constant value.\n\nTo inline more complex types consider using `inline def`",
                        rhs
                    )

object InlineVals:
    val name: String = "inlineVals"
    val description: String = "check right hand-sides of an `inline val`s"
