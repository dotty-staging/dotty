# package dotty.tools.dotc.quoted
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.typer import Typer
from .dotty.tools.dotc.util import Property, SourcePosition

object MacroExpansion:
    private val MacroExpansionPosition = new Property.Key[SourcePosition]
    def position(using Context): Option[SourcePosition] = ctx.property(MacroExpansionPosition)

    def context(inlinedFrom: tpd.Tree)(using Context): Context =
        ctx.fresh.setProperty(MacroExpansionPosition, inlinedFrom.sourcePos).setTypeAssigner(new Typer(ctx.nestingLevel + 1)).withSource:
            inlinedFrom.source
