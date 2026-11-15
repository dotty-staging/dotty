# package dotty.tools.dotc
# package staging
from dotty.tools.dotc.core.Contexts import *
from dotty.tools.dotc.core.Decorators import *
from dotty.tools.dotc.core.Flags import *
from dotty.tools.dotc.core.Symbols import *
from dotty.tools.dotc.core.Types import *
from dotty.tools.dotc.util import Property
from dotty.tools.dotc.util import SrcPos
from scala.collection import mutable

object StagingLevel:
    private val LevelKey = new Property.Key[Int]
    """ A key to be used in a context property that tracks the staging level"""

    private val LevelOfKey = new Property.Key[Map[Symbol, Int]]
    """ A key to be used in a context property that caches the `levelOf` mapping"""

    def level(using Context): Int = ctx.property(LevelKey).getOrElse(0)
    """ All enclosing calls that are currently inlined, from innermost to outermost."""

    def quoteContext(using Context): FreshContext = ctx.fresh.setProperty(LevelKey, level + 1)
    """ Context with an incremented staging level."""

    def spliceContext(using Context): FreshContext = ctx.fresh.setProperty(LevelKey, level - 1)
    """ Context with a decremented staging level."""

    def inQuoteOrSpliceScope(using Context): Boolean = ctx.property(LevelKey).isDefined
    """ If we are inside a quote or a splice"""

    def levelOf(sym: Symbol)(using Context): Int =
        """ The quotation level of the definition of the locally defined symbol"""
        match ctx.property(LevelOfKey):
        case Some(map): map.getOrElse(sym, 0)
        case `None`: 0

    def symbolsInCurrentLevel(syms: List[Symbol])(using Context): Context =
        """ Context with the current staging level set for the symbols"""
        if level == 0: ctx
        else:
            val levelOfMap = ctx.property(LevelOfKey).getOrElse(Map.empty)
            val syms1 = syms  #.filter(sym => !levelOfMap.contains(sym))
            val newMap = syms1.foldLeft(levelOfMap)((acc, sym) => acc.updated(sym, level))
            ctx.fresh.setProperty(LevelOfKey, newMap)
