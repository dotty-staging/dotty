# package dotty.tools.dotc
# package transform
from .core import *
from .MegaPhase import MiniPhase
from .dotty.tools.dotc.core.Contexts import *
from .ast import *
from .Flags import *
from .Symbols import *
from .ExplicitOuter import isOuterParamAccessor
from .collection import mutable

object CountOuterAccesses:
    val name: String = "countOuterAccesses"
    val description: String = "identify outer accessors that can be dropped"

    def mightBeDropped(sym: Symbol)(using Context) =
        """ Characterizes outer accessors and outer fields that can be dropped
            if there are no references to them from within the toplevel class
            where they are defined.
        """
        def isLocal(cls: Symbol) =
            cls.isAnonymousClass or cls.owner.isTerm
            or cls.accessBoundary(defn.RootClass).isContainedIn(cls.topLevelClass)

        (sym.`is`(OuterAccessor) or sym.isOuterParamAccessor) and isLocal(sym.owner)

open class CountOuterAccesses extends MiniPhase:
    """ Counts number of accesses to outer accessors and outer fields of
        classes that are visible only within one source file. The info
        is collected in `outerAccessCount` and used in the subsequent
        DropOuterAccessors phase
    """
    private val thisPhase: {self} = self
    from .tpd import *
    override open def phaseName: String = CountOuterAccesses.name
    override open def description: String = CountOuterAccesses.description
    override open def runsAfter: Set[String] = Set(LambdaLift.name)

    # LambdaLift can create outer paths. These need to be known in this phase.

    open val outerAccessCount = mutable.Map.empty[Symbol, Int].withDefaultValue(0)
    """ The number of times an outer accessor that might be dropped is accessed"""

    private def markAccessed(tree: RefTree)(using Context): Tree =
        sym = tree.symbol
        if CountOuterAccesses.mightBeDropped(sym): outerAccessCount(sym) += 1
        tree

    override open def transformIdent(tree: Ident)(using Context): Tree = markAccessed(tree)
    override open def transformSelect(tree: Select)(using Context): Tree = markAccessed(tree)
