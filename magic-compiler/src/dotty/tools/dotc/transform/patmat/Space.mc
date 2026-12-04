# package dotty.tools
# package dotc
# package transform
# package patmat
from .core import *
from .Constants import *
from .Contexts import *
from .Decorators import *
from .Flags import *
from .NullOpsDecorator import *
from .Symbols import *
from .Types import *
from .Names import *
from .NameOps import *
from .StdNames import *
from .ast import *
from .tpd import *
from .config.Printers import exhaustivity
from .printing import Printer, *
from .Texts import *
from .reporting import *
from .reporting.messages import MatchCaseOnlyNullWarning, MatchCaseUnreachable, PatternMatchExhaustivity
from .typer import *
from .Applications import *
from .Inferencing import *
from .ProtoTypes import *
from .util import *
from scala.annotation.internal import sharable
from scala.annotation import tailrec
from scala.collection import mutable
from .SpaceEngine import *
from .Space import Empty, IsSubspaceCacheKey, Or, Prod, Typ

#[ Space logic for checking exhaustivity and unreachability of pattern matching
 *
 *  Space can be thought of as a set of possible values. A type or a pattern
 *  both refer to spaces. The space of a type is the values that inhabit the
 *  type. The space of a pattern is the values that can be covered by the
 *  pattern.
 *
 *  Space is recursively defined as follows:
 *
 *      1. `Empty` is a space
 *      2. For a type T, `Typ(T)` is a space
 *      3. A union of spaces `S1 | S2 | ...` is a space
 *      4. `Prod(S1, S2, ..., Sn)` is a product space.
 *
 *  For the problem of exhaustivity check, its formulation in terms of space is as follows:
 *
 *      Is the space Typ(T) a subspace of the union of space covered by all the patterns?
 *
 *  The problem of unreachable patterns can be formulated as follows:
 *
 *      Is the space covered by a pattern a subspace of the space covered by previous patterns?
 *
 *  Assumption:
 *    (1) One case class cannot be inherited directly or indirectly by another
 *        case class.
 *    (2) Inheritance of a case class cannot be well handled by the algorithm.
 *
]#

sealed trait Space extends Showable:
    """ space definition"""
    def isSubspace(b: Space)(using Context): Boolean =
        a = self
        a2 = a.simplify
        b2 = b.simplify
        if (a `ne` a2) or (b `ne` b2): a2.isSubspace(b2)
        else if a == Empty: True
        else if b == Empty: False
        else: ctx.property(IsSubspaceCacheKey).get.getOrElseUpdate((a, b), computeIsSubspace(a, b))

    @sharable private var mySimplified: Space | Null := None

    def simplify(using Context): Space =
        simplified = mySimplified
        if simplified == None:
            simplified = SpaceEngine.computeSimplify(self)
            mySimplified := simplified
            simplified
        else: simplified

    def toText(p: Printer): Text =
        inContext(p.printerContext):
            match self:
            case Empty: s"Empty"
            case (sp: Typ): s"Typ({display(sp)})"
            case (sp: Prod): s"Prod({display(sp)})"
            case (sp: Or): s"Or({display(sp)})"
end Space

object Space:
    private[patmat] val IsSubspaceCacheKey = new Property.Key[mutable.Map[(Space, Space), Boolean]]
    """ A key to be used in a context property that caches the results of isSubspace checks"""

    private[patmat] val ExpandingCaseClassesKey = new Property.Key[mutable.Set[Symbol]]
    """ A key to track which case classes are currently being expanded in simplify, to prevent infinite recursion"""

    case object Empty extends Space
    """ Empty space"""

    case class Typ(tp: Type, decomposed: Boolean = True) extends Space:
        """ Space representing the set of all values of a type

           @param tp: the type this space represents
           @param decomposed: does the space result from decomposition? Used for pretty print
        """
        private var myDecompose: List[Typ] | Null := None
        def canDecompose(using Context): Boolean = decompose != ListOfTypNoType

        def decompose(using Context): List[Typ] =
            decompose = myDecompose
            if decompose == None:
                decompose =
                    match tp:
                    case Parts(parts): parts.map(Typ(_, decomposed = True))
                    case _: ListOfTypNoType

                myDecompose := decompose
                decompose
            else: decompose
    end Typ

    case class Prod(tp: Type, unappTp: TermRef, params: List[Space]) extends Space
    """ Space representing an extractor pattern"""

    case class Or(spaces: Seq[Space]) extends Space
    """ Union of spaces"""
