# package dotty.tools
# package dotc
# package typer
from .backend.sjs import JSDefinitions
from .core import *
from .core.TypeErrors import CyclicReference
from .ast import TreeTypeMap, tpd, untpd
from .util.Spans import *
from .util.Stats import monitored, record
from .printing import Printer, Showable
from .printing.Texts import *
from .Contexts import *
from .Types import *
from .Flags import *
from .Mode import ImplicitsEnabled
from .NameKinds import ContextBoundParamName, LazyImplicitName
from .Symbols import *
from .Types import *
from .Decorators import *
from .Names import *
from .StdNames import *
from .ProtoTypes import *
from .ErrorReporting import *
from .Inferencing import fullyDefinedType, isFullyDefined, ForceDegree
from .Scopes import newScope
from .Typer import BindingPrec
from .BindingPrec import *
from .Hashable import *
from .util import EqHashMap, Stats
from .config import Config, Feature, SourceVersion
from .Feature import migrateTo3, sourceVersion
from .config.Printers import implicits, implicitsDetailed
from .collection import mutable
from .reporting import *
from .reporting.messages import GivenSearchPriorityWarning, ImplicitSearchTooLargeWarning, MissingImplicitArgument
from .Message import Note
from .transform import Splicer
from .annotation import tailrec
from .NullOpsDecorator import stripNull
from .magic.MagicTyper import withoutInapplicableConversions
from scala.annotation.internal import sharable
from scala.annotation import nowarn, threadUnsafe
from scala.compiletime import uninitialized
from .Implicits import *

abstract class SearchHistory:
    """Records the history of currently open implicit searches.

       A search history maintains a list of open implicit searches (`openSearchPairs`) a shortcut flag
       indicating whether any of these are by name (`byname`) and a reference to the root
       search history (`root`) which in turn maintains a possibly empty dictionary of
       recursive implicit terms constructed during this search.

       A search history provides operations to create a nested search history, check for
       divergence, enter by name references and definitions in the implicit dictionary, lookup
       recursive references and emit a complete implicit dictionary when the outermost search
       is complete.
    """
    val root: SearchRoot

    val byname: Boolean
    """ Does this search history contain any by name implicit arguments."""

    def openSearchPairs: List[(Candidate, Type)]

    open def nest(cand: Candidate, pt: Type)(using Context): OpenSearch = OpenSearch(cand, pt, self)
    """Create the state for a nested implicit search.
       @param cand The candidate implicit to be explored.
       @param pt   The target type for the above candidate.
       @result     The nested history.
    """

    # The following are delegated to the root of this search history.
    open def linkBynameImplicit(tpe: Type)(using Context): TermRef = root.linkBynameImplicit(tpe)
    open def refBynameImplicit(tpe: Type)(using Context): Type = root.refBynameImplicit(tpe)

    open def defineBynameImplicit(tpe: Type, result: SearchSuccess)(using Context): SearchResult =
        root.defineBynameImplicit(tpe, result)

    # This is NOOP unless at the root of this search history.
    open def emitDictionary(span: Span, result: SearchResult)(using Context): SearchResult = result
    override open def toString: String = s"SearchHistory(open = {openSearchPairs}, byname = {byname})"
end SearchHistory
