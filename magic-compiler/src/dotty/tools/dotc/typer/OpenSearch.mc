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

case class OpenSearch(cand: Candidate, pt: Type, outer: SearchHistory)(using Context) extends SearchHistory:
    val root = outer.root
    val byname = outer.byname or pt.isByName
    def openSearchPairs = (cand, pt) :: outer.openSearchPairs
    # The typeSize and coveringSet of the current search.
    # Note: It is important to cache size and covering sets since types
    # in search histories can contain type variables that can be instantiated
    # by nested implicit searches, thus leading to types in search histories
    # that grow larger the deeper the search gets. This can mask divergence.
    # An example is in neg/9504.scala
    lazy val typeSize = pt.typeSize
    lazy val coveringSet = pt.coveringSet
end OpenSearch
