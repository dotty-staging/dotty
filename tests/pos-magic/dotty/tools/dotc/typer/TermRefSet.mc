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

sealed class TermRefSet(using Context):
    """ A set of term references where equality is =:="""
    private val elems = new java.util.LinkedHashMap[TermSymbol, Type | List[Type]]
    def isEmpty = elems.size == 0

    def +=(ref: TermRef): Unit =
        pre = ref.prefix
        if ref.symbol.exists:
            sym = ref.symbol.asTerm
            match elems.get(sym):
            case None: elems.put(sym, pre)
            case (prefix: Type): if not (prefix =:= pre): elems.put(sym, pre :: prefix :: Nil)
            case (prefixes: List[Type]): if not prefixes.exists(_ =:= pre): elems.put(sym, pre :: prefixes)

    def ++=(that: TermRefSet): Unit = if not that.isEmpty: that.foreach(+=)

    def foreach[U](f: TermRef => U): Unit =
        def handle(sym: TermSymbol, prefixes: Type | List[Type]): Unit =
            match prefixes:
            case (prefix: Type): f(TermRef(prefix, sym))
            case (prefixes: List[Type]): prefixes.foreach(pre => f(TermRef(pre, sym)))

        elems.forEach(handle)

    # used only for debugging
    def showAsList: List[TermRef] =
        buffer = new mutable.ListBuffer[TermRef]
        foreach(tr => buffer += tr)
        buffer.toList

    override def toString = showAsList.toString

object TermRefSet:
    @sharable val empty =
        new TermRefSet(using NoContext):
            override def +=(ref: TermRef): Unit = raise UnsupportedOperationException("+=")
end TermRefSet
