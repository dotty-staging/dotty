# package dotty.tools.dotc.transform
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.transform.MegaPhase import MiniPhase
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Decorators import i
from .dotty.tools.dotc.core.Decorators import className
from .dotty.tools.dotc.core.Symbols import Symbol, ClassSymbol, newNormalizedClassSymbol
from .dotty.tools.dotc import CompilationUnit
from .dotty.tools.dotc.core.StdNames import *
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc.core import Flags
from .dotty.tools.dotc.core.Symbols import newClassSymbol
from scala.Function import const
from .dotty.tools.dotc.core.Names import TypeName
from .dotty.tools.dotc.core.Symbols import TypeSymbol
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.ast import untpd
from .dotty.tools.dotc.core.Symbols import defn
from .dotty.tools.dotc.core.Flags import EmptyFlags
from .dotty.tools.dotc.ast import TreeTypeMap
from .dotty.tools.dotc.core.Scopes import EmptyScope
from .dotty.tools.dotc.core.StdNames.str import SPECIALIZED_TRAIT_SUFFIX
from .dotty.tools.dotc.core.Names import Name
from .tpd import *
from scala.collection import mutable
from scala.annotation import unspecialized
from .dotty.tools.dotc.typer import Synthesizer
from .dotty.tools.dotc.core import NameKinds
from .dotty.tools.dotc.core.Flags import GivenOrImplicit
from .dotty.tools.dotc.core.NameKinds import ContextBoundParamName
from .dotty.tools.dotc.core.NameKinds import FlatName
from .dotty.tools.dotc.inlines import Inlines
from .dotty.tools.dotc.util.Spans import Span
from .dotty.tools.dotc import report
from .dotty.tools.dotc.core.Flags import InlineTrait
from .dotty.tools.dotc.core.Annotations import Annotation
from .dotty.tools.dotc.core.Constants import Constant
from .dotty.tools.dotc.util import SrcPos
from .dotty.tools.dotc.core.Decorators import nestedMap
from .dotty.tools.dotc.core.NameOps import expandedName
from .dotty.tools.dotc.core.DenotTransformers import DenotTransformer
from .dotty.tools.dotc.core.Denotations import SingleDenotation
from .dotty.tools.dotc.core.Flags import InlineMethod
from .dotty.tools.dotc.core.DenotTransformers import IdentityDenotTransformer
from .dotty.tools.dotc.core.Names import TermName
from .dotty.tools.dotc.util.Spans import spanCoord
from .dotty.tools.dotc.util.Spans import NoSpan
from .dotty.tools.dotc.transform.DesugarSpecializedTraits import specializationOf
from .dotty.tools.dotc.transform.DesugarSpecializedTraits import isTopClass
from .dotty.tools.dotc.reporting.messages import VarianceInSpecializedTraitsLimitation
from .dotty.tools.dotc.transform.DesugarSpecializedTraits import isTopClassOrNothing
from .dotty.tools.dotc.inlines.Inlines import InlineTraitState
from .dotty.tools.dotc.core.Decorators import em

#[
  Stores the specializations we have found in the program and the symbols for the interface traits and implementation classes
  that will replace them. We generate these symbols when we enter the specializations into the cache, via the functions
  we store in genInterfaceSymbol and genImplementationSymbol.

  Model: Contains two levels:
           - interface/implementation symbols we have found since the last installNewInterface/ImplementationSymbols call
            (i.e. typically on this iteration) ("new")
           - Those we found prior to that call, that were thus installed by it or previously

  Invariant: (newImplementationSymbols ∪ implementationSymbols) ⊆ (interfaceSymbols ∪ newInterfaceSymbols) except
  for the "erased" implementationsclass Foo$impl which correspond to the ordinary erased interface Foo which is not stored.
]#
object SpecializationCache:
    enum CacheKind:
        case Interface
        case Implementation

    type Key = (CacheKind, Specialization)
    type SymbolMap = Map[Key, ClassSymbol]

open class SpecializationCache(private val parent: Option[SpecializationCache] = `None`):
    from .SpecializationCache import *
    from .CacheKind import *
    private var symbols: SpecializationCache.SymbolMap := Map.empty

    open def getInterfaceSymbols: List[(Specialization, ClassSymbol)] =
        symbols.toList.flatMap:
            case ((Interface, s), cls): Some((s, cls))
            case _: `None`

    open def getImplementationSymbols: List[(Specialization, Option[ClassSymbol], ClassSymbol)] =
        symbols.flatMap:
            case ((Implementation, k), v): Some((k, get(Interface, k), v))
            case _: `None`
        .toList

    open def get(kind: CacheKind, spec: Specialization): Option[ClassSymbol] = get((kind, spec))
    open def get(key: Key): Option[ClassSymbol] = symbols.get(key).orElse(parent.flatMap(_.get(key)))
    open def add(kind: CacheKind, spec: Specialization, cls: ClassSymbol): Unit = add((kind, spec), cls)
    open def add(key: Key, cls: ClassSymbol): Unit = symbols += (key, cls)
    open def contains(kind: CacheKind, spec: Specialization): Boolean = contains((kind, spec))
    open def contains(key: Key): Boolean = symbols.contains(key) or parent.exists(_.contains(key))
    open def mergeFrom(child: SpecializationCache) = symbols := symbols ++ child.symbols
end SpecializationCache
