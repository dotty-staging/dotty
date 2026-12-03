# package dotty.tools
# package dotc
# package semanticdb
from .core.Symbols import *
from .core.Contexts import Context
from .core.Types import *
from .core.Types import Type
from .core.Annotations import Annotation
from .core import Flags
from .core.Names import Name
from .core.StdNames import tpnme
from .collection import mutable
from .dotty.tools.dotc import semanticdb as s
from .Scala3 import FakeSymbol, SemanticSymbol, WildcardTypeSymbol, TypeParamRefSymbol, TermParamRefSymbol, RefinementSymbol
from .dotty.tools.dotc.util.chaining import *

private[semanticdb] object SymbolScopeOps:
    extension (syms: List[SemanticSymbol]):
        def sscope(using linkMode: LinkMode)(using SemanticSymbolBuilder, TypeOps, Context): s.Scope =
            match linkMode:
            case LinkMode.SymlinkChildren: s.Scope(symlinks = syms.map(_.symbolName))
            case LinkMode.HardlinkChildren: s.Scope(hardlinks = syms.map(_.symbolInfo(Set.empty)))

        def sscopeOpt(using LinkMode, SemanticSymbolBuilder, TypeOps, Context): Option[s.Scope] =
            if syms.nonEmpty: Some(syms.sscope) else: `None`
