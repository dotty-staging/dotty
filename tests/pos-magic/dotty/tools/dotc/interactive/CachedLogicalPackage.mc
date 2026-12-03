# package dotty.tools
# package dotc
# package interactive
from java.net import URI
from scala.collection import *
from .dotty.tools.dotc.sbt.interfaces import ProgressCallback
from .ast import Trees, tpd
from .config import *
from .core import *
from .core.Decorators import *
from .Contexts import *
from .Names import *
from .NameOps import *
from .Symbols import *
from .SymDenotations import *
from .Trees import *
from .Types import *
from .reporting import *
from .util import *

# Assumes the context does not change; only use if this is true!
open class CachedLogicalPackage(extractor: Context ?=> Option[LogicalPackage]):
    private var cached: Option[LogicalPackage] | Null := None
    open def value(using Context): Option[LogicalPackage] = initialize(cached, cached := _, extractor)

object CachedLogicalPackage:
    val none: CachedLogicalPackage = CachedLogicalPackage(_ ?=> `None`)
