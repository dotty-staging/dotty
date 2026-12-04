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

private[interactive] open class InteractiveContextBase(sourcePackage: CachedLogicalPackage) extends ContextBase:
    override #[protected]# open def newPlatform(using Context): Platform =
        if (settings.scalajs.value): new SJSPlatform(sourcePackage.value)
        else: new JavaPlatform(sourcePackage.value)
