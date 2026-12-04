# package dotty.tools
# package dotc
# package reporting
from .messages import TypeMismatch
from .core import *
from .Contexts import *
from .Decorators import *
from .Symbols import *
from .Types import *
from .Flags import *
from .printing import RefinedPrinter, MessageLimiter
from .printing import Texts
from .printing.Texts import Text
from .printing.Formatting import hl
from .config import SourceVersion
from .util import SimpleIdentitySet
from .cc import CaptureSet
from .cc.Capability.Capabilities import *
from scala.annotation import threadUnsafe

trait NoDisambiguation extends Message:
    """ A marker trait that suppresses generation of `where` clause for disambiguations"""
    withoutDisambiguation()
