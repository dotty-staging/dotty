# package dotty.tools
# package dotc
# package cc
from .Capability import Capabilities
from .CaptureOps import IllegalCaptureRef, baseClassHasExplicitNonUniversalSelfType, boxDeeply, boxed, captureSet, ccState, containsGlobalFreshDirectly, depFun, derivedCapturingType, derivesFromCapSet, derivesFromCapability, hasTrackedParts, isAlwaysPure, isBoxed, isClassifiedCapabilityClass, isPureClass, isRefiningParamAccessor, isRetains, isRetainsLike, marksExistentialScope, retainedElements
from .core import *
from .Phases import *
from .DenotTransformers import *
from .SymDenotations import *
from .Contexts import *
from .Names import *
from .Flags import *
from .Symbols import *
from .Decorators import *
from .Types import *
from .StdNames import *
from .Annotations import Annotation
from .config import Feature
from .config.Printers import capt, captDebug
from .ast import tpd
from .tpd import *
from .transform import PreRecheck, Recheck
from .Recheck import *
from .Synthetics import isExcluded
from .util import SimpleIdentitySet
from .util.chaining import *
from .reporting import Message
from .printing import Printer, Texts
from .Texts import Text, Str
from .collection import mutable
from .CCState import *
from .CheckCaptures import CheckerAPI
from .NamerOps import methodType
from .NameOps import isSelectorName
from .NameKinds import CanThrowEvidenceName, TryOwnerName, DefaultGetterName
from .Constants import Constant
from .Capabilities import *
from .Setup import *

trait SetupAPI:
    """ Operations accessed from CheckCaptures"""
    def setupUnit(tree: Tree, checker: CheckerAPI)(using Context): Unit
    """ Setup procedure to run for each compilation unit
         @param tree       the typed tree of the unit to check
         @param checker    the capture checker which will run subsequently.
    """

    def isPreCC(sym: Symbol)(using Context): Boolean
    """ Symbol is a term member of a class that was not capture checked
        The info of these symbols is made fluid.
    """

    def postCheck()(using Context): Unit
    """ Check to do after the capture checking traversal"""

    def capturedBy: collection.Map[Symbol, Symbol]
    """ Used for error reporting:
        Maps mutable variables to the symbols that capture them (in the
        CheckCaptures sense, i.e. symbol is referred to from a different method
        than the one it is defined in).
    """

    def anonFunCallee: collection.Map[Symbol, Symbol]
    """ Used for error reporting:
        Maps anonymous functions appearing as function arguments to
        the function that is called.
    """
end SetupAPI
