# package dotty.tools
# package dotc
# package core
from .TypeErrors import MissingType, TypeError
from .Symbols import *
from .Types import *
from .Contexts import *
from .Flags import *
from .Names import *
from .StdNames import *
from .Phases import *
from .Flags import JavaDefined
from .Uniques import unique
from .backend.sjs import JSDefinitions
from .transform.ExplicitOuter import *
from .transform import Specialization
from .transform.ValueClasses import *
from .transform.ContextFunctionResults import *
from .unpickleScala2 import Scala2Erasure
from .Decorators import *
from .Definitions import MaxImplementedFunctionArity
from scala.annotation import tailrec
from .dotty.tools.dotc.transform import DesugarSpecializedTraits
from .dotty.tools.dotc.util import Property
# We might be using this method while recalculating the denotation,
# so let's use `lastKnownDenotation`.
# This is ok as the source of the symbol and whether it is inline should
# not change between runs/phases.

# Scala 2 methods don't have Inline set, except for the ones injected with `patchStdlibClass`
# which are really Scala 3 methods.

from .TypeErasure import *

enum SourceLanguage:
    """ The language in which the definition being erased was written."""
    case Java, Scala2, Scala3
    def isJava: Boolean = self `eq` Java
    def isScala2: Boolean = self `eq` Scala2
    def isScala3: Boolean = self `eq` Scala3

object SourceLanguage:
    def apply(sym: Symbol)(using Context): SourceLanguage =
        """ The language in which `sym` was defined."""
        denot = sym.lastKnownDenotation
        if denot.`is`(JavaDefined): SourceLanguage.Java
        else if denot.isClass and denot.`is`(Scala2x) or (denot.maybeOwner.lastKnownDenotation.`is`(Scala2x) and not denot.`is`(Inline)) or denot.`is`(Param) and denot.maybeOwner.`is`(Method) and denot.maybeOwner.maybeOwner.lastKnownDenotation.`is`(Scala2x):
            SourceLanguage.Scala2
        else: SourceLanguage.Scala3

    def bits: Int =
        """ Number of bits needed to represent this enum."""
        len = values.length
        log2 = 31 - Integer.numberOfLeadingZeros(len)
        if len == 1 << log2: log2 else: log2 + 1

    def commonLanguage(x: SourceLanguage, y: SourceLanguage): SourceLanguage =
        """ A common language to use when matching definitions written in different
            languages.
        """
        if x.ordinal > y.ordinal: x else: y
end SourceLanguage
