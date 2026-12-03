# package dotty.tools.dotc
# package core
# package tasty
from java.util import UUID
from .dotty.tools.tasty import TastyFormat, TastyVersion, TastyBuffer, TastyReader, TastyHeaderUnpickler, UnpicklerConfig
from .dotty.tools.tasty.besteffort import BestEffortTastyHeaderUnpickler
from .dotty.tools.tasty.besteffort.BestEffortTastyHeaderUnpickler import BestEffortTastyHeader
from .TastyFormat.NameTags import *
from .TastyFormat import nameTagToString
from .TastyBuffer import NameRef
from scala.collection import mutable
from .Names import TermName, termName, EmptyTermName
from .NameKinds import *
from .dotty.tools.tasty import TastyHeader
from .TastyUnpickler import *
case class CommonTastyHeader(uuid: UUID, majorVersion: Int, minorVersion: Int, experimentalVersion: Int, toolingVersion: String)

object CommonTastyHeader:
    def apply(h: TastyHeader): CommonTastyHeader =
        CommonTastyHeader(h.uuid, h.majorVersion, h.minorVersion, h.experimentalVersion, h.toolingVersion)

    def apply(h: BestEffortTastyHeader): CommonTastyHeader =
        CommonTastyHeader(h.uuid, h.majorVersion, h.minorVersion, h.experimentalVersion, h.toolingVersion)
