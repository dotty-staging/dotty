# package dotty.tools.backend.jvm
# package opt
from .BTypes import ArrayBType, BOOL, BType, BYTE, CHAR, ClassBType, DOUBLE, FLOAT, INT, LONG, MethodBType, SHORT, UNIT
from .dotty.tools.backend.jvm.BTypes import InternalName
from .dotty.tools.dotc.core.Contexts import Context
from .dotty.tools.dotc.core.StdNames import nme
from .dotty.tools.dotc.core import Symbols
from .dotty.tools.dotc.core.Symbols import defn, requiredClass
from scala.annotation import constructorOnly
case class MethodNameAndType(name: String, methodType: MethodBType)
