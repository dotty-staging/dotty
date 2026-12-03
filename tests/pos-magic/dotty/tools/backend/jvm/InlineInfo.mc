# package dotty.tools
# package backend
# package jvm
from java.util.concurrent import ConcurrentHashMap
from .org.objectweb import asm
from .dotty.tools.backend.jvm.BTypes import InternalName
from .dotty.tools.backend.jvm.BTypes.ClassBType import runtimeNullInternalName
from .dotty.tools.backend.jvm.opt import InlineInfoAttribute, OptimizerWarning
from .dotty.tools.dotc.core import Definitions
from scala.collection import SortedMap
from .org.objectweb.asm import Opcodes

case class InlineInfo(isEffectivelyFinal: Boolean, sam: Option[String], methodInfos: collection.SortedMap[(String, String), MethodInlineInfo], warning: Option[OptimizerWarning], isAccessible: Boolean)
"Metadata about a ClassBType, used by the inliner.\n\nMore information may be added in the future to enable more elaborate inline heuristics.\nNote that this class should contain information that can only be obtained from the ClassSymbol.\nInformation that can be computed from the ClassNode should be added to the call graph instead.\n\n@param isEffectivelyFinal True if the class cannot have subclasses: final classes, module\n                          classes.\n\n@param sam                If this class is a SAM type, the SAM's \"\\$name\\$descriptor\".\n@param methodInfos        The [[MethodInlineInfo]]s for the methods declared in this class.\n                          The map is indexed by the string s\"\\$name\\$descriptor\" (to\n                          disambiguate overloads).\n\n@param warning            Contains a warning message if an error occurred when building this\n                          InlineInfo, for example if some classfile could not be found on\n                          the classpath. This warning can be reported later by the inliner.\n\n@param isAccessible       Whether this class's internals can be inlined into callsites, i.e.,\n                          it is exported from a public module."

object InlineInfo:
    val empty =
        InlineInfo(
            isEffectivelyFinal = False,
            sam = `None`,
            methodInfos = SortedMap.empty,
            warning = `None`,
            isAccessible = False
        )
