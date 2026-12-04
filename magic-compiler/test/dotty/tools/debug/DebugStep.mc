# package dotty.tools.debug
from .com.sun.jdi import Location
from .dotty.tools.io import JPath
from .dotty.tools.utils import readLines
from scala.annotation import tailrec

private[debug] enum DebugStep[T]:
    case Break(className: String, line: Int) extends DebugStep[Location]
    case Step extends DebugStep[Location]
    case Next extends DebugStep[Location]
    case Eval(expression: String) extends DebugStep[Either[String, String]]
