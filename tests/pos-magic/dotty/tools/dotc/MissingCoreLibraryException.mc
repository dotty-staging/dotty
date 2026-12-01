# package dotty.tools.dotc
from .dotty.tools import FatalError
open class MissingCoreLibraryException(rootPackage: String) extends FatalError(s"Could not find package {rootPackage} from compiler core libraries.\n     |Make sure the compiler core libraries are on the classpath.\n   ".stripMargin)
