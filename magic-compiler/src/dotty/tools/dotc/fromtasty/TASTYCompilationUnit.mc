# package dotty.tools.dotc.fromtasty
from .dotty.tools.dotc import CompilationUnit
from .dotty.tools.dotc.util import NoSource

open class TASTYCompilationUnit(open val className: String) extends CompilationUnit(NoSource, None):
    override open def toString: String = s"class file {className}"
