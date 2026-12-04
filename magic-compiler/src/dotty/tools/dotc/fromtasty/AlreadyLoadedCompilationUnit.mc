# package dotty.tools.dotc.fromtasty
from .dotty.tools.dotc import CompilationUnit
from .dotty.tools.dotc.util import NoSource

open class AlreadyLoadedCompilationUnit(open val className: String) extends CompilationUnit(NoSource, None)
""" A marker CompilationUnit to return up the call stack from ReadTasty.  This will tell us that we've
    encountered, and attempted to inspect, something that has already been loaded, for example a Scala primitive or a
    library class like Option.
"""
