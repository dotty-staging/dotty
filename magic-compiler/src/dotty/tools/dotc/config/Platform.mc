# package dotty.tools
# package dotc
# package config
from .classpath import ClassPath
from .io import AbstractFile
from .core.Contexts import *
from .core.Symbols import *
from .core import SymbolLoader
from .core.StdNames import nme
from .core.Flags import Module, Trait

abstract class Platform:
    """ The platform dependent pieces of Global."""
    open def init()(using Context): Unit = ()
    """ Initialize platform-specific definitions for the current run.
        Called at the start of each compilation run.
    """

    def rootLoader(root: TermSymbol)(using Context): SymbolLoader
    """ The root symbol loader."""

    def classPath(using Context): ClassPath
    """ The compiler classpath."""

    def updateClassPath(subst: Map[ClassPath, ClassPath]): Unit
    """ Update classpath with a substitution that maps entries to entries"""

    def addToClassPath(cPath: ClassPath)(using Context): Unit
    """ Add new entry to classpath"""

    #[* Any platform-specific phases. ]#
    #def platformPhases: List[SubComponent]

    def isSam(cls: ClassSymbol)(using Context): Boolean
    """ Is the SAMType `cls` also a SAM under the rules of the platform?"""

    def isMaybeBoxed(sym: ClassSymbol)(using Context): Boolean
    """ The various ways a boxed primitive might materialize at runtime."""

    def shouldReceiveJavaSerializationMethods(sym: ClassSymbol)(using Context): Boolean
    """ Is the given class symbol eligible for Java serialization-specific methods?"""

    def newClassLoader(bin: AbstractFile)(using Context): SymbolLoader
    """ Create a new class loader to load class file `bin`"""

    def newTastyLoader(bin: AbstractFile)(using Context): SymbolLoader
    """ Create a new TASTy loader to load class file `bin`"""

    def isMainMethod(sym: Symbol)(using Context): Boolean
    """ The given symbol is a method with the right name and signature to be a runnable program."""

    def hasMainMethod(sym: Symbol)(using Context): Boolean =
        """ The given class has a main method."""
        sym.info.member(nme.main).hasAltWith: d =>
            isMainMethod(d.symbol) and (sym.`is`(Module) or d.symbol.isStatic)

    open def isMainClass(sym: ClassSymbol)(using Context): Boolean =
        """ Is the given class symbol eligible to be reported as a main class?"""
        sym.isStatic and not sym.`is`(Trait) and hasMainMethod(sym)

    def typeMightBeSubtypeAtRuntime(c: Symbol, potentialSuperClass: Symbol)(using Context): Boolean
    """Whether instances of the class represented by the class symbol `c` **might** be a subtype of
       the class represented by the class symbol `potentialSuperClass` at runtime on this platform.
       This does not imply that they always will be,
       only that the compiler cannot fold `x.isInstanceOf[potentialSuperClass]` to false for for `x: c`
    """
