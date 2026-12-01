# package dotty.tools.dotc.core
from .dotty.tools import initialize
from .dotty.tools.io import AbstractFile

#[* The source or class file from which this class or the class containing
 *  this symbol was generated. ]#

# Lazy because such information requires reading files, but is not needed from many compilation units.
open class CompilationUnitInfo(open val associatedFile: AbstractFile | Null, tastyInfoLoader: () => Option[TastyInfo] = () => `None`):
    """ Information about the compilation unit of a class symbol."""
    private var cachedTastyInfo: Option[TastyInfo] | Null := None

    open def tastyInfo: Option[TastyInfo] =
        """ Information about the TASTy from which this class was loaded.
            [[None]] if not loaded from TASTy.
        """
        initialize(cachedTastyInfo, cachedTastyInfo := _, tastyInfoLoader())
