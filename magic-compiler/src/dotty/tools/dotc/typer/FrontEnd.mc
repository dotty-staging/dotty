# package dotty.tools
# package dotc
# package typer
from .core import *
from .Run import SubPhase
from .Phases import *
from .Contexts import *
from .Symbols import *
from .ImportInfo import withRootImports
from .parsing.ParserPhase import Parser as ParserPhase
from .config.Printers import typr
from .inlines import PrepareInlineable
from .util.Stats import *
from .dotty.tools.dotc.config import Feature
from .dotty.tools.dotc.config import SourceVersion
from .magic import MagicTyper

@deprecated(message = "FrontEnd has been split into TyperPhase and Parser. Refer to one or the other.") object FrontEnd:
    # For backwards compatibility: some plugins refer to FrontEnd so that they can schedule themselves after it.
    val name: String = TyperPhase.name
