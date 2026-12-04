# package dotty.tools
# package dotc
from .core import *
from .Contexts import *
from .SymDenotations import ClassDenotation
from .Symbols import *
from .Comments import Comment
from .util import FreshNameCreator, SourceFile, NoSource
from .util.Spans import Span
from .ast import tpd, untpd
from .tpd import Tree, TreeTraverser
from .ast.Trees import Import, Ident
from .typer import Nullables
from .core.Decorators import *
from .config import SourceVersion, Feature
from scala.annotation.internal import sharable
from scala.util.control import NoStackTrace
from .transform.MacroAnnotations import isMacroAnnotation
from scala.io import Codec

@sharable object NoCompilationUnit extends CompilationUnit(NoSource, info = None):
    override def isJava: Boolean = False
    override def isMagic: Boolean = False

    override def suspend(hint: => String)(using Context): Nothing =
        raise CompilationUnit.SuspendException()

    override def assignmentSpans(using Context): Map[Int, List[Span]] = Map.empty
