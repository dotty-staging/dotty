# package dotty.tools
# package dotc
# package core
from .TypeErrors import TypeError
from java.io import IOException, File
from java.nio.channels import ClosedByInterruptException
from .dotty.tools.dotc.classpath import ClassPath, ClassRepresentation, PackageNameUtils
from .dotty.tools.io import AbstractFile
from .Contexts import *
from .Symbols import *
from .Flags import *
from .SymDenotations import *
from .Types import *
from .Scopes import *
from .Names import *
from .NameOps import *
from .StdNames import *
from .classfile import ClassfileParser
from .Decorators import *
from .util import NoSourcePosition, Stats
from .reporting import Diagnostic, Message, trace
from .ast.Desugar import desugar
from .parsing.JavaParsers import OutlineJavaParser
from .parsing.Parsers import OutlineParser
from .dotty.tools.tasty import UnpickleException
from .dotty.tools.tasty.besteffort import BestEffortTastyHeaderUnpickler

open class SourcefileLoader(srcfile: AbstractFile) extends SymbolLoader:
    open def description(using Context): String = "source file " + srcfile.toString
    open def compilationUnitInfo: CompilationUnitInfo | Null = CompilationUnitInfo(srcfile)

    open def doComplete(root: SymDenotation)(using Context): Unit =
        ctx.run.nn.lateCompile(srcfile, typeCheck = ctx.settings.YretainTrees.value)
