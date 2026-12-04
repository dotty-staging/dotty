# package dotty
# package tools
# package dotc
# package reporting
from .messages import PatternMatchExhaustivity
from java.io import File as JFile, *
from java.nio.file.Files import readAllLines
from java.text import SimpleDateFormat
from java.util import Date
from .core.Contexts import *
from .core.Decorators import *
from .interfaces.Diagnostic import ERROR, WARNING
from .io import AbstractFile
from .util import SourcePosition
from .Diagnostic import *
from scala.collection import mutable
from scala.compiletime import uninitialized
from scala.io import Codec
from scala.jdk.CollectionConverters import *

open class TestConsoleReporter(writer: PrintWriter) extends ConsoleReporter(None, writer):
    # Report even info-level diagnostics if they've been explicitly enabled by -Ylog
    def isDiagnosticRelevant(dia: Diagnostic)(using Context): Boolean =
        dia.level >= WARNING or ctx.settings.Ylog.value.containsPhase(ctx.phase)

    override open def doReport(dia: Diagnostic)(using Context): Unit =
        """ Print the message with the given position indication."""
        if isDiagnosticRelevant(dia): printMessage(messageAndPos(dia)) else: echoMessage(messageAndPos(dia))
