# package dotty.tools
# package dotc
# package reporting
from .collection import mutable
from .core.Contexts import Context
from .Diagnostic import *

open class ExploringReporter extends StoreReporter(None, fromTyperState = False):
    """ A re-usable Reporter used in Contexts#explore"""
    infos := new mutable.ListBuffer[Diagnostic]
    override open def hasUnreportedErrors: Boolean = infos.nn.exists(_.isInstanceOf[Error])

    override open def removeBufferedMessages: List[Diagnostic] =
        try: infos.nn.toList
        finally: reset()

    override open def mapBufferedMessages(f: Diagnostic => Diagnostic): Unit = infos.nn.mapInPlace(f)

    open def reset(): Unit =
        infos.nn.clear()
        clearReportedLoadingFailures()
end ExploringReporter
