# package dotty.tools
# package dotc
# package reporting
from collection import mutable
from core.Contexts import Context
from Diagnostic import *

class ExploringReporter extends StoreReporter(None, fromTyperState = False):
    """ A re-usable Reporter used in Contexts#explore"""
    infos := new mutable.ListBuffer[Diagnostic]
    override def hasUnreportedErrors: Boolean = infos.nn.exists(_.isInstanceOf[Error])

    override def removeBufferedMessages: List[Diagnostic] =
        try: infos.nn.toList
        finally: reset()

    override def mapBufferedMessages(f: Diagnostic => Diagnostic): Unit = infos.nn.mapInPlace(f)

    def reset(): Unit =
        infos.nn.clear()
        clearReportedLoadingFailures()
end ExploringReporter
