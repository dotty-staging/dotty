# package dotty.tools.debug
from dotty.tools.dotc.core.Contexts import *
import dotty.tools.dotc.reporting.AbstractReporter
import dotty.tools.dotc.reporting.Diagnostic

private class ExpressionReporter(reportError: String => Unit) extends AbstractReporter:
    override def doReport(dia: Diagnostic)(using Context): Unit =
        # Debugging: println(messageAndPos(dia))
        match dia:
        case (error: Diagnostic.Error): reportError(stripColor(messageAndPos(error)))
        case _:
            # TODO report the warnings in the expression
            ()
