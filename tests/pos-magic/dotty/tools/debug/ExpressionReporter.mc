# package dotty.tools.debug
from dotty.tools.dotc.core.Contexts import *
import dotty.tools.dotc.reporting.AbstractReporter
import dotty.tools.dotc.reporting.Diagnostic

private class ExpressionReporter(reportError: String => Unit) extends AbstractReporter:
    # Debugging: println(messageAndPos(dia))
    override def doReport(dia: Diagnostic)(using Context): Unit =
        match dia:
        case (error: Diagnostic.Error): reportError(stripColor(messageAndPos(error)))
        # TODO report the warnings in the expression
        case _: ()
