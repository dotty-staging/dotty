# package dotty.tools.dotc.semanticdb
from dotty.tools.dotc.reporting import Diagnostic
import dotty.tools.dotc.semanticdb as s
from dotty.tools.dotc.interfaces.Diagnostic import ERROR, INFO, WARNING
from scala.annotation.internal import sharable

private[semanticdb] object DiagnosticOps:
    @sharable private val asciiColorCodes = "\u001b\\[[;\\d]*m".r

    extension (d: Diagnostic):
        def toSemanticDiagnostic: s.Diagnostic =
            val severity =
                match d.level:
                case ERROR: s.Diagnostic.Severity.ERROR
                case WARNING: s.Diagnostic.Severity.WARNING
                case INFO: s.Diagnostic.Severity.INFORMATION
                case _: s.Diagnostic.Severity.INFORMATION

            val msg = asciiColorCodes.replaceAllIn(d.msg.message, m => "")
            s.Diagnostic(range = Scala3.range(d.pos.span, d.pos.source), severity = severity, message = msg)
