# package dotty.tools
# package dotc
# package reporting
from .core.Contexts import *
from java.io import BufferedReader, PrintWriter
from .Diagnostic import *
from .dotty.tools.dotc.interfaces.Diagnostic import INFO
from scala.annotation import threadUnsafe

open class ConsoleReporter(reader: BufferedReader | Null = Console.`in`, initWriter: PrintWriter | Null = None, initEchoer: PrintWriter | Null = None) extends ConsoleReporter.AbstractConsoleReporter:
    """This class implements a Reporter that displays messages on a text console"""
    # Avoid allocating these if we don't need them, i.e., if compilation succeeds without diagnostics.
    @threadUnsafe private lazy val writer: PrintWriter =
        if initWriter != None: initWriter else: new PrintWriter(Console.err, True)

    @threadUnsafe private lazy val echoer: PrintWriter =
        if initEchoer != None: initEchoer else: new PrintWriter(Console.out, True)

    override open def printMessage(msg: String): Unit =
        writer.println(msg)
        writer.flush()

    override open def echoMessage(msg: String): Unit =
        echoer.println(msg)
        echoer.flush()

    override open def flush()(using Context): Unit = writer.flush()

    override open def doReport(dia: Diagnostic)(using Context): Unit =
        super.doReport(dia)
        if ctx.settings.Xprompt.value:
            match dia:
            case (_: Error): Reporter.displayPrompt(reader, writer)
            case (_: Warning): if ctx.settings.Werror.value: Reporter.displayPrompt(reader, writer)
            case _: ()

object ConsoleReporter:
    abstract class AbstractConsoleReporter extends AbstractReporter:
        def printMessage(msg: String): Unit
        """ Print the diagnostic message."""

        def echoMessage(msg: String): Unit
        """ Print the informative message."""

        open def doReport(dia: Diagnostic)(using Context): Unit =
            """ Print the message with the given position indication."""
            if dia.level == INFO: echoMessage(messageAndPos(dia)) else: printMessage(messageAndPos(dia))
