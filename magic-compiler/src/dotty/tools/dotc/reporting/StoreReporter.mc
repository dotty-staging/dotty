# package dotty.tools
# package dotc
# package reporting
from .core.Contexts import *
from .collection import mutable
from .config.Printers import typr
from .Diagnostic import *

open class StoreReporter(outer: Reporter | Null = Reporter.NoReporter, fromTyperState: Boolean = False) extends Reporter:
    """ This class implements a Reporter that stores all messages

       Beware that this reporter can leak memory, and force messages in two
       scenarios:

       - During debugging `config.Printers.typr` is set from `noPrinter` to `new
         Printer`, which forces the message
       - The reporter is not flushed and the message containers capture a
         `Context` (about 4MB)
    """
    #[protected]# var infos: mutable.ListBuffer[Diagnostic] | Null := None

    override open def doReport(dia: Diagnostic)(using Context): Unit =
        typr.println(s">>>> StoredError: {dia.message}")  # !!! DEBUG
        infos1 = initialize(infos, infos := _, new mutable.ListBuffer)
        infos1 += dia

    override open def hasUnreportedErrors: Boolean =
        outer != None and:
            match infos:
            case None: False
            case _ as `is`: `is`.exists(_.isInstanceOf[Error])

    override open def hasStickyErrors: Boolean =
        match infos:
        case None: False
        case _ as `is`: `is`.exists(_.isInstanceOf[StickyError])

    override open def removeBufferedMessages: List[Diagnostic] =
        match infos:
        case None: Nil
        case _ as `is`:
            try: `is`.toList
            finally: infos := None

    override open def mapBufferedMessages(f: Diagnostic => Diagnostic): Unit =
        match infos:
        case None: ()
        case _ as `is`: `is`.mapInPlace(f)

    override open def pendingMessages: List[Diagnostic] =
        match infos:
        case None: Nil
        case _ as `is`: `is`.toList

    override open def errorsReported: Boolean = hasErrors or (outer != None and outer.errorsReported)

    # If this is a TyperState buffering reporter then buffer the messages,
    # so that then only when the messages are unbuffered (when the reporter if flushed)
    # do they go through -Wconf, and possibly then buffered on the Run as a suspended message
    override open def report(dia: Diagnostic)(using Context): Unit =
        if fromTyperState: issueUnconfigured(dia, forced = False) else: super.report(dia)
