# package dotty.tools
# package dotc
# package reporting
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core import Mode
from .dotty.tools.dotc.core.Symbols import NoSymbol, Symbol
from .dotty.tools.dotc.reporting.Diagnostic import *
from .dotty.tools.dotc.reporting.Message import *
from .dotty.tools.dotc.rewrites import Rewrites
from .dotty.tools.dotc.util import NoSourcePosition
from java.io import BufferedReader, PrintWriter
from scala.annotation.internal import sharable
from scala.collection import mutable
from scala.collection.mutable import ListBuffer
from .core.Decorators import em, toMessage

object Reporter:
    def fromSimpleReporter(simple: interfaces.SimpleReporter): Reporter =
        """ Convert a SimpleReporter into a real Reporter"""
        class _anonymous_ extends Reporter, UniqueMessagePositions, HideNonSensicalMessages:
            override def doReport(dia: Diagnostic)(using Context): Unit = simple.report(dia)

        _anonymous_()

    @sharable object NoReporter extends Reporter:
        """ A reporter that ignores reports, and doesn't record errors"""
        def doReport(dia: Diagnostic)(using Context): Unit = ()
        override def report(dia: Diagnostic)(using Context): Unit = ()

    open class SilentReporter extends Reporter:
        """ A silent reporter for testing"""
        open def doReport(dia: Diagnostic)(using Context): Unit = ()

    type ErrorHandler = (Diagnostic, Context) => Unit
    private val defaultIncompleteHandler: ErrorHandler = (mc, ctx) => ctx.reporter.report(mc)(using ctx)

    def displayPrompt(reader: BufferedReader | Null, writer: PrintWriter): Unit =
        """ Show prompt if `-Xprompt` is passed as a flag to the compiler"""
        writer.println()
        writer.print("a)bort, s)tack, r)esume: ")
        writer.flush()
        if (reader != None):
            def loop(): Unit =
                match reader.read:
                case c'a' | c'A':
                    (new Throwable).printStackTrace(writer)
                    System.exit(1)
                case c's' | c'S':
                    (new Throwable).printStackTrace(writer)
                    writer.println()
                    writer.flush()
                case c'r' | c'R': ()
                case _: loop()

            loop()

abstract class Reporter extends interfaces.ReporterResult:
    """This interface provides methods to issue information, warning and
       error messages.
    """
    from .Reporter import *

    def doReport(dia: Diagnostic)(using Context): Unit
    """ Report a diagnostic"""

    private var _truncationOK: Boolean := True
    """ Whether very long lines can be truncated.  This exists so important
        debugging information (like printing the classpath) is not rendered
        invisible due to the max message length.
    """

    open def truncationOK: Boolean = _truncationOK

    open def withoutTruncating[T](body: => T): T =
        saved = _truncationOK
        _truncationOK := False
        try: body
        finally: _truncationOK := saved

    private var incompleteHandler: ErrorHandler := defaultIncompleteHandler

    open def withIncompleteHandler[T](handler: ErrorHandler)(op: => T): T =
        saved = incompleteHandler
        incompleteHandler := handler
        try: op
        finally: incompleteHandler := saved

    private def isIncompleteChecking = incompleteHandler `ne` defaultIncompleteHandler
    private var _errorCount := 0
    private var _warningCount := 0
    private var _infoCount := 0
    # The last run that reported each loading failure through this reporter.
    private var reportedLoadingFailures: mutable.WeakHashMap[LoadingFailure, Int] | Null := None

    private def reportedLoadingFailuresMap: mutable.WeakHashMap[LoadingFailure, Int] =
        reported = reportedLoadingFailures
        if reported != None: reported
        else:
            fresh = mutable.WeakHashMap.empty[LoadingFailure, Int]
            reportedLoadingFailures := fresh
            fresh

    #[protected]# def clearReportedLoadingFailures(): Unit = reportedLoadingFailures := None

    open def errorCount: Int = _errorCount
    """ The number of errors reported by this reporter (ignoring outer reporters)"""

    open def warningCount: Int = _warningCount
    """ The number of warnings reported by this reporter (ignoring outer reporters)"""

    open def hasErrors: Boolean = errorCount > 0
    """ Have errors been reported by this reporter (ignoring outer reporters)?"""

    open def hasWarnings: Boolean = warningCount > 0
    """ Have warnings been reported by this reporter (ignoring outer reporters)?"""

    private var errors: List[Error] := Nil
    private var warnings: List[Warning] := Nil
    private var infos: List[Info] := Nil

    open def allErrors: List[Error] = errors
    """ All errors reported by this reporter (ignoring outer reporters)"""

    open def allWarnings: List[Warning] = warnings
    """ All warnings reported by this reporter (ignoring outer reporters)"""

    open def allInfos: List[Info] = infos
    """ All infos reported by this reporter (ignoring outer reporters)"""

    open def hasStickyErrors: Boolean = False
    """ Were sticky errors reported? Overridden in StoreReporter."""

    open def errorsReported: Boolean = hasErrors
    """ Have errors been reported by this reporter, or in the
        case where this is a StoreReporter, by an outer reporter?
    """

    open def reportsErrorsFor(op: Context ?=> Unit)(using Context): Boolean =
        """ Run `op` and return `true` if errors were reported by this reporter."""
        initial = errorCount
        op
        errorCount > initial

    private var reportedFeaturesUseSites := Set.empty[Symbol]

    open def isReportedFeatureUseSite(featureTrait: Symbol): Boolean =
        featureTrait.ne(NoSymbol) and reportedFeaturesUseSites.contains(featureTrait)

    open def reportNewFeatureUseSite(featureTrait: Symbol): Unit =
        reportedFeaturesUseSites += featureTrait

    private var unreportedWarnings: Map[String, Int] := Map.empty

    open def addUnreported(key: String, n: Int): Unit =
        count = unreportedWarnings.getOrElse(key, 0)
        unreportedWarnings := unreportedWarnings.updated(key, count + n)

    open def issueUnconfigured(dia: Diagnostic, forced: Boolean = False)(using Context): Unit =
        """ Issue the diagnostic, ignoring `-Wconf` and `@nowarn` configurations,
            but still honouring `-nowarn`, `-Werror`, and conditional warnings.

            Avoid forcing elaboration of the message, but if already `forced`,
            then do issue the diagnostic with usual `isHidden` check.
        """
        match dia:
        case (w: Warning) if ctx.settings.silentWarnings.value: ()
        case (w: ConditionalWarning) if not forced and w.isSummarizedConditional:
            key = w.enablingOption.name
            addUnreported(key, 1)
        case _:  # avoid isHidden test for summarized warnings so that message is not forced
            if not isHidden(dia):
                ctx.handleRecursive("error reporting", () => dia.message)(withMode(Mode.Printing)(doReport(dia)))
                match dia:
                case (w: Warning):
                    if w.isInstanceOf[LintWarning]: w.msg.actions.foreach(Rewrites.applyAction)
                    warnings := w :: warnings
                    _warningCount += 1
                case (e: Error):
                    errors := e :: errors
                    _errorCount += 1
                    if ctx.typerState.isGlobalCommittable: ctx.base.errorsToBeReported := True
                case (i: Info):
                    infos := i :: infos
                    _infoCount += 1
                # match error if d is something else
                markReported(dia)
    end issueUnconfigured

    open def issueIfNotSuppressed(dia: Diagnostic)(using Context): Unit =
        def go() =
            from .WConf.Action import *
            match dia:
            case (w: Warning):
                match WConf.parsed.action(dia):
                case Error: issueUnconfigured(w.toError)
                case Warning: issueUnconfigured(w, forced = True)
                case Verbose: issueUnconfigured(w.setVerbose())
                case Info: issueUnconfigured(w.toInfo)
                case Silent: ()
                case Default: issueUnconfigured(w)
            case _: issueUnconfigured(dia)

        # `ctx.run` can be null in test, also in the repl when parsing the first line. The parser runs early, the Run is
        # only created in ReplDriver.compile when a line is submitted. This means that `@nowarn` doesnt work on parser
        # warnings in the first line.
        run = ctx.run
        match dia:
        case (w: Warning) if run != None:
            sup = run.suppressions
            if sup.suppressionsComplete(w.pos.source):
                match sup.nowarnAction(w):
                case WConf.Action.Warning: go()
                case WConf.Action.Verbose:
                    w.setVerbose()
                    go()
                case WConf.Action.Silent: ()
            else if not isIncompleteChecking: sup.addSuspendedMessage(w)
            # ParseResult.isIncomplete creates a new source file and reporter to check if the input is complete.
            # The reporter's warnings are discarded, and we should not add them to the run's suspended messages,
            # otherwise they are later reported.
        case _: go()
    end issueIfNotSuppressed

    open def report(dia: Diagnostic)(using Context): Unit = issueIfNotSuppressed(dia)
    open def incomplete(dia: Diagnostic)(using Context): Unit = incompleteHandler(dia, ctx)
    open def finalizeReporting()(using Context) = werror()

    private def werror()(using Context) =
        if hasWarnings and ctx.settings.Werror.value:
            report(Error("No warnings can be incurred under -Werror", NoSourcePosition))

    open def summary: String =
        """ Summary of warnings and errors"""
        b = ListBuffer.empty[String]
        if (warningCount > 0): b += countString(warningCount, "warning") + " found"
        if (errorCount > 0): b += countString(errorCount, "error") + " found"
        b.mkString("\n")

    open def summarizeUnreportedWarnings()(using Context): Unit =
        warned = hasWarnings
        for (settingName, count) in unreportedWarnings:
            were = if count == 1: "was" else: "were"
            warnings = countString(count, s"{settingName.tail} warning")
            msg = em"there {were} {warnings}; re-run with {settingName} for details"
            report(Warning(msg, NoSourcePosition))
        if not warned: werror()

    open def printSummary()(using Context): Unit =
        """ Print the summary of warnings and errors"""
        s = summary
        if not s.isEmpty: doReport(Warning(s.toMessage, NoSourcePosition))

    #[protected]# open def countString(n: Int, elements: String): String =
        """ Returns a string meaning "n elements"."""
        match n:
        case 0: s"no {elements}s"
        case 1: s"1 {elements}"
        case _: s"{n} {elements}s"

    open def isHidden(dia: Diagnostic)(using Context): Boolean =
        """ Should this diagnostic not be reported at all?"""
        ctx.mode.`is`(Mode.Printing) or:
            match dia:
            case (error: LoadingError):
                reported = reportedLoadingFailures
                reported != None and reported.get(error.failure).contains(ctx.runId)
            case _: False

    open def markReported(dia: Diagnostic)(using Context): Unit =
        match dia:
        case (error: LoadingError): reportedLoadingFailuresMap(error.failure) := ctx.runId
        case _: ()

    open def hasUnreportedErrors: Boolean = False
    """ Does this reporter contain errors that have yet to be reported by its outer reporter ?
        Note: this is always false when there is no outer reporter.
    """

    open def hasUnreportedMessages: Boolean =
        """ Does this reporter contain any message that have yet to be reported by its outer reporter ?
            This includes any warning stored in `unreportedWarnings` which need to be propagated to
            get an accurate count of unreported warnings in the outer reporter.
        """
        pendingMessages.nonEmpty or unreportedWarnings.nonEmpty

    open def removeBufferedMessages: List[Diagnostic] = Nil
    """ If this reporter buffers messages, remove and return all buffered messages."""

    open def mapBufferedMessages(f: Diagnostic => Diagnostic): Unit = ()
    """ If this reporter buffers messages, apply `f` to all buffered messages."""

    open def flush()(using Context): Unit =
        """ Issue all messages in this reporter to next outer one, or make sure they are written."""
        msgs = removeBufferedMessages
        if msgs.nonEmpty: msgs.foreach(ctx.reporter.report)
        for (key, count) in unreportedWarnings: ctx.reporter.addUnreported(key, count)
        unreportedWarnings := Map.empty

    open def pendingMessages: List[Diagnostic] = Nil
    """ If this reporter buffers messages, all buffered messages, otherwise Nil"""
