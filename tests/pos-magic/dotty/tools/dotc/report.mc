# package dotty.tools.dotc
from .ast import *
from .core import *
from .core.TypeErrors import TypeError
from .Contexts import *
from .Flags import *
from .Symbols import *
from .Decorators import *
from .config.Feature import sourceVersion
from .config import MigrationVersion, SourceVersion
from .reporting import *
from .Diagnostic import *
from .util import SourcePosition, NoSourcePosition, SrcPos
from java.lang.System import currentTimeMillis

object report:
    enum Severity:
        """ What kind of diagnostics to give for a feature warning"""
        case FeatureWarning, Warning, Error, WarningThenError

    def inform(msg: => String, pos: SrcPos = NoSourcePosition)(using Context): Unit =
        """ For sending messages that are printed only if -verbose is set"""
        if ctx.settings.verbose.value: echo(msg, pos)

    def echo(msg: => String, pos: SrcPos = NoSourcePosition)(using Context): Unit =
        ctx.reporter.report(new Info(msg.toMessage, pos.sourcePos))

    private def issueWarning(warning: Warning)(using Context): Unit = ctx.reporter.report(warning)

    def configurationWarning(msg: Message, pos: SrcPos = NoSourcePosition)(using Context): Unit =
        issueWarning(ConfigurationWarning(msg, pos.sourcePos))

    def deprecationWarning(msg: Message, pos: SrcPos, origin: String = "")(using Context): Unit =
        issueWarning(DeprecationWarning(msg, addInlineds(pos), origin))

    def migrationWarning(msg: Message, pos: SrcPos)(using Context): Unit =
        issueWarning(new MigrationWarning(msg, pos.sourcePos))

    def uncheckedWarning(msg: Message, pos: SrcPos)(using Context): Unit =
        issueWarning(new UncheckedWarning(msg, pos.sourcePos))

    def featureWarning(msg: Message, pos: SrcPos)(using Context): Unit =
        issueWarning(new FeatureWarning(msg, pos.sourcePos))

    def featureWarning(feature: String, featureDescription: => String, featureUseSite: Symbol, severity: Severity, pos: SrcPos)(using Context): Unit =
        req = if severity == Severity.FeatureWarning: "should" else: "needs to"
        def fqname = s"scala.language.{feature}"

        def explain =
            if ctx.reporter.isReportedFeatureUseSite(featureUseSite): ""
            else:
                ctx.reporter.reportNewFeatureUseSite(featureUseSite)
                s"\n           |See the Scala docs for value {fqname} for a discussion\n           |why the feature {req} be explicitly enabled.".stripMargin

        def postscript =
            if severity == Severity.WarningThenError: "\n(This will be an error in later Scala versions)"
            else: ""

        def msg =
            em"{featureDescription} {req} be enabled\n                  |by adding the import clause 'import {fqname}'\n                  |or by setting the compiler option -language:{feature}.{explain}{postscript}"

        match severity:
        case Severity.FeatureWarning: issueWarning(new FeatureWarning(msg, pos.sourcePos))
        case Severity.Warning | Severity.WarningThenError: warning(msg, pos)
        case Severity.Error: error(msg, pos)

    def optimizerWarning(msg: String, site: String, pos: SrcPos)(using Context): Unit =
        issueWarning(new OptimizerWarning(em"{msg}", site, addInlineds(pos)))

    def warning(msg: Message, pos: SrcPos, origin: String)(using Context): Unit =
        issueWarning(LintWarning(msg, addInlineds(pos), origin))

    def warning(msg: Message, pos: SrcPos)(using Context): Unit =
        issueWarning(new Warning(msg, addInlineds(pos)))

    def warning(msg: Message)(using Context): Unit = warning(msg, NoSourcePosition)

    def warning(msg: => String, pos: SrcPos = NoSourcePosition)(using Context): Unit =
        warning(msg.toMessage, pos)

    def error(msg: Message, pos: SrcPos = NoSourcePosition)(using Context): Unit =
        fullPos = addInlineds(pos)
        ctx.reporter.report(Error(msg, fullPos))
        if ctx.settings.YdebugError.value: Thread.dumpStack()

    def error(msg: => String, pos: SrcPos)(using Context): Unit = error(msg.toMessage, pos)
    def error(msg: => String)(using Context): Unit = error(msg, NoSourcePosition)

    private[dotc] def loadingError(failure: LoadingFailure)(using Context): Unit =
        ctx.reporter.report(new LoadingError(failure))
        if ctx.settings.YdebugError.value: Thread.dumpStack()

    def error(ex: TypeError, pos: SrcPos)(using Context): Unit =
        fullPos = addInlineds(pos)
        ctx.reporter.report(new StickyError(ex.toMessage, fullPos))
        if ctx.settings.YdebugError.value: Thread.dumpStack()
        if ctx.settings.YdebugTypeError.value: ex.printStackTrace()

    def bestEffortError(ex: Throwable, msg: String)(using Context): Unit =
        stackTrace =
            Option(ex.getStackTrace()).map(st => if st.isEmpty: "" else: s"Stack trace: \n {st.mkString("\n ")}".stripMargin).getOrElse:
                ""

        # Build tools and dotty's test framework may check precisely for
        # "Unsuccessful best-effort compilation." error text.
        fullMsg =
            em"Unsuccessful best-effort compilation.\n          |{msg}\n          |Cause:\n          | {ex.toString.replace("\n", "\n ")}\n          |{stackTrace}"

        ctx.reporter.report(Error(fullMsg, NoSourcePosition))

    def errorOrMigrationWarning(msg: => Message, pos: SrcPos, migrationVersion: MigrationVersion)(using Context): Unit =
        if sourceVersion != SourceVersion.`2.13`:
            # ignore errors or warningsfor Scala 2 stdlib sources
            if sourceVersion.isAtLeast(migrationVersion.errorFrom):
                if sourceVersion != migrationVersion.errorFrom.prevMigrating: error(msg, pos)
                else if not ctx.settings.rewrite.value: migrationWarning(msg, pos)
            else if sourceVersion.isAtLeast(migrationVersion.warnFrom): warning(msg, pos)

    def restrictionError(msg: Message, pos: SrcPos = NoSourcePosition)(using Context): Unit =
        error(msg.mapMsg("Implementation restriction: " + _), pos)

    def incompleteInputError(msg: Message, pos: SrcPos = NoSourcePosition)(using Context): Unit =
        ctx.reporter.incomplete(Error(msg, pos.sourcePos))

    def log(msg: => String, pos: SrcPos = NoSourcePosition)(using Context): Unit =
        """ Log msg if settings.log contains the current phase.
            See `config.CompilerCommand#explainAdvanced` for the exact meaning of
            "contains" here.
        """
        if (ctx.settings.Ylog.value.containsPhase(ctx.phase)): echo(s"[log {ctx.phase}] {msg}", pos)

    def debuglog(msg: => String)(using Context): Unit = if (ctx.debug): log(msg)

    def informTime(msg: => String, start: Long)(using Context): Unit =
        def elapsed = s" in {currentTimeMillis - start}ms"
        informProgress(msg + elapsed)

    def informProgress(msg: => String)(using Context): Unit = inform("[" + msg + "]")

    def logWith[T](msg: => String)(value: T)(using Context): T =
        log(msg + " " + value)
        value

    def debugwarn(msg: => String, pos: SrcPos = NoSourcePosition)(using Context): Unit =
        if (ctx.settings.Ydebug.value): warning(msg, pos)

    private def addInlineds(pos: SrcPos)(using Context): SourcePosition =
        def recur(pos: SourcePosition, inlineds: List[Trees.Tree[?]]): SourcePosition =
            match inlineds:
            case inlined :: inlineds:
                outer = recur(inlined.sourcePos, inlineds)
                pos.withOuter(outer)
            case Nil: pos

        recur(pos.sourcePos, tpd.enclosingInlineds)

    # Should only be called from Run#enrichErrorMessage.
    def enrichErrorMessage(errorMessage: String)(using Context): String =
        if ctx.settings.XnoEnrichErrorMessages.value: errorMessage
        else:
            try: enrichErrorMessage1(errorMessage)
            except Exception: errorMessage
    # don't introduce new errors trying to report errors, so swallow exceptions

    private def enrichErrorMessage1(errorMessage: String)(using Context): String =
        from .untpd import *
        from .config.Settings import *
        def formatExplain(pairs: List[(String, Any)]) = pairs.map((k, v) => f"{k}%20s: {v}").mkString("\n")
        settings = ctx.settings.userSetSettings(ctx.settingsState).sortBy(_.name)

        def showSetting(s: Setting[?]): String =
            if s.value == "": s"{s.name} \"\"" else: s"{s.name} {s.value}"

        info1 =
            formatExplain:
                List(
                    ("while compiling", ctx.compilationUnit),
                    ("during phase", ctx.phase.megaPhase),
                    ("mode", ctx.mode),
                    ("library version", scala.util.Properties.versionString),
                    ("compiler version", dotty.tools.dotc.config.Properties.versionString),
                    ("settings", settings.map(showSetting).mkString(" "))
                )

        fileAReportMsg =
            if ctx.phase.isInstanceOf[plugins.PluginPhase]:
                s"|  An unhandled exception was thrown in the compiler plugin named \"{ctx.phase.megaPhase}\".\n            |  Please report the issue to the plugin's maintainers.\n            |  For non-enriched exceptions, compile with -Xno-enrich-error-messages.\n            |".stripMargin
            else:
                s"|  An unhandled exception was thrown in the compiler.\n            |  Please file a crash report here:\n            |  https://github.com/scala/scala3/issues/new/choose\n            |  For non-enriched exceptions, compile with -Xno-enrich-error-messages.\n            |".stripMargin

        s"\n       |  {errorMessage}\n       |\n       |{fileAReportMsg}\n       |\n       |{info1}\n       |".stripMargin
end report
