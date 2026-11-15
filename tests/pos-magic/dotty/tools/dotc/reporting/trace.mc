# package dotty.tools
# package dotc
# package reporting
from core import *
from Contexts import *
from Decorators import *
from config import *
from printing.Formatting import *
from scala.compiletime import *

object trace extends TraceSyntax:
    """ Exposes the {{{ trace("question") { op } }}} syntax.

       Traced operations will print indented messages if enabled.
       Tracing depends on [[dotty.tools.dotc.config.Config.tracingEnabled]] and [[dotty.tools.dotc.config.ScalaSettings.Ylog]].
       Tracing can be forced by replacing [[trace]] with [[trace.force]] or [[trace.log]] (see below).
    """
    inline def isEnabled = Config.tracingEnabled
    #[protected]# val isForced = False

    object force extends TraceSyntax:
        inline def isEnabled: {True} = True
        #[protected]# val isForced = True

    object log extends TraceSyntax:
        inline def isEnabled: {True} = True
        #[protected]# val isForced = False

    def dumpStack(limit: Int = -1): Unit =
        val out = Console.out
        val exc = new Exception("Dump Stack")

        var stack :=
            exc.getStackTrace.filter(e => not e.getClassName.startsWith("dotty.tools.dotc.reporting.TraceSyntax")).filter: e =>
                not e.getClassName.startsWith("dotty.tools.dotc.reporting.trace")

        if limit >= 0: stack := stack.take(limit)
        exc.setStackTrace(stack)
        exc.printStackTrace(out)
end trace

trait TraceSyntax:
    """ This module is carefully optimized to give zero overhead if Config.tracingEnabled
        is false. The `trace` operation is called in various hotspots, so every tiny bit
        of overhead is unacceptable: boxing, closures, additional method calls are all out.
    """
    inline def isEnabled: Boolean
    #[protected]# val isForced: Boolean

    inline def onDebug[TD](inline question: String)(inline op: TD)(using Context): TD =
        conditionally(ctx.settings.YdebugTrace.value, question, False)(op)

    inline def conditionally[TC](inline cond: Boolean, inline question: String, inline show: Boolean)(inline op: TC)(using Context): TC =
        inline if isEnabled: apply(question, if cond: Printers.default else: Printers.noPrinter, show)(op)
        else: op

    inline def apply[T, U >: T](inline question: String, inline printer: Printers.Printer, inline showOp: U => String)(inline op: T)(using Context): T =
        inline if isEnabled: doTrace[T](question, printer, showOp)(op) else: op

    inline def apply[T](inline question: String, inline printer: Printers.Printer, inline show: Boolean)(inline op: T)(using Context): T =
        apply(question, printer, local:
            val showOp: T => String =
                inline if show == True:
                    val showT = summonInline[Show[T]]
                    witness val _anonymous_ : Show[T] = showT
                    t => i"{t}"
                else:
                    summonFrom:
                        case (witness _: Show[T]): t => i"{t}"
                        case _: alwaysToString

            showOp
        )(op)

    inline def apply[T](inline question: String, inline printer: Printers.Printer)(inline op: T)(using Context): T =
        apply[T](question, printer, False)(op)

    inline def apply[T](inline question: String, inline show: Boolean)(inline op: T)(using Context): T =
        apply[T](question, Printers.default, show)(op)

    inline def apply[T](inline question: String)(inline op: T)(using Context): T =
        apply[T](question, False)(op)

    private val alwaysToString = (x: Any) => String.valueOf(x)

    private def doTrace[T](question: => String, printer: Printers.Printer = Printers.default, showOp: T => String)(op: => T)(using Context): T =
        if ctx.mode.`is`(Mode.Printing) or not isForced and (printer `eq` Printers.noPrinter): op
        else:
            val start = System.nanoTime
            # Avoid evaluating question multiple time, since each evaluation
            # may cause some extra logging output.
            val q = question
            val leading = s"==> {q}?"
            val trailing = (res: T) => s"<== {q} = {showOp(res)}"
            var finalized := False
            var logctx := ctx
            while logctx.reporter.isInstanceOf[StoreReporter]: logctx := logctx.outer
            def margin = ctx.base.indentTab * ctx.base.indent
            def doLog(s: String) = if isForced: println(s) else: report.log(s)(using logctx)

            def finalize(msg: String) =
                if not finalized:
                    ctx.base.indent -= 1
                    val stop = System.nanoTime
                    val diffNs = stop - start
                    val diffS = (diffNs / 1000 / 1000).toInt / 1000.0
                    if diffS > 0.1: doLog(s"{margin}{msg} ({"%.2f".format(diffS)} s)") else: doLog(s"{margin}{msg}")
                    finalized := True

            try:
                doLog(s"{margin}{leading}")
                ctx.base.indent += 1
                val res = op
                finalize(trailing(res))
                res
            except runtime.NonLocalReturnControl[T @unchecked] as ex:
                finalize(trailing(ex.value))
                raise ex
            except Exception as ex:
                val msg = s"<== {q} = <missing> (with exception {ex})"
                finalize(msg)
                raise ex
end TraceSyntax
