# package dotty.tools
# package dotc
# package reporting
from .core import *
from .Contexts import *
from .Decorators import *
from .config import *
from .printing.Formatting import *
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
        out = Console.out
        exc = new Exception("Dump Stack")

        var stack :=
            exc.getStackTrace.filter(e => not e.getClassName.startsWith("dotty.tools.dotc.reporting.TraceSyntax")).filter: e =>
                not e.getClassName.startsWith("dotty.tools.dotc.reporting.trace")

        if limit >= 0: stack := stack.take(limit)
        exc.setStackTrace(stack)
        exc.printStackTrace(out)
end trace
