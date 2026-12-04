# package dotty.tools.dotc.sbt
from .dotty.tools.dotc.core.Contexts import Context
from .dotty.tools.dotc.core.Symbols import Symbol
from .dotty.tools.dotc.core.NameOps import stripModuleClassSuffix
from .dotty.tools.dotc.core.Names import Name
from .dotty.tools.dotc.core.Names import termName
from .interfaces import IncrementalCallback
from .dotty.tools.dotc.transform.Pickler import BufferingReporter
from .dotty.tools.dotc.core.Decorators import em
inline val TermNameHash = 1987  # 300th prime
inline val TypeNameHash = 1993  # 301st prime
inline val InlineParamHash = 1997  # 302nd prime

def asyncZincPhaseCompleted(pending: Option[BufferingReporter], phase: String)(signal: => Unit): BufferingReporter =
    zincReporter =
        match pending:
        case Some(buffered): buffered
        case `None`: BufferingReporter()

    try: signal
    except Exception as t: zincReporter.exception(em"signaling {phase} phase completion", t)
    zincReporter

extension (sym: Symbol):
    private[sbt] def zincMangledName(using Context): Name =
        """ Mangle a JVM symbol name in a format better suited for internal uses by sbt.
            WARNING: output must not be written to TASTy, as it is not a valid TASTy name.
        """
        if sym.isConstructor:
            # TODO: ideally we should avoid unnecessarily caching these Zinc specific
            # names in the global chars array. But we would need to restructure
            # ExtractDependencies caches to avoid expensive `toString` on
            # each member reference.
            termName(sym.owner.fullName.mangledString.replace(".", ";") + ";init;")
        else: sym.name.stripModuleClassSuffix
