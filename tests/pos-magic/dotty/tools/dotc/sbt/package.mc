# package dotty.tools.dotc.sbt
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.NameOps.stripModuleClassSuffix
import dotty.tools.dotc.core.Names.Name
import dotty.tools.dotc.core.Names.termName
import interfaces.IncrementalCallback
import dotty.tools.dotc.transform.Pickler.BufferingReporter
import dotty.tools.dotc.core.Decorators.em
inline val TermNameHash = 1987  # 300th prime
inline val TypeNameHash = 1993  # 301st prime
inline val InlineParamHash = 1997  # 302nd prime

def asyncZincPhaseCompleted(pending: Option[BufferingReporter], phase: String)(signal: => Unit): BufferingReporter =
    val zincReporter =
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
