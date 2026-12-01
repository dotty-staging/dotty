# package dotty.tools
# package backend.jvm
# package analysis
from scala.util.control import ControlThrowable
from .org.objectweb.asm.tree import MethodNode

class AnalysisBudget(limit: Long):
    """Bounds the work done by producer/consumer analyses of a single method.

       The cost of a `SourceValue` analysis is dominated by merging producer sets at control-flow joins
       (including exception edges), and it grows much faster than method size: large methods with many
       locals, loops or nested try/finally can take hundreds of milliseconds, while static size limits
       (see [[dotty.tools.backend.jvm.opt.Limits]]) predict this poorly. Charging the merge work as it
       happens bounds it directly and deterministically, so the generated code does not depend on timing.

       When the budget is exhausted, [[charge]] throws [[AnalysisBudget.Exhausted]], and [[run]] abandons the
       optimization. That is only safe if the optimization has not changed the method yet. The analysis runs to
       completion on its first query, so it suffices that optimizations complete their analyses before
       rewriting; [[analysisStarting]] checks this, whether or not the budget is exhausted.
    """
    # Merge work charged so far, summed over every analysis of the method in every round. It keeps counting
    # past `limit`, so once exhausted the budget stays exhausted and later optimizations are skipped without
    # starting an analysis. A budget belongs to one method and is only used from the thread optimizing it.
    private var used := (0: Long)

    def spent: Long = used
    """ The merge work charged so far."""

    def exhausted: Boolean = used > limit

    def charge(work: Int): Unit =
        used += work
        if (used > limit): raise AnalysisBudget.Exhausted

    override def toString: String =
        s"AnalysisBudget(spent {used} of {if (limit == Long.MaxValue): "unlimited" else: limit.toString})"

    def prodConsAnalyzer(method: MethodNode, owner: String): ProdConsAnalyzer =
        new ProdConsAnalyzer(method, owner, self)
    """ A producer/consumer analyzer of `method` that charges this budget."""

    # Fingerprint of the method when the current `run` started, i.e. the state that abandoning the
    # optimization leaves behind; `NoFingerprint` outside of `run`. Analyses started outside of `run` are not
    # checked by `analysisStarting`: they cannot be abandoned, as nothing catches `Exhausted`. `run` is not
    # reentrant; optimizations do not nest.
    private var runStart := MethodFingerprint.NoFingerprint

    def run[T](method: MethodNode, noChange: T)(optimization: => T): T =
        """ Runs an optimization of `method` that uses budgeted analyses, returning `noChange` if the budget is exhausted."""
        if (exhausted): noChange
        else:
            assert(runStart == MethodFingerprint.NoFingerprint, "AnalysisBudget.run is not reentrant")
            runStart := MethodFingerprint(method)
            try: optimization
            except Throwable as _ex_ :
                match _ex_ :
                case AnalysisBudget.Exhausted: noChange
                case _: raise
            finally: runStart := MethodFingerprint.NoFingerprint

    def analysisStarting(method: MethodNode, owner: String): Unit =
        """ Called when an analysis charging this budget starts."""
        assert(
            runStart == MethodFingerprint.NoFingerprint or MethodFingerprint(method) == runStart,
            s"{owner}.{method.name}{method.desc} was changed by an optimization before its analysis started; " + "an exhausted analysis budget would abandon it half-rewritten"
        )

object AnalysisBudget:
    object Exhausted extends ControlThrowable

    def apply(limit: Int): AnalysisBudget = new AnalysisBudget(limit.toLong)
    """ A budget per method, from `-Yopt-analysis-budget`."""

    def unlimited: AnalysisBudget = new AnalysisBudget(Long.MaxValue)
