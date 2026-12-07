# package dotty.tools
# package dotc
# package core
from .Types import *
from .Contexts import *
from .Symbols import *
from .Decorators import *
from .util import Property
from .Names import Name

object MatchTypeTrace:
    """ A utility module to produce match type reduction traces in error messages."""
    private enum TraceEntry:
        case TryReduce(scrut: Type)
        case NoMatches(scrut: Type, cases: List[MatchTypeCaseSpec])
        case Stuck(scrut: Type, stuckCase: MatchTypeCaseSpec, otherCases: List[MatchTypeCaseSpec])
        case NoInstance(scrut: Type, stuckCase: MatchTypeCaseSpec, fails: List[(Name, TypeBounds)])
        case EmptyScrutinee(scrut: Type)

    from .TraceEntry import *

    private class MatchTrace:
        var entries: List[TraceEntry] := Nil

    private val MatchTraceKey = new Property.Key[MatchTrace]

    def record(op: Context ?=> Any)(using Context): String =
        """ Execute `op` and if it involves a failed match type reduction
            return the trace of that reduction. Otherwise return the empty string.
        """
        trace = new MatchTrace
        inContext(ctx.fresh.setProperty(MatchTraceKey, trace)):
            op
            if trace.entries.isEmpty: ""
            else:
                i"\n           |\n           |Note: a match type could not be fully reduced:\n           |\n           |{trace.entries.reverse.map(explainEntry)}%\n%"

    def isRecording(using Context): Boolean =
        """ Are we running an operation that records a match type trace?"""
        ctx.property(MatchTraceKey).isDefined

    private def matchTypeFail(entry: TraceEntry)(using Context) =
        match ctx.property(MatchTraceKey):
        case Some(trace):
            match trace.entries:
            case (e: TryReduce) :: es: trace.entries := entry :: trace.entries
            case _: ()
        case _: ()

    def noMatches(scrut: Type, cases: List[MatchTypeCaseSpec])(using Context) =
        """ Record a failure that scrutinee `scrut` does not match any case in `cases`.
            Only the first failure is recorded.
        """
        matchTypeFail(NoMatches(scrut, cases))

    def stuck(scrut: Type, stuckCase: MatchTypeCaseSpec, otherCases: List[MatchTypeCaseSpec])(using Context) =
        """ Record a failure that scrutinee `scrut` does not match `stuckCase` but is
            not disjoint from it either, which means that the remaining cases `otherCases`
            cannot be visited. Only the first failure is recorded.
        """
        matchTypeFail(Stuck(scrut, stuckCase, otherCases))

    def noInstance(scrut: Type, stuckCase: MatchTypeCaseSpec, fails: List[(Name, TypeBounds)])(using Context) =
        matchTypeFail(NoInstance(scrut, stuckCase, fails))

    def emptyScrutinee(scrut: Type)(using Context) =
        """ Record a failure that scrutinee `scrut` is provably empty.
            Only the first failure is recorded.
        """
        matchTypeFail(EmptyScrutinee(scrut))

    def recurseWith(scrut: Type)(op: => Type)(using Context): Type =
        """ Record in the trace that we are trying to reduce `scrut` when performing `op`
            If `op` succeeds the entry is removed after exit. If `op` fails, it stays.
        """
        match ctx.property(MatchTraceKey):
        case Some(trace) if not trace.entries.contains(TryReduce(scrut)):
            prev = trace.entries
            trace.entries := TryReduce(scrut) :: prev
            res = op
            if res.exists: trace.entries := prev
            res
        case _: op

    def caseText(spec: MatchTypeCaseSpec)(using Context): String = caseText(spec.origMatchCase)

    def caseText(tp: Type)(using Context): String =
        match tp:
        case (tp: HKTypeLambda): caseText(tp.resultType)
        case defn.MatchCase(any, body) if any is defn.AnyType: i"case _ => {body}"
        case defn.MatchCase(pat, body): i"case {pat} => {body}"
        case _: i"case {tp}"

    private def casesText(cases: List[MatchTypeCaseSpec])(using Context) =
        i"{cases.map(caseText)}%\n    %"

    private def explainEntry(entry: TraceEntry)(using Context): String =
        match entry:
        case TryReduce(scrut: Type): i"  trying to reduce  {scrut}"
        case NoMatches(scrut, cases):
            i"  failed since selector {scrut}\n         |  matches none of the cases\n         |\n         |    {casesText(cases)}"
        case EmptyScrutinee(scrut):
            i"  failed since selector {scrut}\n         |  is uninhabited (there are no values of that type)."
        case Stuck(scrut, stuckCase, otherCases):
            msg =
                i"  failed since selector {scrut}\n           |  does not match  {caseText(stuckCase)}\n           |  and cannot be shown to be disjoint from it either."

            if otherCases.length == 0: msg
            else:
                s = if otherCases.length == 1: "" else: "s"
                i"{msg}\n           |  Therefore, reduction cannot advance to the remaining case{s}\n           |\n           |    {casesText(otherCases)}"
        case NoInstance(scrut, stuckCase, fails):
            def params = if fails.length == 1: "parameter" else: "parameters"
            i"  failed since selector {scrut}\n         |  does not uniquely determine {params} {fails.map(_._1)}%, % in\n         |    {caseText(stuckCase)}\n         |  The computed bounds for the {params} are:\n         |    {fails.map((name, bounds) => i"{name}{bounds}")}%\n    %"

    def noMatchesText(scrut: Type, cases: List[MatchTypeCaseSpec])(using Context): String =
        """ The failure message when the scrutinee `scrut` does not match any case in `cases`."""
        i"failed since selector {scrut}\n       |matches none of the cases\n       |\n       |    {casesText(cases)}"

    def illegalPatternText(scrut: Type, cas: MatchTypeCaseSpec.LegacyPatMat)(using Context): String =
        explanation = if cas.err == None: "" else: s"The pattern contains {cas.err.explanation}.\n"
        i"The match type contains an illegal case:\n       |    {caseText(cas)}\n       |{explanation}(this error can be ignored for now with `-source:3.3`)"
end MatchTypeTrace
