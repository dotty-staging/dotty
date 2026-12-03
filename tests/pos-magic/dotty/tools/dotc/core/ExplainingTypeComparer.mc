# package dotty.tools
# package dotc
# package core
from .TypeErrors import TypeError
from .Types import *
from .Contexts import *
from .Symbols import *
from .Flags import *
from .Names import *
from .NameOps import *
from .Denotations import *
from .Decorators import *
from .Phases import gettersPhase, elimByNamePhase
from .StdNames import nme
from .TypeOps import refineUsingParent
from .collection import mutable
from .util import Stats, NoSourcePosition, EqHashMap
from .config import Config
from .config.Feature import migrateTo3, sourceVersion
from .config.Printers import subtyping, gadts, matchTypes, capt, noPrinter
from .config import SourceVersion
from .TypeErasure import erasedLub, erasedGlb
from .TypeApplications import *
from .Variances import Variance, variancesConform
from .Constants import Constant
from .typer.ProtoTypes import constrained
from .typer.Applications import productSelectorTypes
from .reporting import trace
from .annotation import constructorOnly
from .cc import *
from .cc.Capability import Capabilities
from .cc.CaptureOps import boxed, captureSet, capturing, derivedCapturingType, derivesFromCapSet, derivesFromStateful, hasBoxedCapset, isAlwaysPure, isBoxCompatibleWith, isBoxed, isCaptureCheckingOrSetup, stripCapturing, stripOneCapturing, unboxed
from .Capabilities import Capability
from .NameKinds import WildcardParamName
from .MatchTypes import isConcrete
from .reporting.Message import Note
from .reporting.messages import IllegalVarianceInSpecializedTraitsNote
from scala.util import boundary
from .boundary import `break`
from .dotty.tools.dotc.transform import Specialization
from .dotty.tools.dotc.transform import DesugarSpecializedTraits
from scala.util.control import NonFatal

open class ExplainingTypeComparer(initctx: Context, short: Boolean) extends TypeComparer(initctx):
    """ A type comparer that can record traces of subtype operations
        @param short  if true print only failing forward traces; never print successful
                      subtraces; never print backtraces starting with `<==`.
    """
    from .TypeComparer import *
    init(initctx)

    override open def explainingTypeComparer(short: Boolean) =
        if short == self.short: self else: ExplainingTypeComparer(comparerContext, short)

    private var indent := 0
    private val b = new StringBuilder
    private var lastForwardGoal: String | Null := None

    private def appendFailure(notes: List[Note]) =  # last was deepest goal that failed
        if lastForwardGoal != None:
            b.append(s"  = false")
            for case (note: printing.Showable) in notes: b.append(i": {note}")
            lastForwardGoal := None

    override open def traceIndented[T](str: String)(op: => T): T =
        str1 = str.replace(c'\n', c' ')
        if short and str1 == lastForwardGoal: op  # repeated goal, skip for clarity
        else:
            lastForwardGoal := str1
            curLength = b.length
            indent += 2
            b.append("\n").append(" " * indent).append("==> ").append(str1)
            res = op
            if short:
                match res:
                case False: appendFailure(errorNotes.map(_._2))
                case CompareResult.Fail(notes): appendFailure(notes)
                case _: b.length := curLength  # don't show successful subtraces
            else:
                b.append("\n").append(" " * indent).append("<== ").append(str1).append(" = ").append(show(res))
            indent -= 2
            res

    private def traceIndentedIfNotShort[T](str: String)(op: => T): T =
        if short: op else: traceIndented(str)(op)

    private def frozenNotice: String = if frozenConstraint: " in frozen constraint" else: ""

    override open def recur(tp1: Type, tp2: Type): Boolean =
        def moreInfo =
            if Config.verboseExplainSubtype or ctx.settings.verbose.value: s" {tp1.className} {tp2.className}"
            else: ""

        approx = approxState
        def approxStr = if short: "" else: approx.show
        traceIndented(s"{show(tp1)}  <:  {show(tp2)}{moreInfo}{approxStr}{frozenNotice}"):
            super.recur(tp1, tp2)

    override open def hasMatchingMember(name: Name, tp1: Type, tp2: RefinedType): Boolean =
        traceIndented(s"hasMatchingMember({show(tp1)} . {name}, {show(tp2.refinedInfo)}), member = {show(tp1.member(name).info)}"):
            super.hasMatchingMember(name, tp1, tp2)

    override open def lub(tp1: Type, tp2: Type, canConstrain: Boolean, isSoft: Boolean): Type =
        traceIndentedIfNotShort(s"lub({show(tp1)}, {show(tp2)}, canConstrain={canConstrain}, isSoft={isSoft})"):
            super.lub(tp1, tp2, canConstrain, isSoft)

    override open def glb(tp1: Type, tp2: Type): Type =
        traceIndentedIfNotShort(s"glb({show(tp1)}, {show(tp2)})")(super.glb(tp1, tp2))

    override open def addConstraint(param: TypeParamRef, bound: Type, fromBelow: Boolean)(using Context): Boolean =
        traceIndented(s"add constraint {show(param)} {if (fromBelow): ">:" else: "<:"} {show(bound)} {frozenNotice}, constraint = {show(ctx.typerState.constraint)}"):
            super.addConstraint(param, bound, fromBelow)

    override open def gadtAddBound(sym: Symbol, b: Type, isUpper: Boolean): Boolean =
        traceIndented(s"add GADT constraint {show(sym)} {if isUpper: "<:" else: ">:"} {show(b)} {frozenNotice}, GADT constraint = {show(ctx.gadt)}"):
            super.gadtAddBound(sym, b, isUpper)

    override open def subCaptures(refs1: CaptureSet, refs2: CaptureSet, vs: CaptureSet.VarState)(using Context): Boolean =
        traceIndented(i"subcaptures {refs1} <:< {refs2} in {vs.toString}"):
            super.subCaptures(refs1, refs2, vs)

    open def lastTrace(header: String): String =
        header + local:
            try: b.toString
            finally: b.clear()
