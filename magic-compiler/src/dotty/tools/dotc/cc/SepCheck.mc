# package dotty.tools
# package dotc
# package cc
from .Capability import Capabilities
from .CaptureOps import boxedCaptureSet, captureSet, classifier, deepCaptureSet, isConsume, isTrackableRef, needsResultRefinement, spanCaptureSet, useSet, widenOwner
from .ast import tpd
from .collection import mutable
from .core import *
from .Symbols import *
from .Types import *
from .Flags import *
from .Contexts import *
from .Names import *
from .Decorators import *
from .CaptureSet import Refs, emptyRefs, HiddenSet
from .NameKinds import WildcardParamName
from .config.Printers import capt
from .StdNames import nme
from .transform import LiftCoverage
from .util import SimpleIdentitySet, EqHashMap, SrcPos
from .tpd import *
from .reflect import ClassTag
from .reporting import trace
from .Capabilities import *

object SepCheck:
    """ The separation checker is  a tree traverser that is run after capture checking.
        It checks tree nodes for various separation conditions, explained in the
        methods below. Rough summary:

         - Hidden sets of arguments must not be referred to in the same application
         - Hidden sets of (result-) types must not be referred to later in the same scope.
         - Returned hidden sets can only refer to consume parameters.
         - If returned hidden sets refer to an enclosing this, the reference must be
           from a consume method.
         - Consumed entities cannot be used subsequently.
         - Entities cannot be consumed in a loop.
    """
    enum Captures:
        """ Enumerates kinds of captures encountered so far"""
        derive CanEqual
        case `None`
        case Explicit  # one or more explicitly declared captures
        case Hidden  # exactly one hidden capture
        case NeedsCheck  # one hidden capture and one other capture (hidden or declared)

        def add(that: Captures): Captures =
            if self == `None`: that
            else if that == `None`: self
            else if self == Explicit and that == Explicit: Explicit
            else: NeedsCheck
    end Captures

    enum TypeRole:
        """ The role in which a checked type appears, used for composing error messages"""
        derive CanEqual
        case Result(sym: Symbol, inferred: Boolean)
        case Argument(arg: Tree, meth: Symbol)
        case Qualifier(qual: Tree, meth: Symbol)
        case RHS(rhs: Tree, mvar: Symbol)

        def dclSym =
            """ If this is a Result role, the associated symbol, otherwise NoSymbol"""
            match self:
            case Result(sym, _): sym
            case _: NoSymbol

        def description(using Context): String =
            """ A textual description of this role"""
            match self:
            case Result(sym, inferred):
                def inferredStr = if inferred: " inferred" else: ""
                def resultStr = if sym.info.isInstanceOf[MethodicType]: " result" else: ""
                i"{sym.sanitizedDescription}'s{inferredStr}{resultStr} type"
            case TypeRole.Argument(_, _): "the argument's adapted type"
            case TypeRole.Qualifier(_, meth): i"the type of the prefix to a call of {meth.sanitizedDescription}"
            case RHS(rhs, lhsSym): i"the type of the value assigned to {lhsSym}"

        def howConsumed(using Context): String =
            """ A description how a reference was consumed in this role"""
            match self:
            case TypeRole.Result(meth, _): i"returned in the result of {meth.sanitizedDescription}"
            case TypeRole.Argument(_, meth): i"passed as a consume parameter to {meth.sanitizedDescription}"
            case TypeRole.Qualifier(_, meth): i"used as a prefix to consume {meth.sanitizedDescription}"
            case TypeRole.RHS(_, mvar): i"consumed in an assignment to {mvar}"
    end TypeRole

    abstract class ConsumedSet:
        """ A class for segmented sets of consumed references.
            References are associated with the source positions where they first appeared.
            References are compared with `eq`.
        """
        def refs: Array[Capability]
        """ The references in the set. The array should be treated as immutable in client code"""

        def locs: Array[(SrcPos, TypeRole)]
        """ The associated source positions and type roles. The array should be treated as immutable in client code"""

        def size: Int
        """ The number of references in the set"""

        open def toMap: Map[Capability, (SrcPos, TypeRole)] = refs.take(size).zip(locs).toMap
        open def show(using Context) = s"[{toMap.map((ref, loc) => i"{ref} -> {loc}").toList}]"
    end ConsumedSet

    open class ConstConsumedSet(open val refs: Array[Capability], open val locs: Array[(SrcPos, TypeRole)]) extends ConsumedSet:
        """ A fixed consumed set consisting of the given references `refs` and
            associated source positions `locs`
        """
        open def size = refs.size

    open class MutConsumedSet extends ConsumedSet:
        """ A mutable consumed set, which is initially empty"""
        var refs: Array[Capability] := new Array(4)
        var locs: Array[(SrcPos, TypeRole)] := new Array(4)
        var size := 0
        var directPeaks: Refs := emptyRefs
        private def double[T <: AnyRef: ClassTag](xs: Array[T]): Array[T] = Array.copyOf(xs, xs.length * 2)

        private def ensureCapacity(added: Int): Unit =
            if size + added > refs.length:
                refs := double(refs)
                locs := double(locs)

        open def get(ref: Capability): (SrcPos, TypeRole) | Null =
            """ If `ref` is in the set, its associated source position, otherwise `null`"""
            var i := 0
            while i < size and (refs(i) `ne` ref): i += 1
            if i < size: locs(i) else: None

        open def clashing(ref: Capability)(using Context): (SrcPos, TypeRole) | Null =
            refPeaks = ref.directPeaks
            if not directPeaks.sharedPeaks(refPeaks).isEmpty:
                var i := 0
                while i < size and refs(i).directPeaks.sharedPeaks(refPeaks).isEmpty: i += 1
                assert(i < size)
                locs(i)
            else: None

        open def put(ref: Capability, loc: (SrcPos, TypeRole))(using Context): Unit =
            """ If `ref` is not yet in the set, add it with given source position"""
            if get(ref) == None:
                ensureCapacity(1)
                refs(size) := ref
                locs(size) := loc
                size += 1
                directPeaks := directPeaks ++ ref.directPeaks

        open def ++=(that: ConsumedSet)(using Context): Unit =
            """ Add all references with their associated positions from `that` which
                are not yet in the set.
            """
            for i in 0 `until` that.size: put(that.refs(i), that.locs(i))

        open def segment(op: => Unit): ConsumedSet =
            """ Run `op` and return any new references it created in a separate `ConsumedSet`.
                The current mutable set is reset to its state before `op` was run.
            """
            start = size
            savedPeaks = directPeaks
            try:
                op
                if size == start: EmptyConsumedSet
                else: ConstConsumedSet(refs.slice(start, size), locs.slice(start, size))
            finally:
                size := start
                directPeaks := savedPeaks
    end MutConsumedSet

    val EmptyConsumedSet = ConstConsumedSet(Array(), Array())
    case class PeaksPair(actual: Refs, hidden: Refs)
    case class DefInfo(tree: ValOrDefDef, symbol: Symbol, hidden: Refs, hiddenPeaks: Refs)

    extension (refs: Refs):
        private def peaks(using Context): Refs = refs.filter(_.isTerminalCapability)
        private def nonPeaks(using Context): Refs = refs.filter(not _.isTerminalCapability)

        private def computeFootprint(followHidden: Boolean)(using Context): Refs =
            """ The footprint of a set of capabilities `refs` is the closure
                of `refs` under `_.captureSetOfInfo`, dropping any shared terminal
                capabilities. If `followHidden` is true, we close under both
                `_.captureSetOfInfo` and `_.hiddenElems`.
            """
            def recur(seen: Refs, acc: Refs, newElems: List[Capability]): Refs =
                trace(i"peaks {acc}, {newElems} = "):
                    match newElems:
                    case newElem :: newElems1:
                        if seen.contains(newElem): recur(seen, acc, newElems1)
                        else:
                            match newElem.stripRestricted.stripExcluded.stripReadOnly:
                            case (_: LocalCap) if not newElem.isKnownClassifiedAs(defn.Caps_SharedCapability):
                                hiddens = if followHidden: newElem.hiddenSet.toList else: Nil
                                recur(seen + newElem, acc + newElem, hiddens ++ newElems1)
                            case _ if newElem.isTerminalCapability: recur(seen + newElem, acc, newElems1)
                            case _:
                                recur(
                                    seen + newElem,
                                    acc + newElem,
                                    newElem.captureSetOfInfo.dropEmpties().elems.toList ++ newElems1
                                )
                    case Nil: acc

            recur(emptyRefs, emptyRefs, refs.toList)

        private def directFootprint(using Context): Refs =
            """ The direct footprint of a set of capabilities `refs` is the closure
                of `refs` under `_.captureSetOfInfo`, dropping any shared terminal
                capabilities.
            """
            computeFootprint(followHidden = False)

        private def completeFootprint(using Context): Refs =
            """ The complete footprint of a set of capabilities `refs` is the closure
                of `refs` under `_.captureSetOfInfo` and `_.hiddenElems`, dropping any shared terminal
                capabilities.
            """
            computeFootprint(followHidden = True)

        private def allPeaks(using Context): Refs =
            """ Same as completeFootprint.peaks under new scheme. Was maximal elements before"""
            completeFootprint.peaks

        private def sharedPeaks(other: Refs)(using Context): Refs =
            """ The shared elements between the peak sets `refs` and `other`.
                These are the core capabilities `r` such that `r` appears (possibly
                classified or readOnly) in one set, the other set contains a capability
                `s` (possibly classified or readOnly) where `s` covers `r`, and at least
                one of the two is not readOnly. Two readOnly capabilities never conflict,
                but a writer of `s` conflicts with a reader of anything inside `s`, and
                a reader of `s` conflicts with a writer of anything inside `s`.
                @see overlapWith, covers in Capability
            """
            def common(refs1: Refs, refs2: Refs) =
                var acc: Refs := emptyRefs
                refs1.foreach: ref =>
                    coreRef = ref.core

                    isCovered =
                        refs2.exists(ref2 => not (ref.isReadOnly and ref2.isReadOnly) and ref2.core.coversLocalCap(coreRef))

                    if isCovered: acc += coreRef
                acc

            assert(refs.forall(_.isTerminalCapability))
            assert(other.forall(_.isTerminalCapability))
            common(refs, other) ++ common(other, refs)

        private def overlapWith(other: Refs)(using Context): Refs =
            """ The overlap of two footprint sets F1 and F2. This contains all exclusive references `r`
                such that one of the following is true:
                 1.
                    - one of the sets contains `r`
                    - the other contains a capability `s` or `s.rd` where `s` covers `r`
                 2.
                    - one of the sets contains `r.rd`
                    - the other contains a capability `s` where `s` covers `r`

                @see covers in Capability
            """
            refs1 = refs
            refs2 = other

            def common(refs1: Refs, refs2: Refs) =
                """ Exclusive capabilities in refs1 that are covered by exclusive or
                    stripped read-only capabilties in refs2
                    + stripped read-only capabilities in refs1 that are covered by an
                      exclusive capability in refs2.
                """
                refs1.filter(ref => ref.isExclusive() and refs2.exists(_.stripReadOnly.covers(ref))) ++ refs1.filter:
                    case ReadOnly(TermRef(prefix: CoreCapability, _) as ref):
                        # We can get away testing only references with at least one field selection
                        # here since stripped readOnly references that equal a reference in refs2
                        # are added by the first clause of the symmetric call to common.
                        refs2.exists(_.covers(prefix))
                    case _: False
                .map(_.stripReadOnly)

            common(refs, other) ++ common(other, refs)
        end overlapWith

        def reduced(using Context): Refs =
            """ Reduce a non-empty footprint set to
                 1. all its non-terminial capabilities if that set is nonempty, or
                 2. all its non-hidden capabilities if that set is nonempty, or
                 3. the set itself if it consists only of hidden terminal capabilities.
            """
            concrete = refs.nonPeaks
            if not concrete.isEmpty: concrete
            else:
                notHidden = refs -- refs.flatMap(_.hiddenSet)
                if not notHidden.isEmpty: notHidden else: refs

        private def transHiddenSet(using Context): Refs =
            """ The non-terminal elements hidden directly or indirectly by a terminal
                capability in `refs`. E g. if `R = {x, <any hiding <y, <any hiding z>>}` then
                its hidden set is `{y, z}`.
            """
            val seen: util.EqHashSet[Capability] = new util.EqHashSet

            def recur(refs: Refs): Refs =
                (emptyRefs /: refs): (elems, elem) =>
                    if seen.add(elem): elems ++ elem.computeHiddenSet(refs => refs ++ recur(refs)) else: elems

            recur(refs)
        end transHiddenSet

        private def deduct(others: Refs)(using Context): Refs =
            """ Subtract all elements that are covered by some element in `others` from this set."""
            refs.filter(ref => not others.exists(_.covers(ref)))

        private def deductSymRefs(sym: Symbol)(using Context): Refs =
            """ Deduct `sym` and `sym*` from `refs`"""
            ref = sym.termRef
            if ref.isTrackableRef: refs - ref else: refs

    extension (ref: Capability) def directPeaks(using Context): Refs = SimpleIdentitySet(ref).directFootprint.peaks

open class SepCheck(checker: CheckCaptures.CheckerAPI) extends tpd.TreeTraverser:
    from .checker import *
    from .SepCheck import *

    private var defsShadow: Refs := emptyRefs
    """ The set of capabilities that are hidden by a polymorphic result type
        of some previous definition.
    """

    private var previousDefs: List[DefInfo] := Nil
    """ The previous val or def definitions encountered during separation checking
        in reverse order. These all enclose and precede the current traversal node.
    """

    private var consumed: MutConsumedSet := MutConsumedSet()
    """ The set of references that were consumed so far in the current method"""

    private var openLabeled: List[(Name, mutable.ListBuffer[ConsumedSet])] := Nil
    """ Infos about Labeled expressions enclosing the current traversal point.
        For each labeled expression, it's label name, and a list buffer containing
        all consumed sets of return expressions referring to that label.
    """

    private def formalCaptures(arg: Tree)(using Context): Refs =
        """ The deep capture set of an argument or prefix widened to the formal parameter, if
            the latter contains an `any`.
        """
        arg.formalType.orElse(arg.nuType).spanCaptureSet.elems

    private def spanCaptures(tree: Tree)(using Context): Refs =
        """ The span capture set of the type of `tree`."""
        match tree.nuType.widen:
        case (_: MethodOrPoly) if tree.symbol.`is`(Method): tree.symbol.useSet.elems
        case _: tree.nuType.spanCaptureSet.elems

    private def deepCaptures(tree: Tree)(using Context): Refs =
        """ The deep capture set of the type of `tree`"""
        tree.nuType.deepCaptureSet.elems

    # ---- Error reporting TODO Once these are stabilized, move to messages -----" +

    open def synthNote(tree: Tree)(using Context): String =
        if tree.span.isZeroExtent:
            def synthText =
                if tree.isInstanceOf[DefTree]: i"definition of {tree.symbol} in:  {tree}" else: i"tree:  {tree}"

            i"\n\nThe error occurred for a synthesized {synthText}"
        else: ""

    open def overlapStr(hiddenSet: Refs, clashSet: Refs)(using Context): String =
        hiddenFootprint = hiddenSet.directFootprint
        clashFootprint = clashSet.directFootprint
        shared = hiddenFootprint.overlapWith(clashFootprint).reduced
        if shared.isEmpty: i"{CaptureSet(shared)}"
        else:
            match shared.nth(0):
            case (localCap: LocalCap):
                if ctx.settings.YccVerbose.value: i"{{{localCap}}}"
                else: i"{{`{localCap}` of {localCap.ccOwnerStr}}}"
            case _: i"{CaptureSet(shared)}"

    open def sepApplyError(fn: Tree, parts: List[Tree], polyArg: Tree, clashing: Tree)(using Context): Unit =
        """ Report a separation failure in an application `fn(args)`
            @param fn          the function
            @param parts       the function prefix followed by the flattened argument list
            @param polyArg     the clashing argument to a polymorphic formal
            @param clashing    the argument, function prefix, or entire function application result with
                               which it clashes,
        """
        polyArgIdx = parts.indexOf(polyArg).ensuring(_ >= 0) - 1
        clashIdx = parts.indexOf(clashing)  # -1 means entire function application

        def paramName(mt: Type, idx: Int): Option[Name] =
            match mt:
            case MethodType(pnames) as mt:
                if idx < pnames.length: Some(pnames(idx)) else: paramName(mt.resType, idx - pnames.length)
            case (mt: PolyType): paramName(mt.resType, idx)
            case _: `None`

        def formalName =
            match paramName(fn.nuType.widen, polyArgIdx):
            case Some(pname): i"{pname} "
            case _: ""

        def qualifier =
            match methPart(fn):
            case Select(qual, _): qual
            case _: EmptyTree

        def isShowableMethod = fn.symbol.exists and not defn.isFunctionSymbol(fn.symbol.maybeOwner)
        def funType = if fn.symbol.exists and not qualifier.isEmpty: qualifier.nuType else: fn.nuType

        def funStr =
            if isShowableMethod: i"{fn.symbol}: {fn.symbol.info}" else: i"a function of type {funType.widen}"

        def clashArgStr =
            match clashIdx:
            case -1: "function result"
            case 0: "function prefix"
            case 1: "first argument "
            case 2: "second argument"
            case 3: "third argument "
            case n: s"{n}th argument  "

        def clashTypeStr =  # we already mentioned the type in `funStr`
            if clashIdx == 0 and not isShowableMethod: "" else: i" with type  {clashing.nuType}"

        hiddenSet = formalCaptures(polyArg).transHiddenSet
        clashSet = if clashIdx == -1: deepCaptures(clashing) else: spanCaptures(clashing)
        hiddenFootprint = hiddenSet.completeFootprint
        clashFootprint = clashSet.completeFootprint
        report.error(
            em"Separation failure: argument of type  {polyArg.nuType}\n          |to {funStr}\n          |corresponds to capture-polymorphic formal parameter {formalName}of type  {polyArg.formalType}\n          |and hides capabilities  {CaptureSet(hiddenSet)}.\n          |Some of these overlap with the captures of the {clashArgStr.trim}{clashTypeStr}.\n          |\n          |  Hidden set of current argument        : {CaptureSet(hiddenSet)}\n          |  Hidden footprint of current argument  : {CaptureSet(hiddenFootprint.nonPeaks)}\n          |  Capture set of {clashArgStr}        : {CaptureSet(clashSet)}\n          |  Footprint set of {clashArgStr}      : {CaptureSet(clashFootprint.nonPeaks)}\n          |  The two sets overlap at               : {overlapStr(hiddenFootprint, clashFootprint)}",
            polyArg.srcPos
        )

    open def sepUseError(tree: Tree, clashingDef: ValOrDefDef | Null, used: Refs, hidden: Refs)(using Context): Unit =
        """ Report a use/definition failure, where a previously hidden capability is
            used again.
            @param tree        the tree where the capability is used
            @param clashing    the tree where the capability is previously hidden,
                               or emptyTree if none exists
            @param used        the uses of `tree`
            @param hidden      the hidden set of the clashing def,
                               or the global hidden set if no clashing def exists
        """
        if clashingDef != None:
            def resultStr = if clashingDef.isInstanceOf[DefDef]: " result" else: ""
            #println(i"sep use error: previous ${clashingDef.tpt.nuType}, ref = $used")
            report.error(
                em"Separation failure: Illegal access to {overlapStr(hidden, used)} which is hidden by the previous definition\n            |of {clashingDef.symbol} with{resultStr} type {clashingDef.tpt.nuType}.\n            |This type hides capabilities  {CaptureSet(hidden)}{synthNote(tree)}",
                tree.srcPos
            )
        else:
            report.error(
                em"Separation failure: illegal access to {overlapStr(hidden, used)} which is hidden by some previous definitions\n            |No clashing definitions were found. This might point to an internal error.",
                tree.srcPos
            )

    open def consumeError(ref: Capability, loc: (SrcPos, TypeRole), pos: SrcPos)(using Context): Unit =
        """ Report a failure where a previously consumed capability is used again,
            @param ref     the capability that is used after being consumed
            @param loc     the position where the capability was consumed
            @param pos     the position where the capability was used again
        """
        val (locPos, role) = loc
        report.error(
            em"Separation failure: Illegal access to {ref}, which was {role.howConsumed}\n          |on line {locPos.line + 1} and therefore is no longer available.",
            pos
        )

    open def consumeInLoopError(ref: Capability, loc: (SrcPos, TypeRole))(using Context): Unit =
        """ Report a failure where a capability is consumed in a loop.
            @param ref     the capability
            @param pos     the position where the capability was consumed
        """
        val (pos, role) = loc
        report.error(
            em"Separation failure: {ref} appears in a loop, therefore it cannot\n          |be {role.howConsumed}.",
            pos
        )

    # ------------ Checks -----------------------------------------------------

    private def checkApply(fn: Tree, args: List[Tree], app: Tree, deps: collection.Map[Tree, List[Tree]], resultPeaks: Refs)(using Context): Unit =
        """ Check separation between different arguments and between function
            prefix and arguments. A capability cannot be hidden by one of these arguments
            and also be either explicitly referenced or hidden by the prefix or another
            argument. "Hidden" means: the capability is in the deep capture set of the
            argument and appears in the hidden set of the corresponding (capture-polymorphic)
            formal parameter. Howeber, we do allow explicit references to a hidden
            capability in later arguments, if the corresponding formal parameter mentions
            the parameter where the capability was hidden. For instance in

              def seq(x: () => Unit; y ->{any, x} Unit): Unit
              def f: () ->{io} Unit

            we do allow `seq(f, f)` even though `{f, io}` is in the hidden set of the
            first parameter `x`, since the second parameter explicitly mentions `x` in
            its capture set.

            Also check separation via checkType within individual arguments widened to their
            formal paramater types.

            @param fn            the applied function
            @param args          the flattened argument lists
            @param app           the entire application tree
            @param deps          cross argument dependencies: maps argument trees to
                                 those other arguments that where mentioned by coorresponding
                                 formal parameters.
            @param resultPeaks   peaks in the result type that could interfere with the
                                 hidden sets of formal parameters
        """
        val (qual, fnCaptures) =
            match methPart(fn):
            case Select(qual, _): (qual, qual.nuType.captureSet)
            case fn1 if fn1.symbol.`is`(Method): (fn1, fn1.symbol.useSet)
            case fn1: (fn1, CaptureSet.empty)
        var currentPeaks := PeaksPair(fnCaptures.elems.allPeaks, emptyRefs)
        partsWithPeaks = mutable.ListBuffer[(Tree, PeaksPair)]() += (qual, currentPeaks)
        capt.println:
            i"check separate {fn}({args}), fnCaptures = {fnCaptures},\n         |  formalCaptures = {args.map(arg => CaptureSet(formalCaptures(arg)))},\n         |  actualCaptures = {args.map(arg => CaptureSet(spanCaptures(arg)))},\n         |  resultPeaks = {resultPeaks},\n         |  deps = {deps.toList}"
        parts = qual :: args
        var reported: SimpleIdentitySet[Tree] := SimpleIdentitySet.empty
        for arg in args:
            argPeaks =
                PeaksPair(
                    spanCaptures(arg).allPeaks,
                    if arg.needsSepCheck: formalCaptures(arg).transHiddenSet.allPeaks else: emptyRefs
                )

            argDeps = deps(arg)

            def clashingPart(argPeaks: Refs, selector: PeaksPair => Refs): Tree =
                match partsWithPeaks.find((prev, prevPeaks) => not argDeps.contains(prev) and not selector(prevPeaks).sharedPeaks(argPeaks).isEmpty):
                case Some(prev, _): prev
                case `None`: EmptyTree

            # 1. test argPeaks.actual against previously captured hidden sets
            if not argPeaks.actual.sharedPeaks(currentPeaks.hidden).isEmpty:
                clashing = clashingPart(argPeaks.actual, _.hidden)
                if not clashing.isEmpty:
                    sepApplyError(fn, parts, clashing, arg)
                    reported += clashing
                else: assert(not argDeps.isEmpty)
            if arg.needsSepCheck:
                #println(i"testing $arg, formal = ${arg.formalType}, peaks = ${argPeaks.actual}/${argPeaks.hidden} against ${currentPeaks.actual}")
                checkType(arg.formalType, arg.srcPos, TypeRole.Argument(arg, fn.symbol))
                # 2. test argPeaks.hidden against previously captured actuals
                if not argPeaks.hidden.sharedPeaks(currentPeaks.actual).isEmpty:
                    clashing = clashingPart(argPeaks.hidden, _.actual)
                    if not clashing.isEmpty:
                        if not reported.contains(clashing):
                            #println(i"CLASH $arg / ${argPeaks.formal} vs $clashing / ${peaksOfTree(clashing).actual} / ${spanCaptures(clashing).peaks}")
                            sepApplyError(fn, parts, arg, clashing)
                    else: assert(not argDeps.isEmpty)
            partsWithPeaks += (arg, argPeaks)
            currentPeaks :=
                PeaksPair(currentPeaks.actual ++ argPeaks.actual, currentPeaks.hidden ++ argPeaks.hidden)
        if not resultPeaks.isEmpty:
            lazy val partPeaks = partsWithPeaks.toMap
            for arg in args:
                if arg.needsSepCheck and not partPeaks(arg).hidden.sharedPeaks(resultPeaks).isEmpty:
                    sepApplyError(fn, parts, arg, app)
    end checkApply

    open def checkAssign(tree: Assign)(using Context): Unit =
        val Assign(lhs, rhs) = tree
        match lhs.nuType:
        case (lhsType: ObjectCapability) if lhsType.pathOwner.exists:
            lhsOwner = lhsType.pathOwner

            def escapes(ref: Capability): Boolean =
                """ A reference escapes into an outer var if it would have produced a
                    level error if it did not have an Unscoped, unprefixed LocalCap
                    in some underlying capture set.
                """
                match ref.pathRoot:
                case LocalCap(NoPrefix) as ref if ref.classifier.derivesFrom(defn.Caps_Unscoped):
                    # we have an escaping reference if the LocalCap's adjusted owner
                    # is properly contained inside the scope of the variable.
                    ref.ccOwner.widenOwner(skipModules = False).isProperlyContainedIn(lhsOwner)
                case _:  # ref itself is not levelOK  # ... and ...
                    ref.visibility.isProperlyContainedIn(lhsOwner) and not ref.isTerminalCapability
                    and ref.captureSetOfInfo.elems.exists(escapes)
                # some underlying capability escapes

            escaping = spanCaptures(rhs).filter(escapes)
            capt.println:
                i"check assign {tree}, {lhsOwner}, escaping = {escaping}, {escaping.directFootprint.nonPeaks}"
            checkConsumedRefs(
                escaping.directFootprint.nonPeaks,
                rhs.nuType,
                TypeRole.RHS(rhs, lhs.symbol),
                s"the value assigned to {lhs.symbol} refers to",
                tree.srcPos
            )
        case _: ()
    end checkAssign

    private def isCoverageLiftedTemp(tree: Tree)(using Context): Boolean =
        """ Is `tree` a coverage-lifted local temp or a reference to one?
            These aliases are identified through the attachment set by `LiftCoverage`,
            not by broad synthetic checks.
        """
        match tree:
        case (tree: ValDef): tree.symbol.exists and LiftCoverage.isCoverageLiftedTemp(tree.symbol)
        case (tree: Ident): tree.symbol.exists and LiftCoverage.isCoverageLiftedTemp(tree.symbol)
        case _: False

    private def isPatmatCast(tree: Tree)(using Context): Boolean =
        match tree:
        case (tree: TypeApply): tree.symbol == defn.Any_typeCast
        case _: False

    open def checkUse(tree: Tree)(using Context): Unit =
        """ 1. Check that the capabilities used at `tree` don't overlap with
               capabilities hidden by a previous definition.
            2. Also check that none of the used capabilities was consumed before.
        """
        used = tree.markedFree.elems
        if not used.isEmpty and not isCoverageLiftedTemp(tree) and not isPatmatCast(tree):
            capt.println(i"check use {tree}: {used}")
            usedPeaks = used.allPeaks
            if not defsShadow.allPeaks.sharedPeaks(usedPeaks).isEmpty:
                # Drop all Selects unless they select from a `this`
                def pathRoot(tree: Tree): Tree =
                    match tree:
                    case Select(This(_), _): tree
                    case Select(prefix, _): pathRoot(prefix)
                    case _: tree

                rootSym = pathRoot(tree).symbol

                def findClashing(prevDefs: List[DefInfo]): Option[DefInfo] =
                    match prevDefs:
                    case prevDef :: prevDefs1:
                        if prevDef.symbol == rootSym: Some(prevDef)
                        else if not prevDef.hiddenPeaks.sharedPeaks(usedPeaks).isEmpty: Some(prevDef)
                        else: findClashing(prevDefs1)
                    case Nil: `None`

                match findClashing(previousDefs):
                case Some(clashing):
                    #println(i"check use $tree, $used, $rootSym, ${clashing.symbol}")
                    if clashing.symbol != rootSym: sepUseError(tree, clashing.tree, used, clashing.hidden)
                case `None`: sepUseError(tree, None, used, defsShadow)
            for ref in used:
                loc = consumed.clashing(ref)
                if loc != None:
                    # println(i"consumed so far ${consumed.refs.toList} with peaks ${consumed.directPeaks.toList}, used = $used, exposed = ${ref.directPeaks }")
                    consumeError(ref, loc, tree.srcPos)
    end checkUse

    open def explicitRefs(tp: Type)(using Context): Refs =
        """ If `tp` denotes some version of a singleton capability `x.type` the set `{x}`
            otherwise the empty set.
        """
        match tp:
        case (tp: (TermRef | ThisType)) if tp.isTrackableRef: tp.singletonCaptureSet.elems
        case AnnotatedType(parent, _): explicitRefs(parent)
        case AndType(tp1, tp2): explicitRefs(tp1) ++ explicitRefs(tp2)
        case OrType(tp1, tp2): explicitRefs(tp1) ** explicitRefs(tp2)
        case _: emptyRefs

    open def checkConsumedRefs(refsToCheck: Refs, tpe: Type, role: TypeRole, descr: => String, pos: SrcPos)(using Context) =
        """ Check validity of consumed references `refsToCheck`. The references are consumed
            because they are hidden in a LocalCap result type or they are referred
            to in an argument to a consume parameter or in a prefix of a consume method --
            which one applies is determined by the role parameter.

            This entails the following checks:
             - The reference must be defined in the same method or class as
               the access.
             - If the reference is to a term parameter, that parameter must be
               marked as consume as well.
             - If the reference is to a this type of the enclosing class, the
               access must be in a consume method.

            References that extend caps.Sharable are excluded from checking.
            As a side effect, add all checked references with the given position `pos`
            to the global `consumed` map.

            @param refsToCheck   the references to check
            @param tpe           the type containing those references
            @param role          the role in which the type apears
            @param descr         a textual description of the type and its relationship with the checked reference
            @param pos           position for error reporting
        """
        badParams = mutable.ListBuffer[Symbol]()
        def currentOwner = role.dclSym.orElse(ctx.owner)
        for hiddenRef in refsToCheck:
            if not hiddenRef.stripReadOnly.isKnownClassifiedAs(defn.Caps_SharedCapability):
                match hiddenRef.pathRoot:
                case (ref: TermRef) if ref.symbol != role.dclSym:
                    refSym = ref.symbol
                    if currentOwner.enclosingMethodOrClassOrObject.isProperlyContainedIn(refSym.enclosingMethodOrClassOrObject):
                        report.error(em"Separation failure: {descr} non-local {refSym}", pos)
                    else if refSym.`is`(TermParam) and not refSym.isConsume and currentOwner.isContainedIn(refSym.owner):
                        badParams += refSym
                case (ref: ThisType):
                    def enclMethod(sym: Symbol): Symbol =
                        encl = sym.enclosingMethodOrClassOrObject
                        if encl.isAnonymousFunction: enclMethod(encl.owner) else: encl

                    encl = enclMethod(currentOwner)
                    if not encl.`is`(Synthetic) and not encl.hasAnnotation(defn.ConsumeAnnot):
                        report.error(
                            em"Separation failure: {descr} enclosing instance of class {ref.cls}.\n                    |The access must be in a consume method to allow this.",
                            pos
                        )
                case _: ()
        if badParams.nonEmpty:
            def paramsStr(params: List[Symbol]): String =
                match (params: @unchecked):
                case p :: Nil: i"{p.name}"
                case p :: p2 :: Nil: i"{p.name} and {p2.name}"
                case p :: ps: i"{p.name}, {paramsStr(ps)}"

            val (pluralS, singleS) = if badParams.tail.isEmpty: ("", "s") else: ("s", "")
            report.error(
                em"Separation failure: {descr} parameter{pluralS} {paramsStr(badParams.toList)}.\n            |The parameter{pluralS} need{singleS} to be annotated with consume to allow this.",
                pos
            )
        match role:
        case (_: TypeRole.Argument) | (_: TypeRole.Qualifier) | (_: TypeRole.RHS):
            for ref in refsToCheck:
                if not ref.stripReadOnly.isKnownClassifiedAs(defn.Caps_SharedCapability):
                    consumed.put(ref, (pos, role))
        case _: ()

    open def checkType(tpe: Type, pos: SrcPos, role: TypeRole)(using Context): Unit =
        """ Check separation conditions of type `tpe` that appears in `role`.
             1. Check that the parts of type `tpe` are mutually separated, as defined in
                `checkParts` below.
             2. Check that validity of all references consumed by the type as defined in
                `checkLegalRefs` below
        """
        extension (refs: Refs):
            def pruned =
                """ Deduct some elements from `refs` according to the role of the checked type `tpe`:
                     - If the the type apears as a (result-) type of a definition of `x`, deduct
                         `x` and `x*`.
                     - If the checked type (or, for arguments, the actual type of the argument)
                       is morally a singleton type `y.type` deduct `y` and `y*` as well.
                """
                deductedType =
                    match role:
                    case TypeRole.Argument(arg, _): arg.tpe
                    case _: tpe

                refs.deductSymRefs(role.dclSym).deduct(explicitRefs(deductedType))

        def sepTypeError(parts: List[Type], genPart: Type, otherPart: Type): Unit =
            captured = genPart.deepCaptureSet.elems
            hiddenSet = captured.transHiddenSet.pruned
            clashSet = otherPart.deepCaptureSet.elems
            var deepClashSet := clashSet.completeFootprint.nonPeaks.pruned
            if deepClashSet.isEmpty: deepClashSet := clashSet.completeFootprint.pruned
            report.error(
                em"Separation failure in {role.description} {tpe}.\n            |One part,  {genPart}, hides capabilities  {CaptureSet(hiddenSet)}.\n            |Another part,  {otherPart},  captures capabilities  {CaptureSet(deepClashSet)}.\n            |The two sets overlap at  {overlapStr(hiddenSet, deepClashSet)}.",
                pos
            )

        def checkParts(parts: List[Type]): Unit =
            """ Check that the parts of type `tpe` are mutually separated.
                This means that references hidden in some part of the type may not
                be explicitly referenced or hidden in some other part.
            """
            var currentPeaks := PeaksPair(emptyRefs, emptyRefs)
            partsWithPeaks = mutable.ListBuffer[(Type, PeaksPair)]()
            for part in parts:
                captured = part.deepCaptureSet.elems.pruned
                hidden = captured.transHiddenSet.pruned
                actual = captured ++ hidden
                partPeaks = PeaksPair(actual.allPeaks, hidden.allPeaks)

                #[
                println(i"""check parts $parts
                           |current = ${currentPeaks.actual}/${currentPeaks.hidden}
                           |new = $captured/${captured.hiddenSet.pruned}
                           |new = ${captured.peaks}/${captured.hiddenSet.pruned.peaks}""")
                ]#

                def clashingPart(argPeaks: Refs, selector: PeaksPair => Refs): Type =
                    match partsWithPeaks.find((prev, prevPeaks) => not selector(prevPeaks).sharedPeaks(argPeaks).isEmpty):
                    case Some(prev, _): prev
                    case `None`: NoType

                if not partPeaks.actual.sharedPeaks(currentPeaks.hidden).isEmpty:
                    #println(i"CLASH ${partPeaks.actual} with ${currentPeaks.hidden}")
                    clashing = clashingPart(partPeaks.actual, _.hidden)
                    #println(i"CLASH ${partPeaks.actual} with ${currentPeaks.hidden}")
                    if clashing.exists: sepTypeError(parts, clashing, part)
                if not partPeaks.hidden.sharedPeaks(currentPeaks.actual).isEmpty:
                    clashing = clashingPart(partPeaks.hidden, _.actual)
                    if clashing.exists: sepTypeError(parts, part, clashing)
                partsWithPeaks += (part, partPeaks)
                currentPeaks :=
                    PeaksPair(currentPeaks.actual ++ partPeaks.actual, currentPeaks.hidden ++ partPeaks.hidden)
        end checkParts

        object traverse extends TypeAccumulator[Captures]:
            """ A traverser that collects part lists to check for separation conditions.
                The accumulator of type `Captures` indicates what kind of captures were
                encountered in previous parts.
            """
            var toCheck: List[List[Type]] := Nil
            """ A stack of part lists to check. We maintain this since immediately
                checking parts when traversing the type would check innermost to outermost.
                But we want to check outermost parts first since this prioritizes errors
                that are more obvious.
            """

            private val seen = mutable.Set.empty[Symbol]

            def apply(c: Captures, t: Type) =
                if variance < 0: c
                else:
                    t1 = t.dealias
                    match t1:
                    case AppliedType(tycon, args) as t:
                        c1 = foldOver(Captures.`None`, t)
                        if c1 == Captures.NeedsCheck: toCheck := (tycon :: args) :: toCheck
                        c.add(c1)
                    case CapturingType(parent, cs) as t:
                        c1 = self(c, parent)
                        if cs.elems.exists(_.core.isInstanceOf[LocalCap]): c1.add(Captures.Hidden)
                        else if not cs.elems.isEmpty: c1.add(Captures.Explicit)
                        else: c1
                    case (t: TypeRef) if t.symbol.isAbstractOrParamType:
                        if seen.contains(t.symbol): c
                        else:
                            seen += t.symbol
                            apply(apply(c, t.prefix), t.info.bounds.hi)
                    case t: foldOver(c, t)

        def checkNoTParamBounds(refsToCheck: Refs, descr: => String, pos: SrcPos): Unit =
            """ Check that no LocalCaps from the bounds of parameters or abstract types
                are hidden in the result. See issue #24539
            """
            for ref in refsToCheck:
                match ref:
                case (ref: LocalCap):
                    match ref.origin:
                    case Origin.InDecl(sym, _) if sym.isAbstractOrParamType:
                        report.error(
                            em"Separation failure: {descr} {ref}, which appears in the bound of {sym}.\n                      |This is not allowed. The {sym} has to be returned explicitly in the result type.",
                            pos
                        )
                    case _: ()
                case _: ()

        def checkLegalRefs() =
            """ If `tpe` appears as a (result-) type of a definition, treat its
                hidden set of locally owned LocalCaps minus its explicitly declared footprint
                as consumed. If `tpe` appears as an argument to a consume parameter, treat
                its footprint as consumed.
            """
            match role:
            # have inferred universal types. TODO come back to this;
            # either infer more precise types for such binders or
            # "see through them" when we look at hidden sets.
            case TypeRole.Result(sym, _):  # We don't check so far binders in patterns since they
                if not sym.`is`(Case):
                    var refs := tpe.deepCaptureSet.elems

                    refsCaps =
                        refs.filter: elem =>
                            match elem.core:
                            case (core: LocalCap): core.ccOwner.isContainedIn(sym)
                            case _: False

                    refsStar = refsCaps.transHiddenSet
                    toCheck = refsStar.directFootprint.nonPeaks.deduct(refs.directFootprint.nonPeaks)
                    def descr = i"{role.description} {tpe} hides"
                    checkConsumedRefs(toCheck, tpe, role, descr, pos)
                    checkNoTParamBounds(refsStar, descr, pos)
            case TypeRole.Argument(arg, _):
                if tpe.hasAnnotation(defn.ConsumeAnnot):
                    capts = spanCaptures(arg).directFootprint.nonPeaks
                    checkConsumedRefs(
                        capts,
                        tpe,
                        role,
                        i"argument to consume parameter with type {arg.nuType} refers to",
                        pos
                    )
            case _: ()

        if not tpe.hasAnnotation(defn.UntrackedCapturesAnnot):
            traverse(Captures.`None`, tpe)
            traverse.toCheck.foreach(checkParts)
            checkLegalRefs()
    end checkType

    open def checkType(tpt: Tree, sym: Symbol)(using Context): Unit =
        """ Check the (result-) type of a definition of symbol `sym`"""
        checkType(
            tpt.nuType,
            tpt.srcPos,
            TypeRole.Result(sym, inferred = tpt.isInstanceOf[InferredTypeTree])
        )

    private def collectMethodTypes(tp: Type): List[TermLambda] =
        """ The list of all individual method types making up some potentially
            curried method type.
        """
        match tp:
        case (tp: MethodType): tp :: collectMethodTypes(tp.resType)
        case (tp: PolyType): collectMethodTypes(tp.resType)
        case _: Nil

    private def dependencies(fn: Tree, argss: List[List[Tree]], app: Tree)(using Context): (collection.Map[Tree, List[Tree]], Refs) =
        """ The inter-parameter dependencies of the function reference `fn` applied
            to the argument lists `argss`. For instance, if `f` has type

              f(x: A, y: B^{any, x}, z: C^{x, y}): D

            then the dependencies of an application `f(a, b, c)` of type C^{y} is the map

              [ b -> [a]
              , c -> [a, b] ]

           It also returns the interfering peaks of the result of the application. They are the
           peaks of argument captures and deep captures of the result function type, minus the
           those dependent on parameters. For instance,
           if `f` has the type (x: A, y: B, c: C) -> (op: () ->{b} Unit) -> List[() ->{x, y, a} Unit], its interfering
           peaks will be the peaks of `a` and `b`.
        """
        def isFunApply(sym: Symbol) = sym.name == nme.apply and defn.isFunctionClass(sym.owner)
        mtpe = if fn.symbol.exists and not isFunApply(fn.symbol): fn.symbol.info else: fn.nuType.widen
        mtps = collectMethodTypes(mtpe)
        assert(mtps.hasSameLengthAs(argss), i"diff for {fn}: {fn.symbol} /// {mtps} /// {argss}")
        mtpsWithArgs = mtps.zip(argss)
        argMap = mtpsWithArgs.toMap
        deps = mutable.LinkedHashMap[Tree, List[Tree]]().withDefaultValue(Nil)

        def argOfDep(dep: Capability): Option[Tree] =
            match dep:
            case (dep: TermParamRef): Some(argMap(dep.binder)(dep.paramNum))
            case (dep: ThisType) if dep.cls == fn.symbol.owner:
                val Select(qual, _) = (fn: @unchecked)  # TODO can we use fn instead?
                Some(qual)
            case _: `None`

        def recordDeps(formal: Type, actual: Tree) =
            def captures = formal.captureSet
            for dep in captures.elems.toList:
                referred = argOfDep(dep)
                deps(actual) ++= referred

        inline def isLocalRef(x: Capability): Boolean = x.isInstanceOf[TermParamRef]

        def resultArgCaptures(tpe: Type): Refs =
            def collectRefs(args: List[Type], res: Type) =
                args.foldLeft(resultArgCaptures(res))((refs, arg) => refs ++ arg.captureSet.elems)

            match tpe:
            case defn.FunctionOf(args, resultType, isContextual): collectRefs(args, resultType)
            case defn.RefinedFunctionOf(mt): collectRefs(mt.paramInfos, mt.resType)
            case CapturingType(parent, refs): resultArgCaptures(parent) ++ tpe.boxedCaptureSet.elems
            case _: emptyRefs

        for (mt, args) in mtpsWithArgs:
            for (formal, arg) in mt.paramInfos.zip(args): recordDeps(formal, arg)
        resultType = mtpe.finalResultType

        resultCaptures =
            (resultArgCaptures(resultType) ++ resultType.deepCaptureSet.elems).filter(not isLocalRef(_))

        # See i23726.scala why deepCaptureSet is needed here.
        resultPeaks = resultCaptures.allPeaks
        capt.println(i"deps for {app} = {deps.toList}")
        (deps, resultPeaks)
    end dependencies

    private def traverseApply(app: Tree)(using Context): Unit =
        """ Decompose an application into a function prefix and a list of argument lists.
            If some of the arguments need a separation check because they are capture polymorphic,
            perform a separation check with `checkApply`
        """
        def recur(tree: Tree, argss: List[List[Tree]]): Unit =
            match tree:
            case Apply(fn, args): recur(fn, args :: argss)
            case TypeApply(fn, args): recur(fn, argss)  # skip type arguments
            case _:
                if argss.nestedExists(_.needsSepCheck):
                    val (deps, resultPeaks) = dependencies(tree, argss, app)
                    checkApply(tree, argss.flatten, app, deps, resultPeaks)

        recur(app, Nil)

    open def isAssumedSeparate(tree: Tree)(using Context): Boolean =
        """ Is `tree` an application of caps.unsafe.unsafeAssumeSeparate?
            or a synthetic application of throw new MatchError(...)?
        """
        match tree:
        case (tree: Apply):
            tree.symbol == defn.Caps_unsafeAssumeSeparate
            or tree.symbol == defn.throwMethod and tree.span.isZeroExtent and tree.args.head.tpe.classSymbol == defn.MatchErrorClass
        case _: False

    open def pushDef(tree: ValOrDefDef, hiddenByDef: Refs)(using Context): Unit =
        defsShadow ++= hiddenByDef
        previousDefs := DefInfo(tree, tree.symbol, hiddenByDef, hiddenByDef.allPeaks) :: previousDefs

    open def checkValOrDefDef(tree: ValOrDefDef)(using Context): Unit =
        """ Check (result-) type of `tree` for separation conditions using `checkType`.
            Excluded are parameters and definitions that have an =unsafeAssumeSeparate
            application as right hand sides.
            Also excluded are local temps marked by `LiftCoverage`, which are aliases
            introduced solely to preserve coverage evaluation order.
            Hidden sets of checked definitions are added to `defsShadow`.
        """
        sym = tree.symbol
        if not sym.isOneOf(TermParamOrAccessor) and not sym.needsResultRefinement and not isAssumedSeparate(tree.rhs) and not isCoverageLiftedTemp(tree):
            capt.println:
                i"sep check def {sym}: {tree.tpt.nuType} with {spanCaptures(tree.tpt).transHiddenSet.directFootprint}"
            checkType(tree.tpt, sym)
            pushDef(tree, spanCaptures(tree.tpt).transHiddenSet.deductSymRefs(sym))

    open def inSection[T](op: => T)(using Context): T =
        savedDefsShadow = defsShadow
        savedPreviousDefs = previousDefs
        try: op
        finally:
            previousDefs := savedPreviousDefs
            defsShadow := savedDefsShadow

    open def traverseSection[T](tree: Tree)(using Context) = inSection(traverseChildren(tree))

    # We currently skip inline method bodies since these seem to generate
    # spurious recheck completions. Test case is i20237.scala
    open def skippable(sym: Symbol)(using Context): Boolean =
        """ Should separatiion checking be disabled for the body of this method?"""
        sym.isInlineMethod or sym.`is`(Synthetic) and sym.name.startsWith("_")

    # Approximation of case class getters _1, _2, ... . We can't separation check them
    # or colltest5/CollectionStrawManCC5_1.scala would fail with an error in
    # case class Filter. TODO Investigate to decide what needs to be done
    #  - Can we make the accessors work somehow?
    #  - If not, should we disable just accessors or all synthetic methods?
    # Reporting an error in a synthetic method is very frustrating since we don't have
    # a position with source code to show. On the other hand, skipping all synthetic members
    # might cause soundness issues.

    open def traverse(tree: Tree)(using Context): Unit =
        """ Traverse `tree` and perform separation checks everywhere"""
        if not isAssumedSeparate(tree):
            trace(i"checking separate {tree}"):
                checkUse(tree)
                match tree:
                case Select(qual, _) as tree if tree.symbol.`is`(Method) and tree.symbol.isConsume:
                    traverseChildren(tree)
                    checkConsumedRefs(
                        spanCaptures(qual).directFootprint.nonPeaks,
                        qual.nuType,
                        TypeRole.Qualifier(qual, tree.symbol),
                        i"call prefix of consume {tree.symbol} refers to",
                        qual.srcPos
                    )
                case (tree: GenericApply):
                    traverseChildren(tree)
                    match tree.tpe:
                    case (_: MethodOrPoly): ()
                    case _: traverseApply(tree)
                case (tree: Assign):
                    traverseChildren(tree)
                    checkAssign(tree)
                case (_: Block) | (_: Template): traverseSection(tree)
                case (tree: ValDef):
                    traverseChildren(tree)
                    if not tree.name.`is`(WildcardParamName): checkValOrDefDef(tree)
                case (tree: DefDef):
                    if skippable(tree.symbol): capt.println(i"skipping sep check of {tree.symbol}")
                    else:
                        inSection:
                            consumed.segment:
                                for params in tree.paramss:
                                    for case (param: ValDef) in params: pushDef(param, emptyRefs)
                                traverseChildren(tree)
                    checkValOrDefDef(tree)
                case If(cond, thenp, elsep):
                    traverse(cond)
                    thenConsumed = consumed.segment(traverse(thenp))
                    elseConsumed = consumed.segment(traverse(elsep))
                    consumed ++= thenConsumed
                    consumed ++= elseConsumed
                case Labeled(bind, expr) as tree:
                    consumedBuf = mutable.ListBuffer[ConsumedSet]()
                    openLabeled := (bind.name, consumedBuf) :: openLabeled
                    traverse(expr)
                    for cs in consumedBuf: consumed ++= cs
                    openLabeled := openLabeled.tail
                case Return(expr, _ as `from`):
                    retConsumed = consumed.segment(traverse(expr))
                    match `from`:
                    case Ident(name): for (lbl, consumedBuf) in openLabeled: if lbl == name: consumedBuf += retConsumed
                    case _: ()
                case Match(sel, cases):
                    # Matches without returns might still be kept after pattern matching to
                    # encode table switches.
                    traverse(sel)
                    caseConsumed = [consumed.segment(traverse(cas)) for cas in cases]
                    caseConsumed.foreach(consumed ++= _)
                case (tree: TypeDef) if tree.symbol.isClass: consumed.segment(traverseChildren(tree))
                case (tree: WhileDo):
                    loopConsumed = consumed.segment(traverseChildren(tree))
                    if loopConsumed.size != 0:
                        val (ref, loc) = loopConsumed.toMap.head
                        consumeInLoopError(ref, loc)
                case _: traverseChildren(tree)
end SepCheck
