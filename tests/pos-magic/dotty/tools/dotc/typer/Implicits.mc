# package dotty.tools
# package dotc
# package typer
from .backend.sjs import JSDefinitions
from .core import *
from .ast import TreeTypeMap, tpd, untpd
from .util.Spans import *
from .util.Stats import monitored, record
from .printing import Printer, Showable
from .printing.Texts import *
from .Contexts import *
from .Types import *
from .Flags import *
from .Mode import ImplicitsEnabled
from .NameKinds import ContextBoundParamName, LazyImplicitName
from .Symbols import *
from .Types import *
from .Decorators import *
from .Names import *
from .StdNames import *
from .ProtoTypes import *
from .ErrorReporting import *
from .Inferencing import fullyDefinedType, isFullyDefined
from .Scopes import newScope
from .Typer import BindingPrec
from .BindingPrec import *
from .Hashable import *
from .util import EqHashMap, Stats
from .config import Config, Feature, SourceVersion
from .Feature import migrateTo3, sourceVersion
from .config.Printers import implicits, implicitsDetailed
from .collection import mutable
from .reporting import *
from .Message import Note
from .transform import Splicer
from .annotation import tailrec
from .NullOpsDecorator import stripNull
from scala.annotation.internal import sharable
from scala.annotation import nowarn, threadUnsafe
from scala.compiletime import uninitialized

object Implicits:
    """ Implicit resolution"""
    from .tpd import *

    open class RenamedImplicitRef(open val underlyingRef: TermRef, open val alias: TermName) extends ImplicitRef:
        """ An implicit definition `implicitRef` that is visible under a different name, `alias`.
            Gets generated if an implicit ref is imported via a renaming import.
        """
        open def implicitName(using Context): TermName = alias

    sealed trait RefAndLevel extends Showable:
        """ Both search candidates and successes are references with a specific nesting level."""
        def ref: TermRef
        def level: Int

    case class Candidate(implicitRef: ImplicitRef, kind: Candidate.Kind, level: Int) extends RefAndLevel, Showable:
        """ An eligible implicit candidate, consisting of an implicit reference and a nesting level"""
        def ref: TermRef = implicitRef.underlyingRef
        def isExtension = (kind & Candidate.Extension) != 0
        def isConversion = (kind & Candidate.Conversion) != 0
        def toText(printer: Printer): Text = printer.toText(self)

    object Candidate:
        type Kind = Int
        inline val `None` = 0
        inline val Value = 1
        inline val Conversion = 2
        inline val Extension = 4

    def hasExtMethod(tp: Type, expected: Type)(using Context) =
        """ If `expected` is a selection prototype, does `tp` have an extension
            method with the selecting name? False otherwise.
        """
        match expected:
        case SelectionProto(selName: TermName, _, _, _, _) as selProto:
            tp.memberBasedOnFlags(selName, required = ExtensionMethod).exists
        case _: False

    def strictEquality(using Context): Boolean =
        ctx.mode.`is`(Mode.StrictEquality) or Feature.enabled(nme.strictEquality)

    def relaxedNullChecks(using Context): Boolean = Feature.enabled(Feature.relaxedNullChecks)

    trait ImplicitRefs(initctx: Context):
        """ A common base class of contextual implicits and of-type implicits which
            represents a set of references to implicit definitions.
        """
        open val irefCtx =
            if (initctx `eq` NoContext): initctx else: initctx.retractMode(Mode.ImplicitsEnabled)

        #[protected]# witness val given_Context: Context = irefCtx

        open def level: Int = 0
        """ The nesting level of this context. Non-zero only in ContextualImplicits"""

        def refs: List[ImplicitRef]
        """ The implicit references"""

        open def companionRefs: TermRefSet = TermRefSet.empty
        """ If comes from an implicit scope of a type, the companion objects making
            up that implicit scope, otherwise the empty set.
        """

        private var mySingletonClass: ClassSymbol | Null := None

        private def widenSingleton(tp: Type)(using Context): Type =
            """ Widen type so that it is neither a singleton type nor a type that inherits from scala.Singleton."""
            sc = initialize(mySingletonClass, mySingletonClass := _, defn.SingletonClass)
            wtp = tp.widenSingleton
            if (wtp.derivesFrom(sc)): defn.AnyType else: wtp

        #[protected]# def isAccessible(ref: TermRef)(using Context): Boolean

        #[protected]# open def filterMatching(pt: Type)(using Context): List[Candidate] =
            """ Return those references in `refs` that are compatible with type `pt`."""
            record("filterMatching")

            considerExtension =
                match pt:
                case ViewProto(_, _: SelectionProto): True
                case _: False

            def candidateKind(ref: TermRef)(using Context): Candidate.Kind =  #[trace(i"candidateKind $ref $pt")]#
                def viewCandidateKind(tpw: Type, argType: Type, resType: Type): Candidate.Kind =
                    def methodCandidateKind(mt: MethodType, approx: Boolean) =
                        if (mt.isImplicitMethod): viewCandidateKind(normalize(mt, pt), argType, resType)
                        else if:
                            mt.paramInfos.lengthCompare(1) == 0 and:
                                var formal := widenSingleton(mt.paramInfos.head)
                                if (approx): formal := wildApprox(formal)
                                explore(argType `relaxed_<:<` formal.widenExpr)
                        : Candidate.Conversion
                        else: Candidate.`None`

                    match tpw:
                    case (mt: MethodType): methodCandidateKind(mt, approx = False)
                    case (poly: PolyType):
                        # We do not need to call ProtoTypes#constrained on `poly` because
                        # `candidateKind` is always called with mode TypevarsMissContext enabled.
                        match poly.resultType:
                        case (mt: MethodType): methodCandidateKind(mt, approx = True)
                        case rtp: viewCandidateKind(wildApprox(rtp), argType, resType)
                    case (tpw: TermRef):
                        #[ can't discard overloaded refs ]# Candidate.Conversion | (if considerExtension: Candidate.Extension else: Candidate.`None`)
                    case tpw:
                        # Only direct instances of Function1 and direct or indirect instances of <:< are eligible as views.
                        # However, Predef.$conforms is not eligible, because it is a no-op.
                        #
                        # In principle, it would be cleanest if only implicit methods qualified
                        # as implicit conversions. We could achieve that by having standard conversions like
                        # this in Predef:
                        #
                        #    implicit def convertIfConforms[A, B](x: A)(implicit ev: A <:< B): B = ev(a)
                        #    implicit def convertIfConverter[A, B](x: A)(implicit ev: Conversion[A, B]): B = ev(a)
                        #
                        # (Once `<:<` inherits from `Conversion` we only need the 2nd one.)
                        # But clauses like this currently slow down implicit search a lot, because
                        # they are eligible for all pairs of types, and therefore are tried too often.
                        # We emulate instead these conversions directly in the search.
                        # The reason for leaving out `Predef_conforms` is that we know it adds
                        # nothing since it only relates subtype with supertype.
                        #
                        # We keep the old behavior under -source 3.0-migration.
                        isFunctionInS2 =
                            migrateTo3 and tpw.derivesFrom(defn.Function1) and ref.symbol != defn.Predef_conforms

                        isImplicitConversion = tpw.isConversionInstance
                        # An implementation of <:< counts as a view
                        isConforms = tpw.derivesFrom(defn.SubTypeClass)

                        conversionKind =
                            if (isFunctionInS2 or isImplicitConversion or isConforms): Candidate.Conversion
                            else: Candidate.`None`

                        extensionKind =
                            if considerExtension and hasExtMethod(tpw, resType): Candidate.Extension else: Candidate.`None`

                        conversionKind | extensionKind

                def valueTypeCandidateKind(tpw: Type): Candidate.Kind =
                    match tpw.stripPoly:
                    case (tpw: MethodType): if (tpw.isImplicitMethod): Candidate.Value else: Candidate.`None`
                    case _: Candidate.Value

                def adjustSingletonArg(tp: Type): Type =
                    """ Widen singleton arguments of implicit conversions to their underlying type.
                        This is necessary so that they can be found eligible for the argument type.
                        Note that we always take the underlying type of a singleton type as the argument
                        type, so that we get a reasonable implicit cache hit ratio.
                    """
                    match tp.widenSingleton:
                    case (tp: PolyType):
                        res = adjustSingletonArg(tp.resType)
                        if res `eq` tp.resType: tp else: tp.derivedLambdaType(resType = res)
                    case (tp: MethodType): tp.derivedLambdaType(paramInfos = tp.paramInfos.mapConserve(widenSingleton))
                    case _:
                        match tp.baseType(defn.ConversionClass):
                        case AppliedType(tycon, (_ as `from`) :: rest) as app:
                            wideFrom = `from`.widenSingleton
                            if wideFrom `ne` `from`: app.derivedAppliedType(tycon, wideFrom :: rest) else: tp
                        case _: tp

                var ckind :=
                    if not isAccessible(ref): Candidate.`None`
                    else:
                        match pt:
                        case (pt: ViewProto): viewCandidateKind(ref.widen, pt.argType, pt.resType)
                        case (_: ValueTypeOrProto):
                            if (defn.isFunctionNType(pt)): Candidate.Value else: valueTypeCandidateKind(ref.widen)
                        case _: Candidate.Value

                if (ckind == Candidate.`None`): record("discarded eligible")
                else:
                    ptNorm = normalize(pt, pt)  # `pt` could be implicit function types, check i2749
                    refAdjusted = if (pt.isInstanceOf[ViewProto]): adjustSingletonArg(ref) else: ref
                    refNorm = normalize(refAdjusted, pt)
                    Stats.record("eligible check matches")
                    if (not NoViewsAllowed.isCompatible(refNorm, ptNorm)): ckind := Candidate.`None`
                ckind

            if refs.isEmpty and (not considerExtension or companionRefs.isEmpty): Nil
            else:
                candidates = new mutable.ListBuffer[Candidate]

                def tryCandidate(extensionOnly: Boolean)(ref: ImplicitRef) =
                    var ckind :=
                        exploreInFreshCtx: (ctx: FreshContext) ?=>
                            ctx.setMode(ctx.mode &~ Mode.SafeNulls | Mode.TypevarsMissContext)
                            candidateKind(ref.underlyingRef)

                    if extensionOnly: ckind &= Candidate.Extension
                    if ckind != Candidate.`None`: candidates += Candidate(ref, ckind, level)

                if considerExtension: companionRefs.foreach(tryCandidate(extensionOnly = True))
                if refs.nonEmpty: refs.foreach(tryCandidate(extensionOnly = False))
                candidates.toList

    open class OfTypeImplicits(tp: Type, override open val companionRefs: TermRefSet)(initctx: Context) extends ImplicitRefs(initctx):
        """ The implicit references coming from the implicit scope of a type.
            @param tp              the type determining the implicit scope
            @param companionRefs   the companion objects in the implicit scope.
        """
        implicits.println(i"implicit scope of type {tp} = {companionRefs.showAsList}%, %")

        @threadUnsafe open lazy val refs: List[ImplicitRef] =
            buf = new mutable.ListBuffer[TermRef]
            for companion in companionRefs: buf ++= companion.implicitMembers
            buf.toList

        @threadUnsafe open lazy val eligible: List[Candidate] =
            """ The candidates that are eligible for expected type `tp`"""
            trace(i"eligible({tp}), companions = {companionRefs.showAsList}%, %", implicitsDetailed, show = True):
                if (refs.nonEmpty and monitored): record(s"check eligible refs in tpe", refs.length)
                filterMatching(tp)

        override open def isAccessible(ref: TermRef)(using Context): Boolean = ref.symbol.exists

        override open def toString: String =
            i"OfTypeImplicits({tp}), companions = {companionRefs.showAsList}%, %; refs = {refs}%, %."

    open class ContextualImplicits(open val refs: List[ImplicitRef], open val outerImplicits: ContextualImplicits | Null, open val importInfo: ImportInfo | Null)(initctx: Context) extends ImplicitRefs(initctx):
        """ The implicit references coming from the context.
            @param refs      the implicit references made visible by the current context.
                             Note: The name of the reference might be different from the name of its symbol.
                             In the case of a renaming import a => b, the name of the reference is the renamed
                             name, b, whereas the name of the symbol is the original name, a.
            @param outerCtx  the next outer context that makes visible further implicits
        """
        private val eligibleCache = EqHashMap[Type, List[Candidate]]()

        override open val level: Int =
            """ The level increases if current context has a different owner or scope than
                the context of the next-outer ImplicitRefs. This is however disabled under
                Scala2 mode, since we do not want to change the implicit disambiguation then.
            """
            def isLazyImplicit = refs.head.implicitName.`is`(LazyImplicitName)
            match outerImplicits:
            case None: 1
            case oi if migrateTo3(using irefCtx) or (irefCtx.owner `eq` oi.irefCtx.owner) and ((importInfo `ne` None) or (irefCtx.scope `eq` oi.irefCtx.scope) and not isLazyImplicit):
                oi.level
            case oi: oi.level + 1
        end level

        private def isOutermost =
            """ Is this the outermost implicits? This is the case if it either the implicits
                of NoContext, or the last one before it.
            """
            finalImplicits = NoContext.implicits
            (self `eq` finalImplicits) or (outerImplicits `eq` finalImplicits)

        open def bindingPrec: BindingPrec =
            if importInfo != None: if importInfo.isWildcardImport: WildImport else: NamedImport else: Definition

        private def combineEligibles(ownEligible: List[Candidate], outerEligible: List[Candidate]): List[Candidate] =
            if ownEligible.isEmpty: outerEligible
            else if outerEligible.isEmpty: ownEligible
            else:
                ownNames = mutable.Set(*ownEligible.map(_.ref.implicitName))
                outer = outerImplicits.nn
                if not migrateTo3(using irefCtx) and level == outer.level and outer.bindingPrec.beats(bindingPrec):
                    keptOuters =
                        outerEligible.filterConserve: cand =>
                            if ownNames.contains(cand.ref.implicitName):
                                keepOuter = cand.level == level
                                if keepOuter: ownNames -= cand.ref.implicitName
                                keepOuter
                            else: True

                    keptOwn = ownEligible.filterConserve(cand => ownNames.contains(cand.ref.implicitName))
                    keptOwn ::: keptOuters
                else:
                    ownEligible ::: outerEligible.filterConserve(cand => not ownNames.contains(cand.ref.implicitName))

        open def uncachedEligible(tp: Type)(using Context): List[Candidate] =
            Stats.record("uncached eligible")
            if monitored: record(s"check uncached eligible refs in irefCtx", refs.length)
            ownEligible = filterMatching(tp)
            if isOutermost: ownEligible
            else: combineEligibles(ownEligible, outerImplicits.nn.uncachedEligible(tp))

        open def eligible(tp: Type): List[Candidate] =
            """ The implicit references that are eligible for type `tp`."""
            if (tp.hash == NotCached):
                Stats.record(i"compute eligible not cached {tp.getClass}")
                Stats.record("compute eligible not cached")
                computeEligible(tp)
            else:
                eligibles = eligibleCache.lookup(tp)
                if (eligibles != None):
                    Stats.record("cached eligible")
                    eligibles
                else if (irefCtx `eq` NoContext): Nil
                else:
                    Stats.record(i"compute eligible cached")
                    result = computeEligible(tp)
                    eligibleCache(tp) := result
                    result

        private def computeEligible(tp: Type): List[Candidate] =
            #[>|>]# trace(i"computeEligible {tp} in {refs}%, %", implicitsDetailed) #[<|<]#:
                if (monitored): record(s"check eligible refs in irefCtx", refs.length)
                ownEligible = filterMatching(tp)
                if isOutermost: ownEligible else: combineEligibles(ownEligible, outerImplicits.nn.eligible(tp))

        override open def isAccessible(ref: TermRef)(using Context): Boolean =
            ref.symbol.isAccessibleFrom(ref.prefix)

        override open def toString: String =
            own = i"(implicits: {refs}%, %)"
            if (isOutermost): own else: own + "\n " + outerImplicits

        open def exclude(root: Symbol): ContextualImplicits =
            """ This context, or a copy, ensuring root import from symbol `root`
                is not present in outer implicits.
            """
            if (self == NoContext.implicits): self
            else:
                outerExcluded = outerImplicits.nn.exclude(root)
                if (irefCtx.importInfo.nn.site.termSymbol == root): outerExcluded
                else if (outerExcluded `eq` outerImplicits): self
                else: new ContextualImplicits(refs, outerExcluded, importInfo)(irefCtx)

    enum SearchMode:
        """ Search mode to use for possibly avoiding looping givens"""
        case Old, #[ up to 3.3, old mode w/o protection ]# CompareWarn, #[ from 3.4, old mode, warn if new mode would change result ]# CompareErr, #[ from 3.5, old mode, error if new mode would change result ]# New  # from future, new mode where looping givens are avoided

    sealed trait SearchResult extends Showable:
        """ The result of an implicit search"""
        def tree: Tree
        def toText(printer: Printer): Text = printer.toText(self)

        def found: List[TermRef]
        """ The references that were found, there can be two of them in the case
            of an AmbiguousImplicits failure
        """

        def recoverWith(other: SearchFailure => SearchResult): SearchResult =
            match self:
            case (_: SearchSuccess): self
            case (fail: SearchFailure): other(fail)

        def isSuccess: Boolean = isInstanceOf[SearchSuccess]

    case class SearchSuccess(tree: Tree, ref: TermRef, level: Int, isExtension: Boolean = False)(val tstate: TyperState, val gstate: GadtConstraint) extends SearchResult, RefAndLevel, Showable:
        """ A successful search
            @param tree        The typed tree that needs to be inserted
            @param ref         The implicit reference that succeeded
            @param level       The level where the reference was found
            @param isExtension Whether the result is an extension method application
            @param tstate The typer state to be committed if this alternative is chosen
        """
        def found = ref :: Nil

    case class SearchFailure(tree: Tree) extends SearchResult:
        """ A failed search"""
        require(tree.tpe.isInstanceOf[SearchFailureType], s"unexpected type for {tree}")
        def isAmbiguous: Boolean = tree.tpe.isInstanceOf[AmbiguousImplicits | TooUnspecific]
        def reason: SearchFailureType = tree.tpe.asInstanceOf[SearchFailureType]

        def found =
            match tree.tpe:
            case (tpe: AmbiguousImplicits): tpe.alt1.ref :: tpe.alt2.ref :: Nil
            case _: Nil

    object SearchFailure:
        def apply(tpe: SearchFailureType, span: Span)(using Context): SearchFailure =
            id =
                match tpe:
                case (tpe: (AmbiguousImplicits | TooUnspecific)):
                    untpd.SearchFailureIdent(nme.AMBIGUOUS, s"/* ambiguous: {tpe.explanation} */")
                case _: untpd.SearchFailureIdent(nme.MISSING, "/* missing */")

            SearchFailure(id.withTypeUnchecked(tpe).withSpan(span))

    trait SearchFailureType extends ErrorType:
        def expectedType: Type
        def argument: Tree

        open def clarify(tp: Type)(using Context): Type = tp
        """ A "massaging" function for displayed types to give better info in error diagnostics"""

        #[protected]# def qualify(using Context): String =
            match expectedType:
            case SelectionProto(name, mproto, _, _, _) if not argument.isEmpty:
                i"provide an extension method `{name}` on {argument.tpe}"
            case NoType:
                if (argument.isEmpty): i"match expected type" else: i"convert from {argument.tpe} to expected type"
            case _:
                if (argument.isEmpty): i"match type {clarify(expectedType)}"
                else: i"convert from {argument.tpe} to {clarify(expectedType)}"

        open def notes(using Context): List[Note] = Nil

    open class NoMatchingImplicits(open val expectedType: Type, open val argument: Tree, constraint: Constraint = OrderingConstraint.empty) extends SearchFailureType:
        override open def clarify(tp: Type)(using Context): Type =
            """ Replace all type parameters in constraint by their bounds, to make it clearer
                what was expected
            """
            ctx1 = ctx.fresh.setExploreTyperState()
            ctx1.typerState.constraint := constraint
            inContext(ctx1):
                map =
                    new TypeMap:
                        def apply(t: Type): Type =
                            match t:
                            case (t: TypeParamRef):
                                match constraint.entry(t):
                                case NoType | (_: TypeBounds): t
                                case t1: t1
                            case (t: TypeVar): t.instanceOpt.orElse(apply(t.origin))
                            case _: mapOver(t)

                        override def mapArgs(args: List[Type], tparams: List[ParamInfo]) =
                            args.mapConserve:
                                case (t: TypeParamRef):
                                    match constraint.entry(t):
                                    case (bounds: TypeBounds): TypeComparer.fullBounds(t)
                                    case _: self(t)
                                case t: self(t)
                end map

                map(tp)

        open def msg(using Context): Message = em"no implicit values were found that {qualify}"
        override open def toString = s"NoMatchingImplicits({expectedType}, {argument})"

    @sharable object NoMatchingImplicits extends NoMatchingImplicits(NoType, EmptyTree, OrderingConstraint.empty)

    @sharable val NoMatchingImplicitsFailure: SearchFailure =
        SearchFailure(NoMatchingImplicits, NoSpan)(using NoContext)

    @sharable object ImplicitSearchTooLarge extends NoMatchingImplicits(NoType, EmptyTree, OrderingConstraint.empty)

    @sharable val ImplicitSearchTooLargeFailure: SearchFailure =
        SearchFailure(ImplicitSearchTooLarge, NoSpan)(using NoContext)

    case class TooUnspecific(target: Type) extends NoMatchingImplicits(NoType, EmptyTree, OrderingConstraint.empty):
        """ A failure value indicating that an implicit search for a conversion was not tried"""
        override def notes(using Context) =
            if ctx.compilationUnit.isMagic: Nil
            else:
                Note(i"\n            |Note that implicit conversions were not tried because the result of an implicit conversion\n            |must be more specific than {target}") :: Nil

        override def msg(using Context) =
            super.msg.append(i"\nThe expected type {target} is not specific enough, so no search was attempted")

        override def toString = s"TooUnspecific"
    end TooUnspecific

    open class AmbiguousImplicits(open val alt1: SearchSuccess, open val alt2: SearchSuccess, open val expectedType: Type, open val argument: Tree, open val nested: Boolean = False) extends SearchFailureType:
        """ An ambiguous implicits failure"""
        private[Implicits] var priorityChangeWarnings: List[GivenSearchPriorityWarning] := Nil

        open def priorityChangeWarningNote(using Context): String =
            priorityChangeWarnings.map(_.ambiguousNote).mkString

        open def msg(using Context): Message =
            var str1 := err.refStr(alt1.ref)
            var str2 := err.refStr(alt2.ref)
            if str1 == str2:
                str1 := alt1.ref.showRef
                str2 := alt2.ref.showRef
            em"both {str1} and {str2} {qualify}".withoutDisambiguation()

        override open def notes(using Context) =
            if not argument.isEmpty and argument.tpe.widen.isRef(defn.NothingClass): Nil
            else:
                what = if (expectedType.isInstanceOf[SelectionProto]): "extension methods" else: "conversions"
                Note(i"\n             |Note that implicit {what} cannot be applied because they are ambiguous;\n             |{explanation}") :: Nil

        open def asNested =
            if nested: self else: AmbiguousImplicits(alt1, alt2, expectedType, argument, nested = True)
    end AmbiguousImplicits

    open class MismatchedImplicit(ref: TermRef, open val expectedType: Type, open val argument: Tree) extends SearchFailureType:
        open def msg(using Context): Message = em"{err.refStr(ref)} does not {qualify}"

    open class DivergingImplicit(ref: TermRef, open val expectedType: Type, open val argument: Tree) extends SearchFailureType:
        open def msg(using Context): Message =
            em"{err.refStr(ref)} produces a diverging implicit search when trying to {qualify}"

    open class FailedExtension(extApp: Tree, open val expectedType: Type, open val whyFailed: Message) extends SearchFailureType:
        """ A search failure type for attempted ill-typed extension method calls"""
        open def argument = EmptyTree
        open def msg(using Context) = em"{extApp} does not {qualify}"

    open class NestedFailure(_msg: Message, open val expectedType: Type) extends SearchFailureType:
        """ A search failure type for aborted searches of extension methods, typically
            because of a cyclic reference or similar.
        """
        open def argument = EmptyTree
        override open def msg(using Context) = _msg

    open class SynthesisFailure(reasons: List[String], open val expectedType: Type) extends SearchFailureType:
        """ A search failure type for failed synthesis of terms for special types"""
        open def argument = EmptyTree

        private def formatReasons =
            if reasons.length > 1: reasons.mkString("\n\t* ", "\n\t* ", "") else: reasons.mkString(" ", "", "")

        open def msg(using Context) =
            em"Failed to synthesize an instance of type {clarify(expectedType)}:{formatReasons}"

    open class MacroErrorsFailure(errors: List[Diagnostic.Error], open val expectedType: Type, open val argument: Tree) extends SearchFailureType:
        open def msg(using Context): Message = em"{errors.map(_.msg).mkString("\n")}"
end Implicits

from .Implicits import *

trait ImplicitRunInfo:
    """ Info relating to implicits that is kept for one run"""
    val self: Run
    private val _self_ : {self} = self
    private val implicitScopeCache = util.EqHashMap[Type, OfTypeImplicits]()

    private def isExcluded(sym: Symbol) =
        if migrateTo3: False else: sym.`is`(Package) or sym.isPackageObject

    private def isAnchor(sym: Symbol) =
        """ Is `sym` an anchor type for which givens may exist? Anchor types are classes,
            opaque type aliases, match aliases and abstract types, but not type parameters
            or package objects.
        """
        sym.isClass and not isExcluded(sym) or sym.isOpaqueAlias or sym.`is`(Deferred, butNot = Param)
        or sym.info.isMatchAlias

    private def computeIScope(rootTp: Type)(using Context): OfTypeImplicits =
        object collectParts extends TypeTraverser:
            private var parts: mutable.LinkedHashSet[Type] := uninitialized
            private val partSeen = mutable.Set.empty[Type]

            def traverse(t: Type) =
                ctx.handleRecursive("collectParts of", t):
                    if partSeen.contains(t): ()
                    else if implicitScopeCache.contains(t): parts += t
                    else:
                        partSeen += t
                        match t.dealias:
                        case (t: TypeRef):
                            if isAnchor(t.symbol):
                                parts += t
                                traverse(t.prefix)
                            else: traverse(t.underlying)
                        case (t: TermRef):
                            if not isExcluded(t.symbol):
                                traverse(t.info)
                                traverse(t.prefix)
                        case (t: ThisType) if t.cls.`is`(Module) and t.cls.isStaticOwner:
                            traverse(t.cls.sourceModule.termRef)
                        case (t: ThisType): traverse(t.tref)
                        case (t: ConstantType): traverse(t.underlying)
                        case (t: TypeParamRef):
                            assert(
                                not ctx.typerState.constraint.contains(t),
                                i"`wildApprox` failed to remove uninstantiated {t}"
                            )
                            traverse(t.underlying)
                        case (t: TermParamRef): traverse(t.underlying)
                        case (t: TypeLambda):
                            for p in t.paramRefs: partSeen += p
                            traverseChildren(t)
                        case t: traverseChildren(t)

            def apply(tp: Type): collection.Set[Type] =
                parts := mutable.LinkedHashSet.empty
                partSeen.clear()
                traverse(tp)
                parts
        end collectParts

        seen = mutable.Set.empty[Type]
        incomplete = mutable.Set.empty[Type]

        def collectCompanions(tp: Type, parts: collection.Set[Type]): TermRefSet =
            companions = new TermRefSet

            def iscopeRefs(t: Type): TermRefSet =
                match implicitScopeCache.lookup(t):
                case (imps: OfTypeImplicits): imps.companionRefs
                case None:
                    if seen.contains(t):
                        incomplete += tp  # all references for `t` will be accounted for in `seen` so we return `EmptySet`.
                        TermRefSet.empty  # on the other hand, the refs of `tp` are now inaccurate, so `tp` is marked incomplete.
                    else:
                        seen += t
                        val `is` = recur(t)
                        if not implicitScopeCache.contains(t): incomplete += tp
                        `is`.companionRefs
            end iscopeRefs

            def addCompanion(pre: Type, companion: Symbol) =
                if companion.exists and not companion.isAbsent() and companion.isAccessibleFrom(pre):
                    companions += TermRef(pre, companion)

            def addCompanions(t: Type) =
                match implicitScopeCache.lookup(t):
                case (iscope: OfTypeImplicits): companions ++= iscope.companionRefs
                case None:
                    match t:
                    case (t: TypeRef):
                        sym = t.symbol
                        pre = t.prefix
                        addPath(pre)
                        addCompanion(
                            pre,
                            if sym.isClass: sym.companionModule else: pre.member(sym.name.toTermName).suchThat(companion => companion.`is`(Module) and companion.owner == sym.owner).symbol
                        )
                        # The companion of `js.|` defines an implicit conversions from
                        # `A | Unit` to `js.UndefOrOps[A]`. To keep this conversion in scope
                        # in Scala 3, where we re-interpret `js.|` as a real union, we inject
                        # it in the scope of `Unit`.
                        if t.isRef(defn.UnitClass) and ctx.settings.scalajs.value:
                            companions += JSDefinitions.jsdefn.UnionOpsModuleRef
                        if sym.isClass: for p in t.parents: companions ++= iscopeRefs(p)
                        else: companions ++= iscopeRefs(t.underlying)
            end addCompanions

            def addPath(pre: Type): Unit =
                match pre.dealias:
                case (pre: ThisType) if pre.cls.`is`(Module) and pre.cls.isStaticOwner:
                    addPath(pre.cls.sourceModule.termRef)
                case (pre: TermRef) if not isExcluded(pre.symbol):
                    match pre.info:
                    case (info: SingletonType): addPath(info)
                    case (info: TypeRef) if info.symbol.`is`(Module):
                        addCompanion(info.prefix, info.symbol.sourceModule)
                        addPath(info.prefix)
                    case _:
                        companions += pre
                        addPath(pre.prefix)
                case _: ()

            parts.foreach(addCompanions)
            companions
        end collectCompanions

        def recur(tp: Type): OfTypeImplicits =
            parts = collectParts(tp)
            companions = collectCompanions(tp, parts)
            result = OfTypeImplicits(tp, companions)(runContext)
            if Config.cacheImplicitScopes and tp.hash != NotCached and (tp `eq` rootTp) or not incomplete.contains(tp):  # first type traversed is always cached  # other types are cached if they are not incomplete
                implicitScopeCache(tp) := result
            result

        record(i"computeIScope")
        recur(rootTp)
    end computeIScope

    open def implicitScope(tp: Type)(using Context): OfTypeImplicits =
        """ The implicit scope of a type `tp`, which is specified by the following definitions.

            A reference is an _anchor_ if it refers to an object, a class, a trait, an
            abstract type, an opaque type alias, or a match type alias. References to
            packages and package objects are anchors only under -source:3.0-migration.

            The _anchors_ of a type `T` is a set of references defined as follows:

             - If `T` is a reference to an anchor, `T` itself plus, if `T` is of the form
               `P#A`, the anchors of `P`.
             - If `T` is an alias of `U`, the anchors of `U`.
             - If `T` is a reference to a type parameter, the union of the anchors of both of its bounds.
             - If `T` is a singleton reference, the anchors of its underlying type, plus,
               if `T` is of the form `(P#x).type`, the anchors of `P`.
             - If `T` is the this-type of a static object, the anchors of a term reference to that object.
             - If `T` is some other this-type `P.this.type`, the anchors of `P`.
             - If `T` is match type or an applied match alias, the anchors of the normalization of `T`.
             - If `T` is some other type, the union of the anchors of each constituent type of `T`.

            The _implicit scope_ of a type `tp` is the smallest set S of term references (i.e. TermRefs)
            such that

             - If `T` is a reference to a class, S includes a reference to the companion object
               of the class, if it exists, as well as the implicit scopes of all of `T`'s parent classes.
             - If `T` is a reference to an object, S includes `T` itself as well as
               the implicit scopes of all of `T`'s parent classes.
             - If `T` is a reference to an opaque type alias named `A`, S includes
               a reference to an object `A` defined in the same scope as the type, if it exists,
               as well as the implicit scope of `T`'s underlying type or bounds.
             - If `T` is a reference to an an abstract type or unreducible match type alias named `A`,
               S includes a reference to an object `A` defined in the same scope as the type,
               if it exists, as well as the implicit scopes of `T`'s lower and upper bound,
               if present.
             - If `T` is a reference to an anchor of the form `p.A` then S also includes
               all term references on the path `p`.
             - If `T` is some other type, S includes the implicit scopes of all anchors of `T`.
        """
        match implicitScopeCache.lookup(tp):
        case (imps: OfTypeImplicits):
            record("implicitScope cache hit")
            imps
        case None:
            record(i"implicitScope")

            liftToAnchors =
                new TypeMap:
                    override def stopAt = StopAt.Static
                    private val seen = mutable.Set.empty[Type]

                    override def derivedTypeBounds(tp: TypeBounds, lo: Type, hi: Type): Type =
                        if lo.exists and hi.exists: super.derivedTypeBounds(tp, lo, hi) else: NoType
                    # Survive inaccessible types, for instance in i21543.scala.

                    def applyToUnderlying(t: TypeProxy) =
                        if seen.contains(t): WildcardType
                        else:
                            seen += t
                            match t.underlying:
                            case TypeBounds(lo, hi):
                                if lo.isBottomTypeAfterErasure: apply(hi) else: AndType.make(apply(lo), apply(hi))
                            case u: apply(u)

                    def apply(t: Type) =
                        match t.dealias.normalized:
                        case (t: TypeRef): if t.symbol.isClass or isAnchor(t.symbol): t else: applyToUnderlying(t)
                        case (t: TypeVar): apply(t.underlying)
                        case (t: ParamRef): applyToUnderlying(t)
                        case (t: ConstantType): apply(t.underlying)
                        case AppliedType(tycon, args) as t if not tycon.typeSymbol.isClass:
                            # To prevent arguments to be reduced away when re-applying the tycon bounds,
                            # we collect all parts as elements of a tuple. See i21951.scala for a test case.
                            apply(defn.tupleType(tycon :: args))
                        case t: mapOver(t)
            end liftToAnchors

            liftedTp = liftToAnchors(tp)
            if liftedTp `eq` tp:
                record(i"implicitScope unlifted")
                computeIScope(tp)
            else:
                record("implicitScope lifted")
                liftedIScope = implicitScopeCache.getOrElse(liftedTp, computeIScope(liftedTp))
                result = OfTypeImplicits(tp, liftedIScope.companionRefs)(runContext)
                implicitScopeCache(tp) := result
                result
    end implicitScope

    #[protected]# open def reset(): Unit = implicitScopeCache.clear()
end ImplicitRunInfo

trait Implicits:
    """ The implicit resolution part of type checking"""
    val self: Typer
    private val _self_ : {self} = self
    from .tpd import *

    # TODO: investigate why we can't TyperState#test here
    override open def viewExists(`from`: Type, to: Type)(using Context): Boolean =
        not `from`.isError and not to.isError and not ctx.isAfterTyper and ctx.mode.`is`(Mode.ImplicitsEnabled) and `from`.isValueType
        and (`from`.isValueSubType(to) or inferView(dummyTreeOfType(`from`).withSpan(ctx.tree.span), to)(using ctx.fresh.addMode(Mode.ImplicitExploration).setExploreTyperState()).isSuccess or `from`.widen.isNamedTupleType and to.derivesFrom(defn.TupleClass) and `from`.widen.stripNamedTuple <:< to)

    @nowarn("msg=Catching AssertionError can lead to unexpected behavior") open def inferView(`from`: Tree, to: Type)(using Context): SearchResult =  # we immediately rethrow
        """ Find an implicit conversion to apply to given tree `from` so that the
            result is compatible with type `to`.
        """
        record("inferView")
        if not ctx.mode.`is`(Mode.ImplicitsEnabled) or `from`.isInstanceOf[Super]:
            NoMatchingImplicitsFailure
        else:
            def adjust(to: Type) =
                match to.stripTypeVar.widenExpr:
                case SelectionProto(name, memberProto, compat, True, nameSpan):
                    SelectionProto(name, memberProto, compat, privateOK = False, nameSpan)
                case tp: tp

            def isOldStyleFunctionConversion(tpe: Type): Boolean =
                match tpe:
                case PolyType(_, resType): isOldStyleFunctionConversion(resType)
                case _:
                    tpe.derivesFrom(defn.FunctionSymbol(1)) and not tpe.isConversionInstance
                    and not tpe.derivesFrom(defn.SubTypeClass)

            try:
                inferred = inferImplicit(adjust(to), `from`, `from`.span)
                match inferred:
                case SearchSuccess(_, ref, _, False) if isOldStyleFunctionConversion(ref.underlying):
                    report.migrationWarning(
                        em"The conversion {ref} will not be applied implicitly here in Scala 3 because only implicit methods and instances of Conversion class will continue to work as implicit views.",
                        `from`
                    )
                case _: ()
                inferred
            except AssertionError as ex:
                implicits.println(s"view {`from`} ==> {to}")
                implicits.println(ctx.typerState.constraint.show)
                implicits.println(TypeComparer.explained(_.isSubType(`from`.tpe, to)))
                raise ex

    private var synthesizer: Synthesizer | Null := None

    open def inferImplicitArg(formal: Type, span: Span, ignored: Set[Symbol] = Set.empty)(using Context): Tree =
        """ Find an implicit argument for parameter `formal`.
            Return a failure as a SearchFailureType in the type of the returned tree.
        """
        match inferImplicit(formal, EmptyTree, span, ignored):
        case SearchSuccess(arg, _, _, _): arg
        case SearchFailure(failed) as fail:
            if fail.isAmbiguous: failed
            else:
                synth = initialize(synthesizer, synthesizer := _, Synthesizer(self))
                val (tree, errors) = synth.tryAll(formal, span)
                if errors.nonEmpty: SearchFailure(new SynthesisFailure(errors, formal), span).tree
                else: tree.orElse(failed)

    open def implicitArgTree(formal: Type, span: Span, where: => String = "")(using Context): Tree =
        """ Search an implicit argument and report error if not found"""
        arg = inferImplicitArg(formal, span)
        if (arg.tpe.isInstanceOf[SearchFailureType]):
            report.error(missingArgMsg(arg, formal, where), ctx.source.atSpan(span))
        arg

    open def missingArgMsg(arg: Tree, pt: Type, where: String, paramSymWithMethodCallTree: Option[(Symbol, Tree)] = `None`)(using Context): Message =
        """ @param arg                          Tree representing a failed result of implicit search
            @param pt                           Type for which an implicit value was searched
            @param where                        Description of where the search was performed. Might be empty
            @param paramSymWithMethodCallTree   Symbol of the parameter for which the implicit was searched and tree of the method call that triggered the implicit search
        """
        def findHiddenImplicitsCtx(c: Context): Context =
            if c == NoContext: c
            else: c.freshOver(findHiddenImplicitsCtx(c.outer)).addMode(Mode.FindHiddenImplicits)

        def ignoredInstanceNormalImport =
            match arg.tpe:
            case (fail: SearchFailureType):
                if (fail.expectedType `eq` pt) or isFullyDefined(fail.expectedType, ForceDegree.none):
                    match inferImplicit(fail.expectedType, fail.argument, arg.span)(using findHiddenImplicitsCtx(ctx)):
                    case (s: SearchSuccess): Some(s)
                    case (f: SearchFailure):
                        match f.reason:
                        case (ambi: AmbiguousImplicits): Some(ambi.alt1)
                        case r: `None`
                else:
                    # It's unsafe to search for parts of the expected type if they are not fully defined,
                    # since these come with nested contexts that are lost at this point. See #7249 for an
                    # example where searching for a nested type causes an infinite loop.
                    `None`

        def allImplicits(currImplicits: ContextualImplicits): List[ImplicitRef] =
            if currImplicits.outerImplicits == None: currImplicits.refs
            else: currImplicits.refs ::: allImplicits(currImplicits.outerImplicits)

        def isImplicitDefConversion(typ: Type): Boolean =
            """ Whether the given type is for an implicit def that's a Scala 2 implicit conversion"""
            match typ:
            case PolyType(_, resType): isImplicitDefConversion(resType)
            case (mt: MethodType): not mt.isImplicitMethod and not mt.isContextualMethod
            case _: False

        def ignoredConvertibleImplicits =
            match arg.tpe:
            case (fail: SearchFailureType):
                if (fail.expectedType `eq` pt) or isFullyDefined(fail.expectedType, ForceDegree.none):
                    # Get every implicit in scope and try to convert each
                    allImplicits(ctx.implicits).view.map(_.underlyingRef).distinctBy(_.denot).filter: imp =>
                        not isImplicitDefConversion(imp.underlying) and imp.symbol != defn.Predef_conforms
                        and viewExists(imp.underlying.resultType, fail.expectedType)
                else: Nil

        MissingImplicitArgument(
            arg,
            pt,
            where,
            paramSymWithMethodCallTree,
            ignoredInstanceNormalImport,
            ignoredConvertibleImplicits
        )

    open def implicitParamString(paramName: TermName, methodStr: String, tree: Tree)(using Context): String =
        """ A string indicating the formal parameter corresponding to a  missing argument"""
        match tree:
        case Select(qual, nme.apply) if defn.isFunctionNType(qual.tpe.widen):
            qt = qual.tpe.widen
            qt1 = qt.dealiasKeepAnnots
            def addendum = if (qt1 `eq` qt): "" else: (i"\nWhere {qt} is an alias of: {qt1}")
            i"parameter of {qual.tpe.widen}{addendum}"
        case _:
            i"{if paramName.`is`(ContextBoundParamName): "a context parameter" else: s"parameter {paramName}"} of {methodStr}"

    open def assumedCanEqual(ltp: Type, rtp: Type, leftTree: Tree = EmptyTree, rightTree: Tree = EmptyTree)(using Context): Boolean =
        """ A CanEqual[T, U] instance is assumed
             - if one of T, U is an error type, or
             - if one of T, U is a subtype of the lifted version of the other,
               unless strict equality is set.
             - if the strictEqualityPatternMatching (SIP-67) conditions apply
             - if one of the sides is Null and the other is a supertype of Null
        """
        # Map all non-opaque abstract types to their upper bound.
        # This is done to check whether such types might plausibly be comparable to each other.
        lift =
            new TypeMap:
                def apply(t: Type): Type =
                    match t:
                    case FlexibleType(hi) as t:
                        # Keep the flexible wrapper (it admits null), but lift the underlying
                        # type to its upper bound like any other abstract type. Mapping the
                        # flexible type with `mapOver` instead would lift its tycon to the
                        # tycon's upper bound and collapse the flexible type entirely, losing
                        # the nullability information.
                        t.derivedFlexibleType(apply(hi))
                    case (t: TypeRef):
                        match t.info:
                        case TypeBounds(lo, hi) if lo.ne(hi) and not t.symbol.`is`(Opaque): apply(hi)
                        case _: t
                    case (t: SingletonType): apply(t.widen)
                    case (t: RefinedType): apply(t.parent)
                    case (t: LazyRef): t
                    case _: if (variance > 0): mapOver(t) else: t

        ltp.isError or rtp.isError or locally:
            if strictEquality:
                def isNull(t: Tree) =
                    match t:
                    case Literal(Constants.Constant(None)): True
                    case _: False

                (leftTree.symbol.isAllOf(Flags.EnumValue) or leftTree.symbol.`is`(Flags.Module)) and ltp <:< rtp or relaxedNullChecks and isNull(leftTree) and ltp <:< rtp
                or relaxedNullChecks and isNull(rightTree) and rtp <:< ltp
            else: ltp <:< lift(rtp) or rtp <:< lift(ltp)

    open def checkCanEqual(left: Tree, right: Tree, span: Span)(using Context): Unit =
        """ Check that equality tests between types `ltp` and `left.tpe` make sense.
           `left` is required to check for the condition for language.strictEqualityPatternMatching (SIP-67)
        """
        ltp = left.tpe.widen
        rtp = right.tpe.widen
        if not ctx.isAfterTyper and not assumedCanEqual(ltp, rtp, left, right):
            res = implicitArgTree(defn.CanEqualClass.typeRef.appliedTo(ltp, rtp), span)
            implicits.println(i"CanEqual witness found for {ltp} / {rtp}: {res}: {res.tpe}")

    open def inferImplicit(pt: Type, argument: Tree, span: Span, ignored: Set[Symbol] = Set.empty)(using Context): SearchResult =
        """ Find an implicit parameter or conversion.
            @param pt              The expected type of the parameter or conversion.
            @param argument        If an implicit conversion is searched, the argument to which
                                   it should be applied, EmptyTree otherwise.
            @param span            The position where errors should be reported.
        """
        ctx.profiler.onImplicitSearch(pt):
            trace(s"search implicit {pt.show}, arg = {argument.show}: {argument.tpe.show}", implicits, show = True):
                record("inferImplicit")
                assert(
                    ctx.phase.allowsImplicitSearch,
                    if (argument.isEmpty): i"missing implicit parameter of type {pt} after typer at phase {ctx.phase}" else: i"type error: {argument.tpe} does not conform to {pt}{err.whyNoMatchStr(argument.tpe, pt)}"
                )

                usableForInference =
                    pt.exists and not pt.unusableForInference
                    and (argument.isEmpty or not argument.tpe.unusableForInference)

                result0 =
                    if usableForInference:
                        # If we are searching implicits when resolving an import symbol, start the search
                        # in the first enclosing context that does not have the same scope and owner as the current
                        # context. Without that precaution, an eligible implicit in the current scope
                        # would cause a cyclic reference error (if the import is named) or cause a
                        # spurious import skip (if the import is a wildcard import). See i12802 for a test case.
                        var searchCtx := ctx
                        if ctx.owner.isImport:
                            while:
                                searchCtx := searchCtx.outer
                                (searchCtx.scope `eq` ctx.scope) and (searchCtx.owner `eq` ctx.owner.owner)
                            : ()

                        def searchStr =
                            if argument.isEmpty: i"argument of type {pt}" else: i"conversion from {argument.tpe} to {pt}"

                        CyclicReference.trace(i"searching for an implicit {searchStr}"):
                            try: ImplicitSearch(pt, argument, span, ignored)(using searchCtx).bestImplicit
                            except CyclicReference as ce:
                                ce.inImplicitSearch := True
                                raise ce
                    else: NoMatchingImplicitsFailure

                result =
                    match result0:
                    case (result: SearchSuccess):
                        if result.tstate `ne` ctx.typerState: result.tstate.commit()
                        if result.gstate `ne` ctx.gadt: ctx.gadtState.restore(result.gstate)
                        implicits.println(i"success: {result}")
                        implicits.println:
                            i"committing {result.tstate.constraint} yielding {ctx.typerState.constraint} in {ctx.typerState}"
                        result
                    case (result: SearchFailure) if result.isAmbiguous:
                        deepPt = pt.deepenProto
                        if (deepPt `ne` pt): inferImplicit(deepPt, argument, span, ignored)
                        else if (migrateTo3 and not ctx.mode.`is`(Mode.OldImplicitResolution)):
                            match withMode(Mode.OldImplicitResolution)(inferImplicit(pt, argument, span, ignored)):
                            case (altResult: SearchSuccess):
                                report.migrationWarning(
                                    result.reason.msg.prepend(s"According to new implicit resolution rules, this will be ambiguous:\n"),
                                    ctx.source.atSpan(span)
                                )
                                altResult
                            case _: result
                        else: result
                    case NoMatchingImplicitsFailure if usableForInference:
                        SearchFailure(new NoMatchingImplicits(pt, argument, ctx.typerState.constraint), span)
                    case _: result0

                # If we are at the outermost implicit search then emit the implicit dictionary, if any.
                ctx.searchHistory.emitDictionary(span, result)

    open def typedImplicit(cand: Candidate, pt: Type, argument: Tree, span: Span)(using Context): SearchResult =
        """ Try to typecheck an implicit reference"""
        trace(i"typed implicit {cand.ref}, pt = {pt}, implicitsEnabled == {ctx.mode `is` ImplicitsEnabled}", implicits, show = True):
            if ctx.run.nn.isCancelled: NoMatchingImplicitsFailure
            else:
                record("typedImplicit")
                ref = cand.ref
                val generated: Tree = tpd.ref(ref).withSpan(span.startPos)
                locked = ctx.typerState.ownedVars
                # Whether the result is an extension method application. A candidate that can be
                # both an extension method container and a conversion is a conversion if only that
                # alternative typechecks.
                var isExtension := cand.isExtension

                adapted =
                    if argument.isEmpty:
                        if defn.isContextFunctionType(pt):
                            # need to go through typed, to build the context closure
                            typed(untpd.TypedSplice(generated), pt, locked)
                        else:
                            # otherwise we can skip typing and go directly to adapt
                            adapt(generated, pt.widenExpr, locked)
                    else:
                        def untpdGenerated = untpd.TypedSplice(generated)

                        def producesConversion(info: Type): Boolean =
                            match info:
                            case (info: PolyType): producesConversion(info.resType)
                            case (info: MethodType) if info.isImplicitMethod: producesConversion(info.resType)
                            case _: info.isConversionInstance

                        def tryConversion(using Context) =
                            untpdConv =
                                if ref.symbol.isOneOf(GivenOrImplicit) and producesConversion(ref.symbol.info):
                                    conv =
                                        if generated.tpe.widen.finalResultType.derivesFrom(defn.ImplicitConversionClass): generated
                                        else:
                                            # The adapt is needed if `generated` is not yet a `Conversion` instance,
                                            # for instance a polymorphic function value that yields one (see i18062.scala).
                                            adapt(generated, defn.ConversionClass.typeRef.appliedTo(argument.tpe, pt), locked)

                                    untpd.Select(untpd.TypedSplice(conv), nme.apply)
                                else: untpdGenerated

                            typed(untpd.Apply(untpdConv, untpd.TypedSplice(argument) :: Nil), pt, locked)

                        match pt:
                        case SelectionProto(selName: TermName, mbrType, _, _, nameSpan) as selProto:
                            def tryExtension(using Context) =
                                extMethodApply(untpd.Select(untpdGenerated, selName).withSpan(nameSpan), argument, mbrType)

                            def tryConversionForSelection(using Context) =
                                converted = tryConversion
                                if not ctx.reporter.hasErrors and not selProto.isMatchedBy(converted.tpe, keepConstraint = False):
                                    # this check is needed since adapting relative to a `SelectionProto` can succeed
                                    # even if the term is not a subtype of the `SelectionProto`
                                    err.typeMismatch(converted, selProto)
                                converted

                            if cand.isExtension and cand.isConversion:
                                extensionCtx = ctx.fresh.setNewTyperState()
                                conversionCtx = ctx.fresh.setNewTyperState()
                                extensionResult = tryExtension(using extensionCtx)
                                conversionResult = tryConversionForSelection(using conversionCtx)
                                if not extensionCtx.reporter.hasErrors:
                                    extensionCtx.typerState.commit()
                                    if not conversionCtx.reporter.hasErrors:
                                        report.error:
                                            em"ambiguous implicit: {generated} is eligible both as an implicit conversion and as an extension method container"
                                    extensionResult
                                else:
                                    conversionCtx.typerState.commit()
                                    isExtension := False
                                    conversionResult
                            else if cand.isExtension: tryExtension
                            else: tryConversionForSelection
                        case _: tryConversion

                if ctx.reporter.hasErrors or not cand.ref.symbol.isAccessibleFrom(cand.ref.prefix):
                    res =
                        match adapted.tpe:
                        case (_: SearchFailureType): SearchFailure(adapted)
                        case (error: PreviousErrorType) if not adapted.symbol.isAccessibleFrom(cand.ref.prefix):
                            SearchFailure(adapted.withType(new NestedFailure(error.msg, pt)))
                        case tpe:
                            # Special case for `$conforms` and `<:<.refl`. Showing them to the users brings
                            # no value, so we instead report a `NoMatchingImplicitsFailure`
                            if (adapted.symbol == defn.Predef_conforms or adapted.symbol == defn.SubType_refl):
                                NoMatchingImplicitsFailure
                            else if Splicer.inMacroExpansion and tpe <:< pt:
                                SearchFailure:
                                    adapted.withType(new MacroErrorsFailure(ctx.reporter.allErrors.reverse, pt, argument))
                            else: SearchFailure(adapted.withType(new MismatchedImplicit(ref, pt, argument)))

                    ctx.reporter.removeBufferedMessages
                    res
                else: SearchSuccess(adapted, ref, cand.level, isExtension)(ctx.typerState, ctx.gadt)

    open class ImplicitSearch(#[protected]# open val pt: Type, #[protected]# open val argument: Tree, span: Span, ignored: Set[Symbol])(using Context):
        """ An implicit search; parameters as in `inferImplicit`"""
        assert(
            argument.isEmpty or argument.tpe.isValueType or argument.tpe.isInstanceOf[ExprType],
            em"found: {argument}: {argument.tpe}, expected: {pt}"
        )
        private def searchContext() = ctx.fresh.setMode(ctx.mode &~ Mode.ImplicitsEnabled)
        private def isCoherent = pt.isRef(defn.CanEqualClass)
        private val wideProto = pt.widenExpr
        private val srcPos = ctx.source.atSpan(span)

        private val wildProto: Type =
            """ The expected type where parameters and uninstantiated typevars are replaced by wildcard types"""
            if argument.isEmpty: wildApprox(pt)
            else: ViewProto(wildApprox(argument.tpe.widen.normalized), wildApprox(pt))

        # Not clear whether we need to drop the `.widen` here. All tests pass with it in place, though.

        private val isNotGiven: Boolean = wildProto.classSymbol == defn.NotGivenClass

        private def searchTooLarge(): Boolean =
            match ctx.searchHistory:
            case (root: SearchRoot):
                root.nestedSearches := 1
                False
            case h:
                limit = ctx.settings.XimplicitSearchLimit.value
                nestedSearches = h.root.nestedSearches
                result = nestedSearches > limit
                if result:
                    var c := ctx
                    while c.outer.typer `eq` ctx.typer: c := c.outer
                    report.warning(ImplicitSearchTooLargeWarning(limit, h.openSearchPairs), srcPos)(using c)
                else: h.root.nestedSearches := nestedSearches + 1
                result

        open def tryImplicit(cand: Candidate, contextual: Boolean): SearchResult =
            """ Try to type-check implicit reference, after checking that this is not
               a diverging search
            """
            if checkDivergence(cand): SearchFailure(new DivergingImplicit(cand.ref, wideProto, argument), span)
            else if searchTooLarge(): ImplicitSearchTooLargeFailure
            else:
                history = ctx.searchHistory.nest(cand, pt)
                typingCtx = searchContext().setNewTyperState().setFreshGADTBounds.setSearchHistory(history)
                alreadyStoppedInlining = ctx.base.stopInlining
                result = typedImplicit(cand, pt, argument, span)(using typingCtx)
                match result:
                case (res: SearchSuccess): ctx.searchHistory.defineBynameImplicit(wideProto, res)
                case _:
                    if not alreadyStoppedInlining and ctx.base.stopInlining:
                        # a call overflowed as part of the expansion when typing the implicit
                        ctx.base.stopInlining := False
                    # Since the search failed, the local typerstate will be discarded
                    # without being committed, but type variables local to that state
                    # might still appear in an error message, so we run `gc()` here to
                    # make sure we don't forget their instantiation. This leads to more
                    # precise error messages in tests/neg/missing-implicit3.check and
                    # tests/neg/implicitSearch.check
                    typingCtx.typerState.gc()
                    result

        private def searchImplicit(eligible: List[Candidate], contextual: Boolean): SearchResult =
            """ Search a list of eligible implicit references"""
            # A map that associates a priority change warning (between -source 3.6 and 3.7)
            # with the candidate refs mentioned in the warning. We report the associated
            # message if one of the critical candidates is part of the result of the implicit search.
            priorityChangeWarnings = mutable.ListBuffer.empty[(#[critical:]# List[TermRef], GivenSearchPriorityWarning)]
            sv = Feature.sourceVersion
            isLastOldVersion = sv.stable == SourceVersion.`3.6`
            isWarnPriorityChangeVersion = isLastOldVersion or sv == SourceVersion.`3.7-migration`

            def comparedRef(ref: TermRef)(using Context): TermRef =
                """ The reference that represents `ref` when alternatives are compared. An instance
                    of `ImplicitConversion` is represented by its `apply` method, unless that method
                    is overloaded, so that it is compared like a conversion method: one that takes an
                    `Int` is preferred over one that takes a `Double`.
                """
                if ref.widen.derivesFrom(defn.ImplicitConversionClass):
                    apply = ref.member(nme.apply)
                    if apply.exists and not apply.isOverloaded: ref.select(nme.apply).asInstanceOf[TermRef] else: ref
                else: ref

            def compareAlternatives(alt1: RefAndLevel, alt2: RefAndLevel, disambiguate: Boolean = False): Int =
                """ Compare `alt1` with `alt2` to determine which one should be chosen.

                    @return  a number > 0   if `alt1` is preferred over `alt2`
                             a number < 0   if `alt2` is preferred over `alt1`
                             0              if neither alternative is preferred over the other
                    The behavior depends on the source version
                        before 3.6: compare with preferGeneral = false
                               3.6: compare twice with preferGeneral = false and true, warning if result is different,
                                    return old result with preferGeneral = false
                     3.7-migration: compare twice with preferGeneral = false and true, warning if result is different,
                                    return new result with preferGeneral = true
                    3.7 and higher: compare with preferGeneral = true

                    @param disambiguate      The call is used to disambiguate two successes, not for ranking.
                                             When ranking, we are always filtering out either > 0 or <= 0 results.
                                             In each case a priority change from 0 to -1 or vice versa makes no difference.
                """
                def comp(using Context) =
                    explore(compare(comparedRef(alt1.ref), comparedRef(alt2.ref), preferGeneral = True))

                if alt1.ref `eq` alt2.ref: 0
                else if alt1.level != alt2.level: alt1.level - alt2.level
                else:
                    cmp = comp(using searchContext())
                    if isWarnPriorityChangeVersion:
                        prev = comp(using searchContext().addMode(Mode.OldImplicitResolution))
                        if disambiguate and cmp != prev:
                            implicits.println(i"PRIORITY CHANGE {alt1.ref}, {alt2.ref}")
                            val (loser, winner) =
                                match prev:
                                case 1: (alt1, alt2)
                                case -1: (alt2, alt1)
                                case 0:
                                    match cmp:
                                    case 1: (alt2, alt1)
                                    case -1: (alt1, alt2)
                            msg = GivenSearchPriorityWarning(pt, cmp, prev, winner.ref, loser.ref, isLastOldVersion)
                            critical = alt1.ref :: alt2.ref :: Nil
                            priorityChangeWarnings += (critical, msg)
                            if isLastOldVersion: prev else: cmp
                        else: cmp `max` prev
                    else: cmp
                    # When ranking, alt1 is always the new candidate and alt2 is the
                    # solution found previously. We keep the candidate if the outcome is 0
                    # (ambiguous) or 1 (first wins). Or, when ranking in healImplicit we keep the
                    # candidate only if the outcome is 1. In both cases, keeping the better
                    # of `cmp` and `prev` means we keep candidates that could match
                    # in either scheme. This means that subsequent disambiguation
                    # comparisons will record a warning if cmp != prev.
            end compareAlternatives

            def disambiguate(alt1: SearchResult, alt2: SearchSuccess) =
                """ If `alt1` is also a search success, try to disambiguate as follows:
                      - If alt2 is preferred over alt1, pick alt2, otherwise return an
                        ambiguous implicits error.
                """
                match alt1:
                case (alt1: SearchSuccess):
                    var diff := compareAlternatives(alt1, alt2, disambiguate = True)
                    assert(diff <= 0 or isWarnPriorityChangeVersion)
                    # diff > 0 candidates should already have been eliminated in `rank`
                    if diff == 0 and alt1.ref =:= alt2.ref: diff := 1  # See i12951 for a test where this happens
                    else if diff == 0 and alt2.isExtension:
                        if alt1.isExtension:
                            # Fall back: if both results are extension method applications,
                            # compare the extension methods instead of their wrappers.
                            def stripExtension(alt: SearchSuccess) =
                                match (methPart(stripApply(alt.tree)).tpe: @unchecked):
                                case (ref: TermRef): ref

                            ref1 = stripExtension(alt1)
                            ref2 = stripExtension(alt2)
                            # ref1 and ref2 might refer to type variables owned by
                            # alt1.tstate and alt2.tstate respectively, to compare the
                            # alternatives correctly we need a TyperState that includes
                            # constraints from both sides, see
                            # tests/*/extension-specificity2.scala for test cases.
                            constraintsIn1 = alt1.tstate.constraint `ne` ctx.typerState.constraint
                            constraintsIn2 = alt2.tstate.constraint `ne` ctx.typerState.constraint
                            def exploreState(alt: SearchSuccess): TyperState = alt.tstate.fresh(committable = False)

                            comparisonState =
                                if constraintsIn1 and constraintsIn2: exploreState(alt1).mergeConstraintWith(alt2.tstate)
                                else if constraintsIn1: exploreState(alt1)
                                else if constraintsIn2: exploreState(alt2)
                                else: ctx.typerState

                            diff :=
                                inContext(searchContext().withTyperState(comparisonState)):
                                    compare(ref1, ref2, preferGeneral = True)
                        else: #[ alt1 is a conversion, prefer extension alt2 over it ]# diff := -1
                    else if diff == 0 and alt1.isExtension: diff := 1
                    # alt2 is a conversion, prefer extension alt1 over it
                    if diff < 0: alt2
                    else if diff > 0: alt1
                    else: SearchFailure(new AmbiguousImplicits(alt1, alt2, pt, argument), span)
                case (_: SearchFailure): alt2

            def rank(pending: List[Candidate], found: SearchResult, rfailures: List[SearchFailure]): SearchResult =
                """ Try to find a best matching implicit term among all the candidates in `pending`.
                    @param pending   The list of candidates that remain to be tested
                    @param found     The result obtained from previously tried candidates
                    @param rfailures A list of all failures from previously tried candidates in reverse order

                    The scheme is to try candidates one-by-one. If a trial is successful:
                     - if the query term is a `Not[T]` treat it a failure,
                     - otherwise, if a previous search was also successful, handle the ambiguity
                       in `disambiguate`,
                     - otherwise, continue the search with all candidates that are not strictly
                       worse than the successful candidate.
                    If a trial failed:
                      - if the query term is a `Not[T]` treat it as a success,
                      - otherwise, if the failure is an ambiguity, try to heal it (see `healAmbiguous`)
                        and return an ambiguous error otherwise. However, under Scala2 mode this is
                        treated as a simple failure, with a warning that semantics will change.
                      - otherwise add the failure to `rfailures` and continue testing the other candidates.
                """
                match pending:
                case cand :: remaining:
                    def healAmbiguous(fail: SearchFailure, ambiguous: List[RefAndLevel]) =
                        """ To recover from an ambiguous implicit failure, we need to find a pending
                            candidate that is strictly better than the failed `ambiguous` candidate(s).
                            If no such candidate is found, we propagate the ambiguity.
                        """
                        def betterThanAmbiguous(newCand: RefAndLevel, disambiguate: Boolean): Boolean =
                            ambiguous.forall(compareAlternatives(newCand, _, disambiguate) > 0)

                        inline def betterByCurrentScheme(newCand: RefAndLevel): Boolean =
                            if isWarnPriorityChangeVersion:
                                # newCand may have only been kept in pending because it was better in the other priotization scheme.
                                # If that candidate produces a SearchSuccess, disambiguate will return it as the found SearchResult.
                                # We must now recheck it was really better than the ambigous candidates we are recovering from,
                                # under the rules of the current scheme, which are applied when disambiguate = true.
                                betterThanAmbiguous(newCand, disambiguate = True)
                            else: True

                        newPending = remaining.filter(betterThanAmbiguous(_, disambiguate = False))
                        match rank(newPending, fail, Nil):
                        case (found: SearchSuccess) if betterByCurrentScheme(found): found
                        case _: fail
                    end healAmbiguous

                    match negateIfNot(tryImplicit(cand, contextual)):
                    case (fail: SearchFailure):
                        if fail `eq` ImplicitSearchTooLargeFailure: fail
                        else if (fail.isAmbiguous):
                            if migrateTo3:
                                result = rank(remaining, found, NoMatchingImplicitsFailure :: rfailures)
                                if (result.isSuccess): warnAmbiguousNegation(fail.reason.asInstanceOf[AmbiguousImplicits])
                                result
                            else:
                                # The ambiguity happened in a nested search: to recover we
                                # need a candidate better than `cand`
                                healAmbiguous(fail, cand :: Nil)
                        else:
                            # keep only warnings that don't involve the failed candidate reference
                            priorityChangeWarnings.filterInPlace((critical, _) => not critical.contains(cand.ref))
                            rank(remaining, found, fail :: rfailures)
                    case (best: SearchSuccess):
                        if (ctx.mode.`is`(Mode.ImplicitExploration) or isCoherent): best
                        else:
                            match disambiguate(found, best):
                            case (retained: SearchSuccess):
                                newPending =
                                    if (retained `eq` found) or remaining.isEmpty: remaining
                                    else: remaining.filterConserve(newCand => compareAlternatives(newCand, retained) >= 0)

                                rank(newPending, retained, rfailures)
                            case (fail: SearchFailure):
                                # The ambiguity happened in the current search: to recover we
                                # need a candidate better than the two ambiguous alternatives.
                                ambi = fail.reason.asInstanceOf[AmbiguousImplicits]
                                healAmbiguous(fail, ambi.alt1 :: ambi.alt2 :: Nil)
                case nil:
                    if (rfailures.isEmpty): found else: found.recoverWith(_ => rfailures.reverse.maxBy(_.tree.treeSize))

            def negateIfNot(result: SearchResult) =
                if (isNotGiven):
                    match result:
                    case (_: SearchFailure):
                        SearchSuccess(ref(defn.NotGiven_value), defn.NotGiven_value.termRef, 0)(
                            ctx.typerState.fresh().setCommittable(True),
                            ctx.gadt
                        )
                    case (_: SearchSuccess): NoMatchingImplicitsFailure
                else: result

            def warnAmbiguousNegation(ambi: AmbiguousImplicits) =
                report.migrationWarning(
                    em"Ambiguous implicits {ambi.alt1.ref.symbol.showLocated} and {ambi.alt2.ref.symbol.showLocated}\n              |seem to be used to implement a local failure in order to negate an implicit search.\n              |According to the new implicit resolution rules this is no longer possible;\n              |the search will fail with a global ambiguity error instead.\n              |\n              |Consider using the scala.util.NotGiven class to implement similar functionality.",
                    srcPos
                )

            def compareBaseClassesLength(sym1: Symbol, sym2: Symbol): Int =
                """ Compare the length of the baseClasses of two symbols (except for objects,
                    where we use the length of the companion class instead if it's bigger).

                    This relation is meant to approximate `Applications#compareOwner` while also
                    inducing a total ordering: `compareOwner` returns `0` for unrelated symbols
                    and therefore only induces a partial ordering, meaning it cannot be used
                    as a sorting function (see `java.util.Comparator#compare`).
                """
                def len(sym: Symbol) =
                    if sym.`is`(ModuleClass) and sym.companionClass.exists:
                        Math.max(sym.asClass.baseClassesLength, sym.companionClass.asClass.baseClassesLength)
                    else if sym.isClass: sym.asClass.baseClassesLength
                    else: 0

                len(sym1) - len(sym2)

            def compareEligibles(e1: Candidate, e2: Candidate): Int =
                """ A relation that influences the order in which eligible implicits are tried.

                    We prefer (in order of importance)
                     1. more deeply nested definitions
                     2. definitions with fewer implicit parameters
                     3. definitions whose owner has more parents (see `compareBaseClassesLength`)
                    The reason for (2) is that we want to fail fast if the search type
                    is underconstrained. So we look for "small" goals first, because that
                    will give an ambiguity quickly.
                """
                if e1 `eq` e2: return 0
                cmpLevel = e1.level - e2.level
                if cmpLevel != 0: return -cmpLevel  # 1.
                sym1 = e1.ref.symbol
                sym2 = e2.ref.symbol
                arity1 = sym1.info.firstParamTypes.length
                arity2 = sym2.info.firstParamTypes.length
                cmpArity = arity1 - arity2
                if cmpArity != 0: return cmpArity  # 2.
                cmpBcs = compareBaseClassesLength(sym1.owner, sym2.owner)
                -cmpBcs  # 3.

            def validateOrdering(ord: Ordering[Candidate]): Unit =
                """ Check if `ord` respects the contract of `Ordering`.

                    More precisely, we check that its `compare` method respects the invariants listed
                    in https://docs.oracle.com/en/java/javase/17/docs/api/java.base/java/util/Comparator.html#compare(T,T)
                """
                for x in eligible:
                    for y in eligible:
                        val cmpXY = Integer.signum(ord.compare(x, y))
                        val cmpYX = Integer.signum(ord.compare(y, x))
                        for z in eligible:
                            val cmpXZ = Integer.signum(ord.compare(x, z))
                            val cmpYZ = Integer.signum(ord.compare(y, z))
                            def reportViolation(msg: String): Unit =
                                Console.err.println(s"Internal error: comparison function violated {msg.stripMargin}")

                            def showCandidate(c: Candidate): String = s"{c} ({c.ref.symbol.showLocated})"
                            if cmpXY != -cmpYX:
                                reportViolation:
                                    s"signum(cmp(x, y)) == -signum(cmp(y, x)) given:\n                 |x = {showCandidate(x)}\n                 |y = {showCandidate(y)}\n                 |cmpXY = {cmpXY}\n                 |cmpYX = {cmpYX}"
                            if cmpXY != 0 and cmpXY == cmpYZ and cmpXZ != cmpXY:
                                reportViolation:
                                    s"transitivity given:\n                 |x = {showCandidate(x)}\n                 |y = {showCandidate(y)}\n                 |z = {showCandidate(z)}\n                 |cmpXY = {cmpXY}\n                 |cmpXZ = {cmpXZ}\n                 |cmpYZ = {cmpYZ}"
                            if cmpXY == 0 and cmpXZ != cmpYZ:
                                reportViolation:
                                    s"cmp(x, y) == 0 implies that signum(cmp(x, z)) == signum(cmp(y, z)) given:\n                 |x = {showCandidate(x)}\n                 |y = {showCandidate(y)}\n                 |z = {showCandidate(z)}\n                 |cmpXY = {cmpXY}\n                 |cmpXZ = {cmpXZ}\n                 |cmpYZ = {cmpYZ}"
            end validateOrdering

            def sort(eligible: List[Candidate]) =
                """ Sort list of implicit references according to `compareEligibles`.
                    This is just an optimization that aims at reducing the average
                    number of candidates to be tested.
                """
                match eligible:
                case Nil: eligible
                case e1 :: Nil: eligible
                case e1 :: e2 :: Nil: if compareEligibles(e2, e1) < 0: e2 :: e1 :: Nil else: eligible
                case _:
                    val ord: Ordering[Candidate] = (a, b) => compareEligibles(a, b)
                    try: eligible.sorted(using ord)
                    except IllegalArgumentException as ex:
                        # This exception being thrown probably means that our comparison
                        # function is broken, check if that's the case
                        validateOrdering(ord)
                        raise ex

            res = rank(sort(eligible), NoMatchingImplicitsFailure, Nil)

            # Issue all priority change warnings that can affect the result
            shownWarnings =
                priorityChangeWarnings.toList.collect:
                    case (critical, msg) if res.found.exists(critical.contains(_)): msg

            match res:
            case (res: SearchFailure):
                match res.reason:
                case (ambi: AmbiguousImplicits):
                    # Make warnings part of error message because otherwise they are suppressed when
                    # the error is emitted.
                    ambi.priorityChangeWarnings := shownWarnings
                case _: ()
            case _: ()
            for msg in shownWarnings: report.warning(msg, srcPos)
            res
        end searchImplicit

        open def isUnderSpecifiedArgument(tp: Type): Boolean =
            tp.isRef(defn.NothingClass) or tp.isRef(defn.NullClass) or (tp `eq` NoPrefix)

        private def isUnderspecified(tp: Type): Boolean =
            match tp.stripTypeVar.stripNull():
            case (tp: WildcardType): not tp.optBounds.exists or isUnderspecified(tp.optBounds.hiBound)
            case (tp: ViewProto):
                isUnderspecified(tp.resType) or tp.resType.isRef(defn.UnitClass)
                or isUnderSpecifiedArgument(tp.argType.widen)
            case tp: tp.isAny or tp.isAnyRef

        private def searchImplicit(ctxImplicits: ContextualImplicits | Null, mode: SearchMode): SearchResult =
            """ Search implicit in context `ctxImplicits` or else in implicit scope
                of expected type if `ctxImplicits == null`.
            """
            if isUnderspecified(wildProto): SearchFailure(TooUnspecific(pt), span)
            else:
                contextual = ctxImplicits != None

                var preEligible :=
                    #[ the eligible candidates, ignoring positions ]# if ctxImplicits != None:
                        if ctx.gadt.isNarrowing:
                            withoutMode(Mode.ImplicitsEnabled)(ctxImplicits.uncachedEligible(wildProto))
                        else: ctxImplicits.eligible(wildProto)
                    else: implicitScope(wildProto).eligible

                if not ignored.isEmpty:
                    preEligible :=
                        preEligible.filter(candidate => not ignored.contains(candidate.implicitRef.underlyingRef.symbol))

                def comesTooLate(cand: Candidate): Boolean =
                    """ Does candidate `cand` come too late for it to be considered as an
                        eligible candidate? This is the case if `cand` appears in the same
                        scope as a given definition of the form `given ... = ...` that
                        encloses the search point and `cand` comes later in the source or
                        coincides with that given definition.
                    """
                    candSym = cand.ref.symbol

                    def candSucceedsGiven(sym: Symbol): Boolean =
                        owner = sym.owner
                        # logically a synthetic injected at the end of the body
                        if owner == candSym.owner:
                            sym.`is`(GivenVal) and sym.span.exists and sym.span.start <= candSym.span.start
                            and (sym.span.isSourceDerived or not sym.name.startsWith("derived$", 0))
                        else if owner.isClass: False
                        else: candSucceedsGiven(owner)

                    ctx.isTyper and not candSym.isOneOf(TermParamOrAccessor | Synthetic) and candSym.span.exists
                    and candSucceedsGiven(ctx.owner)
                end comesTooLate

                eligible =
                    #[ the eligible candidates that come before the search point ]# if contextual and mode != SearchMode.Old: preEligible.filterNot(comesTooLate) else: preEligible

                def checkResolutionChange(result: SearchResult) =
                    if (eligible `ne` preEligible) and mode != SearchMode.New:
                        match searchImplicit(preEligible, contextual):
                        case (prevResult: SearchSuccess):
                            def remedy =
                                match pt:
                                case (_: SelectionProto): "conversion,\n  - use an import to get extension method into scope"
                                case (_: ViewProto): "conversion"
                                case _: "argument"

                            def showResult(r: SearchResult) =
                                match r:
                                case (r: SearchSuccess): r.ref.showRef
                                case r: r.show

                            match result:
                            case (result: SearchSuccess) if prevResult.ref `frozen_=:=` result.ref: ()
                            # OK
                            case _:
                                msg =
                                    em"Result of implicit search for {pt} will change.\n                          |Current result {showResult(prevResult)} will be no longer eligible\n                          |  because it is not defined before the search position.\n                          |Result with new rules: {showResult(result)}.\n                          |To opt into the new rules, compile with `-source 3.6` (or higher) or use\n                          |the `scala.language.`3.6` language import.\n                          |\n                          |To fix the problem without the language import, you could try one of the following:\n                          |  - use a `given ... with` clause as the enclosing given,\n                          |  - rearrange definitions so that {showResult(prevResult)} comes earlier,\n                          |  - use an explicit {remedy}."

                                if mode == SearchMode.CompareErr: report.error(msg, srcPos)
                                else: report.warning(msg.append("\nThis will be an error in Scala 3.5 and later."), srcPos)
                            prevResult
                        case (prevResult: SearchFailure): result
                    else: result
                end checkResolutionChange

                checkResolutionChange:
                    searchImplicit(eligible, contextual).recoverWith:
                        case (failure: SearchFailure):
                            match failure.reason:
                            case (_: AmbiguousImplicits): failure
                            case reason:
                                if contextual:
                                    # If we filtered out some candidates for being too late, we should
                                    # do another contextual search further out, since the dropped candidates
                                    # might have shadowed an eligible candidate in an outer level.
                                    # Otherwise, proceed with a search of the implicit scope.
                                    newCtxImplicits = if eligible `eq` preEligible: None else: ctxImplicits.nn.outerImplicits
                                    searchImplicit(newCtxImplicits, SearchMode.New).recoverWith: failure2 =>
                                        match failure2.reason:
                                        case (_: AmbiguousImplicits): failure2
                                        case _:
                                            match reason:
                                            case (_: DivergingImplicit): failure
                                            case _: List(failure, failure2).maxBy(_.tree.treeSize)
                                else: failure
        end searchImplicit

        open def bestImplicit: SearchResult =
            """ Find a unique best implicit reference"""
            # Before searching for contextual or implicit scope candidates we first check if
            # there is an under construction or already constructed term with which we can tie
            # the knot.
            #
            # Since any suitable term found is defined as part of this search it will always be
            # effectively in a more inner context than any other definition provided by
            # explicit definitions. Consequently these terms have the highest priority and no
            # other candidates need to be considered.
            match recursiveRef:
            case (ref: TermRef):
                SearchSuccess(tpd.ref(ref).withSpan(span.startPos), ref, 0)(ctx.typerState, ctx.gadt)
            case _:
                searchImplicit(ctx.implicits, local:
                    if sourceVersion.isAtLeast(SourceVersion.`3.6`): SearchMode.New
                    else if sourceVersion.isAtLeast(SourceVersion.`3.5`): SearchMode.CompareErr
                    else if sourceVersion.isAtLeast(SourceVersion.`3.4`): SearchMode.CompareWarn
                    else: SearchMode.Old
                )
        end bestImplicit

        open def implicitScope(tp: Type): OfTypeImplicits = ctx.run.nn.implicitScope(tp)

        open def allImplicits: Set[SearchSuccess] =
            """ All available implicits, without ranking"""
            contextuals = ctx.implicits.eligible(wildProto).map(tryImplicit(_, contextual = True))
            inscope = implicitScope(wildProto).eligible.map(tryImplicit(_, contextual = False))
            (contextuals.toSet ++ inscope).collect:
                case (success: SearchSuccess): success

        @threadUnsafe open lazy val ptCoveringSet = wideProto.coveringSet
        """ Fields needed for divergence checking"""

        @threadUnsafe open lazy val ptSize = wideProto.typeSize
        @threadUnsafe open lazy val wildPt = wildApprox(wideProto)

        open def checkDivergence(cand: Candidate): Boolean =
            """Check if the supplied candidate implicit and target type indicate a diverging
               implicit search.

               @param cand The candidate implicit to be explored.
               @result     True if this candidate/pt are divergent, false otherwise.
            """
            # For full details of the algorithm see the SIP:
            #   https://docs.scala-lang.org/sips/byname-implicits.html
            Stats.record("checkDivergence")

            # Unless we are able to tie a recursive knot, we report divergence if there is an
            # open implicit using the same candidate implicit definition which has a type which
            # is larger (see `typeSize`) and is constructed using the same set of types and type
            # constructors (see `coveringSet`).
            #
            # We also treat two candidates as equivalent for this check when they are sibling
            # givens declared in the same owner that share a declared signature. Such siblings
            # (a common pattern when modeling type class hierarchies, see i24914) demand the
            # same context parameters, so exploring one and then another under the same
            # prototype shape makes no progress and would otherwise lead to a factorial
            # blow-up of the search before the expression-count limit eventually kicks in.
            # We use `frozen_=:=` so the check does not commit constraint updates.
            #
            # We are able to tie a recursive knot if there is compatible term already under
            # construction which is separated from this context by at least one by name argument
            # as we ascend the chain of open implicits to the outermost search context.

            def equivalentCandidates(c1: Candidate, c2: Candidate): Boolean =
                if c1.ref `eq` c2.ref: True
                else:
                    sym1 = c1.ref.symbol
                    sym2 = c2.ref.symbol
                    sym1.exists and sym2.exists and sym1.maybeOwner == sym2.maybeOwner
                    and c1.ref.info.frozen_=:=(c2.ref.info)

            @tailrec def loop(history: SearchHistory, belowByname: Boolean): Boolean =
                match history:
                case OpenSearch(cand1, tp, outer) as prev:
                    if equivalentCandidates(cand1, cand):
                        lazy val wildTp = wildApprox(tp.widenExpr)
                        if belowByname and (wildTp <:< wildPt):
                            fullyDefinedType(tp, "by-name implicit parameter", srcPos)
                            False
                        else if prev.typeSize > ptSize or prev.coveringSet != ptCoveringSet:
                            loop(outer, tp.isByName or belowByname)
                        else: prev.typeSize < ptSize or wildTp =:= wildPt or loop(outer, tp.isByName or belowByname)
                    else: loop(outer, tp.isByName or belowByname)
                case _: False

            loop(ctx.searchHistory, pt.isByName)
        end checkDivergence

        open def recursiveRef: Type =
            """Return the reference, if any, to a term under construction or already constructed in
               the current search history corresponding to the supplied target type.

               A term is eligible if its type is a subtype of the target type and either it has
               already been constructed and is present in the current implicit dictionary, or it is
               currently under construction and is separated from the current search context by at
               least one by name argument position.

               Note that because any suitable term found is defined as part of this search it will
               always be effectively in a more inner context than any other definition provided by
               explicit definitions. Consequently these terms have the highest priority and no other
               candidates need to be considered.

               @param pt  The target type being searched for.
               @result    The corresponding dictionary reference if any, NoType otherwise.
            """
            found = ctx.searchHistory.refBynameImplicit(wideProto)
            if found.exists: found  # No recursion unless at least one open implicit is by name ...
            else if not ctx.searchHistory.byname and not pt.isByName: NoType
            else:
                # We are able to tie a recursive knot if there is compatible term already under
                # construction which is separated from this context by at least one by name
                # argument as we ascend the chain of open implicits to the outermost search
                # context.
                @tailrec def loop(history: SearchHistory, belowByname: Boolean): Type =
                    match history:
                    case OpenSearch(cand, tp, outer):
                        if (belowByname or tp.isByName) and tp.widenExpr <:< wideProto: tp
                        else: loop(outer, belowByname or tp.isByName)
                    case _: NoType

                match loop(ctx.searchHistory, pt.isByName):
                case NoType: NoType
                case tp: ctx.searchHistory.linkBynameImplicit(tp.widenExpr)
        end recursiveRef
    end ImplicitSearch
end Implicits

trait SearchHistory:
    """Records the history of currently open implicit searches.

       A search history maintains a list of open implicit searches (`openSearchPairs`) a shortcut flag
       indicating whether any of these are by name (`byname`) and a reference to the root
       search history (`root`) which in turn maintains a possibly empty dictionary of
       recursive implicit terms constructed during this search.

       A search history provides operations to create a nested search history, check for
       divergence, enter by name references and definitions in the implicit dictionary, lookup
       recursive references and emit a complete implicit dictionary when the outermost search
       is complete.
    """
    val root: SearchRoot

    val byname: Boolean
    """ Does this search history contain any by name implicit arguments."""

    def openSearchPairs: List[(Candidate, Type)]

    open def nest(cand: Candidate, pt: Type)(using Context): OpenSearch = OpenSearch(cand, pt, self)
    """Create the state for a nested implicit search.
       @param cand The candidate implicit to be explored.
       @param pt   The target type for the above candidate.
       @result     The nested history.
    """

    # The following are delegated to the root of this search history.
    open def linkBynameImplicit(tpe: Type)(using Context): TermRef = root.linkBynameImplicit(tpe)
    open def refBynameImplicit(tpe: Type)(using Context): Type = root.refBynameImplicit(tpe)

    open def defineBynameImplicit(tpe: Type, result: SearchSuccess)(using Context): SearchResult =
        root.defineBynameImplicit(tpe, result)

    # This is NOOP unless at the root of this search history.
    open def emitDictionary(span: Span, result: SearchResult)(using Context): SearchResult = result
    override open def toString: String = s"SearchHistory(open = {openSearchPairs}, byname = {byname})"
end SearchHistory

case class OpenSearch(cand: Candidate, pt: Type, outer: SearchHistory)(using Context) extends SearchHistory:
    val root = outer.root
    val byname = outer.byname or pt.isByName
    def openSearchPairs = (cand, pt) :: outer.openSearchPairs
    # The typeSize and coveringSet of the current search.
    # Note: It is important to cache size and covering sets since types
    # in search histories can contain type variables that can be instantiated
    # by nested implicit searches, thus leading to types in search histories
    # that grow larger the deeper the search gets. This can mask divergence.
    # An example is in neg/9504.scala
    lazy val typeSize = pt.typeSize
    lazy val coveringSet = pt.coveringSet
end OpenSearch

class SearchRoot extends SearchHistory:
    """The state corresponding to the outermost context of an implicit searcch."""
    val root = self
    val byname = False
    def openSearchPairs = Nil

    var nestedSearches: Int := 0
    """ How many expressions were constructed so far in the current toplevel implicit search?"""

    var myImplicitDictionary: mutable.Map[Type, (TermRef, tpd.Tree)] | Null := None
    """ The dictionary of recursive implicit types and corresponding terms for this search."""

    private def implicitDictionary =
        initialize(
            myImplicitDictionary,
            myImplicitDictionary := _,
            mutable.Map.empty[Type, (TermRef, tpd.Tree)]
        )

    override def linkBynameImplicit(tpe: Type)(using Context): TermRef =
        """Link a reference to an under-construction implicit for the provided type to its
           defining occurrence via the implicit dictionary, creating a dictionary entry for this
           type if one does not yet exist.

           @param tpe  The type to link.
           @result     The TermRef of the corresponding dictionary entry.
        """
        match implicitDictionary.get(tpe):
        case Some((ref, _)): ref
        case `None`:
            lazyImplicit = newLazyImplicit(tpe)
            ref = lazyImplicit.termRef
            implicitDictionary.put(tpe, (ref, tpd.EmptyTree))
            ref

    override def refBynameImplicit(tpe: Type)(using Context): Type =
        """Look up an implicit dictionary entry by type.

           If present yield the TermRef corresponding to the eventual dictionary entry,
           otherwise NoType.

           @param tpe The type to look up.
           @result    The corresponding TermRef, or NoType if none.
        """
        match implicitDictionary.get(tpe):
        case Some((tp, _)): tp
        case `None`: NoType

    override def defineBynameImplicit(tpe: Type, result: SearchSuccess)(using Context): SearchResult =
        """Define a pending dictionary entry if any.

           If the provided type corresponds to an under-construction by name implicit, then use
           the tree contained in the provided SearchSuccess as its definition, returning an
           updated result referring to dictionary entry. Otherwise return the SearchSuccess
           unchanged.

           @param  tpe    The type for which the entry is to be defined
           @param  result The SearchSuccess corresponding to tpe
           @result        A SearchResult referring to the newly created dictionary entry if tpe
                          is an under-construction by name implicit, the provided result otherwise.
        """
        match implicitDictionary.get(tpe):
        case Some((ref, _)):
            implicitDictionary.put(tpe, (ref, result.tree))
            SearchSuccess(tpd.ref(ref).withSpan(result.tree.span), result.ref, result.level)(
                result.tstate,
                result.gstate
            )
        case `None`: result

    override def emitDictionary(span: Span, result: SearchResult)(using Context): SearchResult =
        """Emit the implicit dictionary at the completion of an implicit search.

           @param span   The position at which the search is elaborated.
           @param result The result of the search prior to substitution of recursive references.
           @result       The elaborated result, comprising the implicit dictionary and a result tree
                         substituted with references into the dictionary.
        """
        if (myImplicitDictionary == None or implicitDictionary.isEmpty): result
        else:
            match result:
            case (failure: SearchFailure): failure
            case (success: SearchSuccess):
                from .tpd import *

                # We might have accumulated dictionary entries for by name implicit arguments
                # which are not in fact used recursively either directly in the outermost result
                # term, or indirectly via other dictionary entries. We prune these out, recursively
                # eliminating entries until all remaining entries are at least transtively referred
                # to in the outermost result term.
                @tailrec def prune(trees: List[Tree], pending: List[(TermRef, Tree)], acc: List[(TermRef, Tree)]): List[(TermRef, Tree)] =
                    match pending:
                    case Nil: acc
                    case ps:
                        val (_ as `in`, out) =
                            ps.partition:
                                case (vref, rhs):
                                    trees.exists: _ =>
                                        _.existsSubTree:
                                            case (id: Ident): id.symbol == vref.symbol
                                            case _: False
                        if (`in`.isEmpty): acc else: prune(`in`.map(_._2) ++ trees, out, `in` ++ acc)

                pruned = prune(List(success.tree), implicitDictionary.map(_._2).toList, Nil)
                myImplicitDictionary := None
                if (pruned.isEmpty): result
                else if (pruned.exists(_._2 == EmptyTree)): NoMatchingImplicitsFailure
                else:
                    # If there are any dictionary entries remaining after pruning, construct a dictionary
                    # class of the form,
                    #
                    # class <dictionary> {
                    #   val $_lazy_implicit_$0 = ...
                    #   ...
                    #   val $_lazy_implicit_$n = ...
                    # }
                    #
                    # Where the RHSs of the $_lazy_implicit_$n are the terms used to populate the dictionary
                    # via defineByNameImplicit.
                    #
                    # The returned search result is then of the form,
                    #
                    # {
                    #   class <dictionary> { ... }
                    #   val $_lazy_implicit_$nn = new <dictionary>
                    #   result.tree // with dictionary references substituted in
                    # }

                    parents = List(defn.ObjectType, defn.SerializableType)

                    classSym =
                        newNormalizedClassSymbol(
                            ctx.owner,
                            LazyImplicitName.fresh().toTypeName,
                            Synthetic | Final,
                            parents,
                            coord = span
                        )

                    vsyms = pruned.map(_._1.symbol)

                    nsyms =
                        vsyms.map(vsym => newSymbol(classSym, vsym.name, EmptyFlags, vsym.info, coord = span).entered)

                    vsymMap = (vsyms `zip` nsyms).toMap

                    def substVsymRefs(t: tpd.Tree, termRefMap: TermRef => Type, identMap: Ident => tpd.Tree): tpd.Tree =
                        new TreeTypeMap(
                            typeMap = new TypeMap:
                                def apply(tp: Type): Type =
                                    match tp:
                                    case (ref: TermRef) if vsymMap.contains(ref.symbol): termRefMap(ref)
                                    case _: mapOver(tp)
                            , treeMap = local:
                                case (id: Ident) if vsymMap.contains(id.symbol): identMap(id)
                                case tree: tree
                        )(t)

                    rhss = pruned.map(_._2)

                    # Substitute dictionary references into dictionary entry RHSs
                    nrhss =
                        rhss.map:
                            substVsymRefs(
                                _,
                                ref => classSym.thisType.select(vsymMap(ref.symbol)),
                                id => tpd.ref(vsymMap(id.symbol))(using ctx.withSource(id.source)).withSpan(id.span)
                            )

                    vdefs =
                        (nsyms `zip` nrhss).map:
                            case (nsym, nrhs): ValDef(nsym.asTerm, nrhs.changeNonLocalOwners(nsym))

                    constr = newConstructor(classSym, Synthetic, Nil, Nil).entered
                    classDef = ClassDef(classSym, DefDef(constr), vdefs)
                    valSym = newLazyImplicit(classSym.typeRef, span)
                    inst = ValDef(valSym, New(classSym.typeRef, Nil))

                    # Substitute dictionary references into outermost result term.
                    res =
                        substVsymRefs(
                            success.tree,
                            ref => valSym.termRef.select(vsymMap(ref.symbol)),
                            id => Select(tpd.ref(valSym), id.name)
                        )

                    blk = Block(classDef :: inst :: Nil, res).withSpan(span)
                    success.copy(tree = blk)(success.tstate, success.gstate)
end SearchRoot

sealed class TermRefSet(using Context):
    """ A set of term references where equality is =:="""
    private val elems = new java.util.LinkedHashMap[TermSymbol, Type | List[Type]]
    def isEmpty = elems.size == 0

    def +=(ref: TermRef): Unit =
        pre = ref.prefix
        if ref.symbol.exists:
            sym = ref.symbol.asTerm
            match elems.get(sym):
            case None: elems.put(sym, pre)
            case (prefix: Type): if not (prefix =:= pre): elems.put(sym, pre :: prefix :: Nil)
            case (prefixes: List[Type]): if not prefixes.exists(_ =:= pre): elems.put(sym, pre :: prefixes)

    def ++=(that: TermRefSet): Unit = if not that.isEmpty: that.foreach(+=)

    def foreach[U](f: TermRef => U): Unit =
        def handle(sym: TermSymbol, prefixes: Type | List[Type]): Unit =
            match prefixes:
            case (prefix: Type): f(TermRef(prefix, sym))
            case (prefixes: List[Type]): prefixes.foreach(pre => f(TermRef(pre, sym)))

        elems.forEach(handle)

    # used only for debugging
    def showAsList: List[TermRef] =
        buffer = new mutable.ListBuffer[TermRef]
        foreach(tr => buffer += tr)
        buffer.toList

    override def toString = showAsList.toString

object TermRefSet:
    @sharable val empty =
        new TermRefSet(using NoContext):
            override def +=(ref: TermRef): Unit = raise UnsupportedOperationException("+=")
end TermRefSet
