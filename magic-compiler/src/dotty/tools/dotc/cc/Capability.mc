# package dotty.tools
# package dotc
# package cc
from .CaptureOps import ExceptCapability, FunctionOrMethod, MaybeCapability, OnlyCapability, ReadOnlyCapability, captureSet, ccState, derivesFromCapSet, derivesFromCapTrait, derivesFromCapability, inheritedClassifier, isAliasFun, isCaptureChecking, isClassifiedCapabilityClass, isTopClassifier, isTrackableRef, marksExistentialScope, stripCapturing, widenOwner
from .core import *
from .Types import *
from .Symbols import *
from .Contexts import *
from .Decorators import *
from .util import SimpleIdentitySet, MutableIdentitySet, EqHashMap
from .util.common import alwaysTrue
from scala.collection import mutable
from .CCState import *
from .Periods import NoRunId, RunId, RunWidth
from .StdNames import nme
from .CaptureSet import Refs, emptyRefs, VarState
from .Annotations import Annotation
from .Flags import *
from .config.Printers import capt
from .annotation import constructorOnly
from .ast import tpd
from .tpd import *
from .printing import Printer, Showable
from .printing.Texts import Text
from .reporting import Message, trace
from .NameOps import isImpureFunction
from .annotation.internal import sharable
from .collection import immutable

object Capabilities:
    """ Capabilities are members of capture sets. They partially overlap with types
        as shown in the trait hierarchy below.

        Capability --+-- RootCapabilty -----+-- GlobalCap  --------+-- GlobalAny
                     |                      |                      +-- GlobalFresh
                     |                      +-- LocalCap
                     |                      +-- ResultCap
                     |
                     +-- CoreCapability ----+-- ObjectCapability --+-- TermRef
                     |                      |                      +-- ThisType
                     |                      |                      +-- TermParamRef
                     |                      |
                     |                      +-- SetCapability -----+-- TypeRef
                     |                                             +-- TypeParamRef
                     |
                     +-- DerivedCapability -+-- Classified
                                            +-- ReadOnly
                                            +-- Maybe

        All CoreCapabilities are Types, or, more specifically instances of TypeProxy.
    """
    opaque type Validity = Int
    def validId(runId: RunId, iterId: Int): Validity = runId + (iterId << RunWidth)
    def currentId(using Context): Validity = validId(ctx.runId, ccState.iterationId)
    val invalid: Validity = validId(NoRunId, 0)
    @sharable private var nextRootId := 0

    # Per-capability caches, allocated on first use.
    private class CapabilityCaches:
        var myCaptureSet: CaptureSet | Null := None
        var captureSetValid: Validity := invalid
        var mySingletonCaptureSet: CaptureSet.Const | Null := None
        var myDerived: List[DerivedCapability] := Nil
        var myClassifiers: Classifiers := UnknownClassifier
        var classifiersValid: Validity := invalid
        # Recursion brake for `captureSetOfInfo`
        var computingInfo: Boolean := False

    trait RootCapability extends Capability:
        """ The base trait of all root capabilities"""
        open val rootId = nextRootId
        nextRootId += 1
        def descr(using Context): String

    trait CoreCapability extends TypeProxy, Capability:
        """ The base trait of all capabilities represented as types"""
        override open def toText(printer: Printer): Text = printer.toText(self)

    trait ObjectCapability extends CoreCapability
    trait SetCapability extends CoreCapability

    trait DerivedCapability extends Capability:
        def underlying: Capability

        def newLikeThis(c: Capability): DerivedCapability
        """ A new capability like this one but with `c` as underlying.
            @pre: `c` is of an acceptable type for this capabilitty class
        """

        open def derivedCapability(c: Capability): DerivedCapability =
            """ The same capability but with `c` as underlying.
                @pre: `c` is of an acceptable type for this capabilitty class
            """
            if c `eq` underlying: self else: newLikeThis(c)

    case class Maybe(underlying: Capability) extends DerivedCapability:
        """ If `x` is a capability, its maybe capability `x?`. `x?` stands for a capability
            `x` that might or might not be part of a capture set. We have `{} <: {x?} <: {x}`.
            Maybe capabilities cannot be propagated between sets. If `a <: b` and `a`
            acquires `x?` then `x` is propagated to `b` as a conservative approximation.

            Maybe capabilities should only arise for capture sets that appear in invariant
            position in their surrounding type. They are similar to TypeBounds types, but
            restricted to capture sets. For instance,

                Array[C^{x?}]

            should be morally equivalent to

                Array[_ >: C^{} <: C^{x}]

             but it has fewer issues with type inference.
        """
        def newLikeThis(c: Capability) = Maybe(c)

    case class ReadOnly(underlying: CoreCapability | RootCapability | Classified) extends DerivedCapability:
        """ The readonly capability `x.rd`. We have {x.rd} <: {x}.

            Read-only capabilities cannot wrap maybe capabilities.
        """
        def newLikeThis(c: Capability) = ReadOnly(c.asInstanceOf)

    case class Classified(underlying: CoreCapability | RootCapability, only: ClassSymbol, `except`: List[ClassSymbol]) extends DerivedCapability:
        """ A classified capability `x.only[O].except[E1]...except[En]`, in normal form.
            It stands for the parts of `x` that are classified as `only` but as none of
            the `except` classifiers. We have {x.only[O].except[...]} <: {x}.

            Invariants of a normalized node (established by `restrict`/`exclude`):
             - `only` is `AnyClass` if there is no `.only` restriction (the identity),
               `NothingClass` if the capability is known empty, otherwise a classifier class.
             - `except` is a canonical antichain (sorted, dominator-pruned, deduplicated) of
               classifiers strictly below `only`. If `only` is `NothingClass`, `except` is `Nil`.

            Classified capabilities cannot wrap maybe or read-only capabilities. We have
                (x?).only[O]  = (x.only[O])?
                (x.rd).only[O] = (x.only[O]).rd
            and likewise for `.except`. The case class constructor does NOT normalize;
            use `restrict`/`exclude` (or `mkClassified`) to build normalized nodes.
        """
        def newLikeThis(c: Capability) = Classified(c.asInstanceOf, only, `except`)

    def mkClassified(ref: CoreCapability | RootCapability, only: ClassSymbol, rawExcept: List[ClassSymbol])(using Context): CoreCapability | RootCapability | Classified =
        """ Build the normal form of `ref.only[only].except[rawExcept...]`:
             - collapse to empty (`only = NothingClass`) if `only` is empty or some exclusion
               covers the whole `only` subtree;
             - keep only exclusions strictly inside the `only` subtree (drop vacuous ones);
             - dominator-prune the exclusions to a maximal antichain and sort them canonically;
             - drop the wrapper entirely if it is the identity (`only = AnyClass`, no exclusions).
        """
        if only == defn.NothingClass or rawExcept.exists(e => only.isSubClass(e)):
            ref.cached(Classified(ref, defn.NothingClass, Nil))
        else:
            # Exclusions covering the whole `only` subtree were collapsed above; `inside` now
            # drops any unrelated to `only`, keeping those strictly below it.
            inside = rawExcept.filter(_.isSubClass(only)).distinct
            maximal = inside.filter(e => not inside.exists(o => (o `ne` e) and e.isSubClass(o)))
            canon = maximal.sortBy(_.fullName.toString)
            if only.isTopClassifier and canon.isEmpty: ref else: ref.cached(Classified(ref, only, canon))

    open class GlobalCap(open val fullName: String) extends RootCapability:
        """ A class for the global root capabilities referenced as `caps.any` and `caps.fresh`.
            They do not subsume other capabilities, except in arguments of `withCapAsRoot` calls.
        """
        open def descr(using Context) = s"the root capability {fullName}"
        override open val maybe = Maybe(self)
        override open val readOnly = ReadOnly(self)
        override open def restrict(cls: ClassSymbol)(using Context) = mkClassified(self, cls, Nil)

        override open def exclude(cls: ClassSymbol)(using Context) =
            mkClassified(self, defn.AnyClass, cls :: Nil)

        override open def singletonCaptureSet(using Context) = CaptureSet.universal
        override open def captureSetOfInfo(using Context) = singletonCaptureSet
        override open def transClassifiers(using Context) = Unclassified
        private[Capabilities] override def cached[C <: DerivedCapability](newRef: C): C = newRef
        override open def invalidateCaches() = ()

    @sharable object GlobalAny extends GlobalCap("caps.any")  # We override in GlobalCap all operations that access internal capability state
    """ The global root capability referenced as `caps.any`"""

    @sharable object GlobalFresh extends GlobalCap("caps.fresh")  # We override in GlobalCap all operations that access internal capability state
    """ The global root capability referenced as `caps.fresh`"""

    case class LocalCap(prefix: Type)(val owner: Symbol, val origin: Origin, origHidden: CaptureSet.HiddenSet | Null, val atInvariantPos: Boolean = False)(using @constructorOnly ctx: Context) extends RootCapability:
        """ The class of local roots named "any". These do subsume other capabilties in scope.
            They track with hidden sets which other capabilities were subsumed.
            Hidden sets are inspected by separation checking.
            @param owner   the owner of the context in which the LocalCap was created
            @param origin  an indication where and why the LocalCap was created, used
                           for diagnostics
            @param atInvariantPos  the LocalCap was created for a `caps.any` at an invariant
                           position; such roots are not adopted into closure parameter
                           types, see `localCapToGlobal`
        """
        val hiddenSet =
            if origHidden == None: CaptureSet.HiddenSet(owner, self: @unchecked) else: origHidden

        # fails initialization check without the @unchecked

        def derivedLocalCap(newPrefix: Type)(using Context): LocalCap =
            if newPrefix `eq` prefix: self
            else if newPrefix `eq` hiddenSet.owningCap.prefix: hiddenSet.owningCap
            else:
                hiddenSet.derivedCaps.getOrElseUpdate(
                    newPrefix,
                    LocalCap(newPrefix)(owner, origin, hiddenSet, atInvariantPos)
                )

        var skolems: immutable.Map[Symbol, TermRef] := immutable.Map.empty
        """ A map from context owners to skolem TermRefs that were created by ensurePath
            TypeMap's mapCapability.
        """

        #assert(rootId != 4, i"any $prefix, $origin, ${ctx.owner}")

        private[Capabilities] var isClassified := False
        """ Is this LocalCap (definitely) classified? If that's the case, the
            classifier cannot be changed anymore.
            We need to distinguish LocalCaps that can still be classified from
            ones that cannot. Once a LocalCap is part of a constant capture set,
            it gets classified by the type that prefixes the set and that classification
            cannot be changed anymore. But other LocalCaps are created as members of
            variable sets and then their classification status is open and can be
            constrained further.
        """

        override def equals(that: Any) =
            match that:
            case (that: LocalCap): self `eq` that
            case _: False

        def acceptsLevelOf(ref: Capability)(using Context): Boolean =
            """ Is this LocalCap at the right level to be able to subsume `ref`?"""
            match ref.core:
            case ResultCap(_) | (_: ParamRef): False
            case _:
                not ccConfig.useLocalCapLevels or CCState.collapseLocalCaps or ccOwner.isContainedIn(ref.levelOwner.widenOwner(skipModules = True))
                or classifier.derivesFrom(defn.Caps_Unscoped)

        def adoptClassifier(cls: ClassSymbol, freeze: Boolean)(using Context): Unit =
            """ Classify this LocalCap as `cls`, provided `isClassified` is still false.
                @param  freeze  Determines future `isClassified` state.
            """
            if not isClassified:
                hiddenSet.adoptClassifier(cls)
                if freeze: isClassified := True

        def ccOwnerStr(using Context): String =
            owner = ccOwner
            if owner.name == nme.SKOLEM: i"a new instance of {hiddenSet.owner}" else: owner.show

        def descr(using Context) =
            originStr =
                match origin:
                case Origin.InDecl(sym, _) if sym.exists: origin.explanation
                case _: i" created in {hiddenSet.owner.sanitizedDescription}{origin.explanation}"

            classifierStr =
                if not hiddenSet.classifier.isTopClassifier: i" classified as {hiddenSet.classifier.name}" else: ""

            i"a root capability{classifierStr}{originStr}"

    object LocalCap:
        def apply(owner: Symbol, prefix: Type, origin: Origin, atInvariantPos: Boolean)(using Context): LocalCap =
            new LocalCap(prefix)(owner, origin, None, atInvariantPos)

        def apply(owner: Symbol, prefix: Type, origin: Origin)(using Context): LocalCap =
            apply(owner, prefix, origin, atInvariantPos = False)

        def apply(owner: Symbol, origin: Origin)(using Context): LocalCap =
            apply(owner, owner.skipStrictValDef.thisType, origin)

        def apply(origin: Origin)(using Context): LocalCap = apply(ctx.owner, origin)

        def apply(origin: Origin, atInvariantPos: Boolean)(using Context): LocalCap =
            apply(ctx.owner, ctx.owner.skipStrictValDef.thisType, origin, atInvariantPos)

    case class ResultCap(binder: MethodicType) extends RootCapability:
        " A root capability associated with a function type. These are conceptually\n existentially quantified over the function's result type.\n @param  binder  The function type with which the capability is associated.\n                 It is a MethodicType since we also have ResultCaps that are\n                 associated with the ExprTypes of parameterless functions.\n                 Currently we never create results over PolyTypes since a PolyType\n                 used as a type (not a method info) is always followed by a MethodType.\nSetup:\n\n In the setup phase, `fresh` instances in the result of a dependent function type\n or method type such as `(x: T): C^{fresh}` are converted to `ResultCap(binder)` instances,\n where `binder` refers to the immediately enclosing method type.\n\n If one needs to refer to an outer method type as the binder instead, one can achieve that\n by using a type alias. For instance:\n\n     type F[X^] = (x: A) => C^{X}\n     () => F[{fresh}]\n\n With explicit quantification, this would be equivalent to\n\n     () => \\exists fresh. (x: A) => C^{fresh}\n\n The trick is that the argument `fresh` is bound before the `F` alias is expanded."
        private var myOrigin: RootCapability := GlobalAny
        private val variants: MutableIdentitySet[ResultCap] = new MutableIdentitySet

        def origin: RootCapability = myOrigin
        """ Every ResultCap capability has an origin. This is
             - A LocalCap capability `f`, if the current capability was created as a mirror
               of `f` in the ToResult map.
             - Another ResultCap capability `r`, if the current capability was created
               via a chain of `derivedResult` calls from an original ResultCap `r`
               (which was not created using `derivedResult`).
             - GlobalAny otherwise
        """

        def setOrigin(localCapOrigin: LocalCap | GlobalCap): {self} =
            """ Initialize origin of this capability to a LocalCap instance (or to GlobalCap
                if separation checks are turned off).
                @pre The capability's origin was not yet set.
            """
            assert(myOrigin.isInstanceOf[GlobalCap])
            myOrigin := localCapOrigin
            self

        def primaryResultCap: ResultCap =
            """ If the current capability was created via a chain of `derivedResult` calls
                from an original ResultCap `r`, that `r`. Otherwise `this`.
            """
            match origin:
            case (origin: ResultCap): origin
            case _: self

        def originalBinder: MethodicType = primaryResultCap.binder

        def derivedResult(binder1: MethodicType): ResultCap =
            """ A ResultCap with given `binder1` derived from this capability.
                This is typically done as a result of a SubstBinding map.
                ResultCaps so created are cached, so that for every pair
                of a ResultCap `r` and a binder `b`, there exists at most one ResultCap
                instance that is derived transitively from `r` and has binder `b`.
            """
            if binder1 `eq` binder: self
            else:
                primary = primaryResultCap
                match primary.variants.iterator.find(_.binder `eq` binder1):
                case Some(rcap): rcap
                case `None`:
                    rcap = ResultCap(binder1)
                    rcap.myOrigin := primary
                    primary.variants += rcap
                    rcap

        def descr(using Context) = i"a root capability associated with the result type of {binder}"
    end ResultCap

    trait Capability extends Showable:
        """ A trait for references in CaptureSets. These can be NamedTypes, ThisTypes or ParamRefs,
            as well as three kinds of derived capabilities: `Classified` (an `.only`/`.except`
            projection), `ReadOnly` (`.rd`), and `Maybe` (`?`).
            If a reference combines several of these they come with an order:
            `.only` first, `.except` next, `.rd` next, `?` last.
        """
        private var myCaches: CapabilityCaches | Null := None

        private def caches: CapabilityCaches =
            if myCaches == None: myCaches := CapabilityCaches()
            myCaches.nn

        private[Capabilities] def cached[C <: DerivedCapability](newRef: C): C =
            def recur(refs: List[DerivedCapability]): C =
                match refs:
                case ref :: refs1:
                    exists =
                        match ref:
                        case Classified(_, only, _ as `except`):
                            match newRef:
                            case Classified(_, newOnly, newExcept): only == newOnly and `except` == newExcept
                            case _: False
                        case _: ref.getClass == newRef.getClass

                    if exists: ref.asInstanceOf[C] else: recur(refs1)
                case Nil:
                    caches.myDerived := newRef :: caches.myDerived
                    newRef

            recur(caches.myDerived)

        open def maybe: Maybe =
            match self:
            case (_self_ : Maybe): _self_
            case _: cached(Maybe(self))

        open def readOnly: ReadOnly | Maybe =
            match self:
            case Maybe(ref1): Maybe(ref1.readOnly)
            case (_self_ : ReadOnly): _self_
            case (_self_ : (CoreCapability | RootCapability | Classified)): cached(ReadOnly(_self_))

        open def restrict(cls: ClassSymbol)(using Context): Capability =
            """ The restricted version `this.only[cls]` of this capability, which stands
                for the parts of this capability that are classified as `cls` or a subclass.
                `cls == AnyClass` is the identity.
            """
            if cls.isTopClassifier: self
            else:
                match self:
                case Maybe(ref1): Maybe(ref1.restrict(cls))
                case ReadOnly(ref1):
                    ReadOnly(ref1.restrict(cls).asInstanceOf[CoreCapability | RootCapability | Classified])
                case Classified(ref1, only, _ as `except`): mkClassified(ref1, leastClassifier(only, cls), `except`)
                case (_self_ : (CoreCapability | RootCapability)): mkClassified(_self_, cls, Nil)

        open def exclude(cls: ClassSymbol)(using Context): Capability =
            """ The excluded version `this.except[cls]` of this capability, which stands
                for the parts of this capability that are not classified as `cls` or a
                subclass of `cls`.
            """
            match self:
            case Maybe(ref1): Maybe(ref1.exclude(cls))
            case ReadOnly(ref1):
                ReadOnly(ref1.exclude(cls).asInstanceOf[CoreCapability | RootCapability | Classified])
            case Classified(ref1, only, _ as `except`): mkClassified(ref1, only, `except` :+ cls)
            case (_self_ : (CoreCapability | RootCapability)): mkClassified(_self_, defn.AnyClass, cls :: Nil)

        def remainderAfter(that: Classified)(using Context): List[Capability] =
            " The parts of this capability that are not covered by `that`, a projection\n `b.only[O].except[E1, ..., En]` of the same underlying capability `b`. Since\n\n     A \\ (O \\ (E1 | ... | En))  =  (A \\ O) | (A & E1) | ... | (A & En)\n\n these are `this.except[O]` and each `this.only[Ei]`, minus the empty ones.\n Classifiers form a tree, so the pieces are disjoint."
            (exclude(that.only) :: that.`except`.map(restrict(_))).filterNot(_.isEmptyProjection)

        def isEmptyProjection(using Context): Boolean =
            """ Is this a projection that normalized to empty, possibly under `.rd` or `?`?"""
            match stripMaybe.stripReadOnly:
            case Classified(_, only, _): only == defn.NothingClass
            case _: False

        def isProjectionDisjointFrom(cls: ClassSymbol)(using Context): Boolean =
            """ Does the projection of this capability, possibly under `.rd` or `?`, by itself
                remove every part classified as `cls`? The same as `restrict(cls).isEmptyProjection`,
                without building the restricted capability. Like `isEmptyProjection`, this does not
                look at the classifiers of the underlying capability.
            """
            match stripMaybe.stripReadOnly:
            case Classified(_, only, _ as `except`):
                least = leastClassifier(only, cls)
                least == defn.NothingClass or `except`.exists(e => least.isSubClass(e))
            case _: cls == defn.NothingClass

        def isMaybe(using Context): Boolean = self `ne` stripMaybe
        """ Is this a maybe reference of the form `x?`?"""

        def isReadOnly(using Context): Boolean =
            """ Is this a read-only reference of the form `x.rd` or `x.rd?` or a
                capture set variable with only read-ony references in its upper bound?
            """
            match self:
            case (tp: SetCapability): tp.captureSetOfInfo.isReadOnly
            case _: self `ne` stripReadOnly

        def classifier(using Context): Symbol =
            """ The classifier, either given in an explicit `.only` or assumed for a
                LocalCap. AnyRef for unclassified LocalCaps. Otherwise NoSymbol if no
                classifier is given.
            """
            match self:
            case Classified(ref1, only, _): if only.isTopClassifier: ref1.classifier else: only
            case ReadOnly(ref1): ref1.classifier
            case Maybe(ref1): ref1.classifier
            case (_self_ : LocalCap): _self_.hiddenSet.classifier
            case (_self_ : ResultCap): _self_.origin.classifier
            case _: NoSymbol

        def stripMaybe(using Context): Capability =
            match self:
            case Maybe(ref1): ref1
            case _: self

        def stripReadOnly(using Context): Capability =
            match self:
            case ReadOnly(ref1): ref1
            case Maybe(ref1): ref1.stripReadOnly.maybe
            case _: self

        def stripRestricted(cls: ClassSymbol)(using Context): Capability =
            """ Drop restrictions with class `cls` or a superclass of `cls`,
                keeping exclusions in place.
            """
            match self:
            case Classified(ref1, only, _ as `except`):
                if not only.isTopClassifier and cls.isSubClass(only): mkClassified(ref1, defn.AnyClass, `except`)
                else: self
            case ReadOnly(ref1): ref1.stripRestricted(cls).readOnly
            case Maybe(ref1): ref1.stripRestricted(cls).maybe
            case _: self

        def stripRestricted(using Context): Capability = stripRestricted(defn.NothingClass)

        def stripExcluded(cls: ClassSymbol)(using Context): Capability =
            """ Drop exclusions with classes that are subclasses of `cls`,
                keeping restrictions in place.
            """
            match self:
            case Classified(ref1, only, _ as `except`):
                kept = `except`.filterNot(e => e.isSubClass(cls))
                if kept.length == `except`.length: self else: mkClassified(ref1, only, kept)
            case ReadOnly(ref1): ref1.stripExcluded(cls).readOnly
            case Maybe(ref1): ref1.stripExcluded(cls).maybe
            case _: self

        def stripExcluded(using Context): Capability = stripExcluded(defn.AnyClass)

        def isTerminalCapability(using Context): Boolean =
            """ Is this reference a root capability or a derived version of one?
                These capabilities have themselves as their captureSetOfInfo.
            """
            core.isInstanceOf[RootCapability]

        def isTracked(using Context): Boolean =
            """ Is the reference tracked? This is true if it can be tracked and the capture
                set of the underlying type is not always empty. Also excluded are references
                that come from source files that were not capture checked and that have
                `Fluid` capture sets.
            """
            match self.core:
            case (_: RootCapability): True
            case (tp: CoreCapability):
                tp.isTrackableRef and:
                    cs = captureSetOfInfo
                    not cs.isAlwaysEmpty and cs != CaptureSet.Fluid

        def isExclusive(required: Boolean = False)(using Context): Boolean =
            """ An exclusive capability is a capability that derives
                indirectly from a maximal capability without going through
                a read-only capability or a capability classified as SharedCapability first.
                @param required  if true, exclusivity can be obtained by setting the mutability
                                 status of some capture set variable from Ignored to Writer.
            """
            not isReadOnly and not classifier.derivesFrom(defn.Caps_SharedCapability)
            and (isTerminalCapability or captureSetOfInfo.isExclusive(required))

        def maybeExclusive(using Context): Boolean =
            """ Similar to isExlusive, but also includes capabilties with capture
                set variables in their info whose status is still open.
            """
            not isReadOnly and (isTerminalCapability or captureSetOfInfo.maybeExclusive)

        def isWellformed(using Context): Boolean =
            match self:
            case (_self_ : CoreCapability): _self_.isTrackableRef
            case _: True

        def isLocalMutable(using Context): Boolean =
            """ Under separation checking: Is this a mutable var owned by a term that is
                not annotated with @untrackedCaptures? Such mutable variables need to be
                tracked as capabilities. Since mutable variables are not trackable, we do
                this by adding a varMirror symbol to such variables which represents the capability.
            """
            match self:
            case TermRef(NoPrefix, _) as tp:
                ccConfig.strictMutability and tp.symbol.isMutableVar
                and not tp.symbol.hasAnnotation(defn.UntrackedCapturesAnnot)
            case _: False

        def core: CoreCapability | RootCapability =
            """ The non-derived capability underlying this capability"""
            match self:
            case (_self_ : (CoreCapability | RootCapability)): _self_
            case (_self_ : DerivedCapability): _self_.underlying.core

        def coreType: CoreCapability | {NoType} =
            """ The type underlying this capability, NoType for root capabilities"""
            match core:
            case (c: CoreCapability): c
            case _: NoType

        def pathRoot(using Context): Capability =
            """ The first element of this path type, skipping selections
                and qualifiers. Note that class parameter references are of
                the form this.C but their pathroot is still this.C, not this.
            """
            match self:
            case LocalCap(pre: Capability): pre.pathRoot
            case (_: RootCapability): self
            case (_self_ : DerivedCapability): _self_.underlying.pathRoot
            case (_self_ : CoreCapability):
                match _self_.dealias:
                case (tp1: (TermRef | TypeRef)):
                    #[ can't use NamedType here since it is not a capability ]# if tp1.symbol.maybeOwner.isClass and not tp1.symbol.`is`(TypeParam):
                        match tp1.prefix:
                        case (pre: ObjectCapability) if pre.refersToPackage: tp1
                        case (pre: Capability): pre.pathRoot
                        case _: tp1
                    else: tp1
                case (tp1: CoreCapability): tp1
                case _: _self_

        def pathOwner(using Context): Symbol =
            """ The logical owner of the root of this class:
                 - If this path starts with `C.this`, the class `C`.
                 - If it starts with a reference `r`, `r`'s owner.
                 - If it starts with caps.any, the `scala.caps` package class.
                 - If it starts with a LocalCap instance, its owner.
                 - If it starts with a ParamRef or a ResultCap, NoSymbol.
            """
            match pathRoot:
            case (tp1: ThisType): tp1.cls
            case (tp1: TermRef) if tp1.symbol.`is`(Module): tp1.symbol.moduleClass
            case (tp1: NamedType): tp1.symbol.owner
            case (_: GlobalCap): defn.CapsModule.moduleClass
            case (tp1: LocalCap): tp1.ccOwner
            case _: NoSymbol

        def paramPathRoot(using Context): Type =
            match core:
            case (tp1: NamedType):
                match tp1.prefix:
                case (_: ThisType) | NoPrefix:
                    if tp1.symbol.`is`(Param) or tp1.symbol.`is`(ParamAccessor): tp1 else: NoType
                case (prefix: CoreCapability): prefix.paramPathRoot
                case _: NoType
            case (tp1: ParamRef): tp1
            case _: NoType

        def isParamPath(using Context): Boolean = paramPathRoot.exists

        private def computeOwner(mapUnscoped: Boolean)(using Context): Symbol =
            """ Compute ccOwner or (part of level owner).
                @param mapUnscoped  if true, return the enclosing toplevel class for LocalCaps
                                    classified as Unscoped that don't have a prefix
            """
            match self:
            case (_self_ : ThisType): _self_.cls
            case TermRef(prefix: Capability, _): prefix.computeOwner(mapUnscoped)
            case (_self_ : NamedType): _self_.symbol
            case (_self_ : DerivedCapability): _self_.underlying.computeOwner(mapUnscoped)
            case (_self_ : LocalCap):
                setOwner = _self_.hiddenSet.owner
                match _self_.prefix:
                case (prefix: ThisType) if setOwner.isTerm and setOwner.owner == prefix.cls: setOwner
                case (prefix: Capability): prefix.computeOwner(mapUnscoped)
                case NoPrefix if mapUnscoped and classifier.derivesFrom(defn.Caps_Unscoped):  # fallback needed if ctx.owner is a toplevel module val
                    ctx.owner.topLevelClass.orElse:
                        assert(ctx.owner.`is`(ModuleVal))
                        ctx.owner
                case _: setOwner
            case _ #[ : GlobalCap | ResultCap | ParamRef ]#: NoSymbol

        def ccOwner(using Context): Symbol = computeOwner(mapUnscoped = False)

        def levelOwner(using Context): Symbol =
            """ The symbol that represents the level closest-enclosing ccOwner.
                Symbols representing levels are
                 - class symbols
                 - method symbols, but not accessors or constructors
                For Unscoped LocalCaps the level owner is the top-level class.
            """
            computeOwner(mapUnscoped = True).widenOwner(skipModules = False)

        def visibility(using Context): Symbol =
            vis = computeOwner(mapUnscoped = True)
            match self:
            case (_self_ : LocalCap): vis.widenOwner(skipModules = False)
            case _: if vis.`is`(Param): vis.owner else: vis

        open def derivesFromCapTrait(cls: ClassSymbol)(using Context): Boolean =
            """ Tests whether the capability derives from capability class `cls`."""
            match self:
            case (_self_ : DerivedCapability): _self_.underlying.derivesFromCapTrait(cls)
            case (_self_ : CoreCapability): _self_.superType.derivesFromCapTrait(cls)
            case _: False

        open def singletonCaptureSet(using Context): CaptureSet.Const =
            """ The capture set consisting of exactly this reference"""
            initialize(caches.mySingletonCaptureSet, caches.mySingletonCaptureSet := _, CaptureSet(self))

        open def captureSetOfInfo(using Context): CaptureSet =
            """ The capture set of the type underlying this reference"""
            if caches.captureSetValid == currentId: caches.myCaptureSet.nn
            else if caches.computingInfo: CaptureSet.empty
            else:
                caches.computingInfo := True

                computed =
                    try: CaptureSet.ofInfo(self)
                    finally: caches.computingInfo := False

                def isProvisional =
                    match self.core:
                    case (core: TypeProxy): not core.underlying.exists or core.underlying.isProvisional
                    case _: False

                if not ccConfig.cacheCaptureSetOfInfo or not isCaptureChecking or ctx.mode.`is`(Mode.IgnoreCaptures) or isProvisional:
                    caches.myCaptureSet := None
                else:
                    caches.myCaptureSet := computed
                    caches.captureSetValid := currentId
                computed

        open def hiddenSet(using Context): Refs = computeHiddenSet(identity)
        """ The elements hidden by this capability, if this is a LocalCap
            or a derived version of one. Read-only status and restrictions
            are transferred from the capability to its hidden set.
        """

        open def computeHiddenSet(f: Refs => Refs)(using Context): Refs =
            """ Compute result based on hidden set of this capability.
                Restrictions and read-only status transfer from the capability to its
                hidden set.
                @param  f   a function that gets applied to all detected hidden sets
            """
            match self:
            case (_self_ : LocalCap): f(_self_.hiddenSet.elems)
            case Classified(elem1, only, _ as `except`):
                elem1.computeHiddenSet(f).map(r => `except`.foldLeft(r.restrict(only))(_.exclude(_)))
            case ReadOnly(elem1): elem1.computeHiddenSet(f).map(_.readOnly)
            case _: emptyRefs

        open def transClassifiers(using Context): Classifiers =
            """ A sound upper bound of the classifier classes all parts of this capability
                derive from (following `captureSetOfInfo`). One of, per the `Classifiers` enum:
                `ClassifiedAs(cs)` (each part derives from some class in `cs`), `Unclassified`
                (a part has no known classifier), `UnknownClassifier` (an unsolved capture-set var).
                Exclusions are transparent: `x.except[E]` has the same classifiers as `x`.
            """
            def toClassifiers(cls: ClassSymbol): Classifiers =
                if cls.isTopClassifier: Unclassified else: ClassifiedAs(cls :: Nil)

            if caches.classifiersValid != currentId:
                caches.myClassifiers :=
                    match self:
                    case (_self_ : LocalCap): toClassifiers(_self_.hiddenSet.classifier)
                    case (_self_ : RootCapability): Unclassified
                    case Classified(ref1, only, _):
                        # An exclusion only removes capabilities, so the transitive classifiers
                        # of the restricted underlying capability remain a sound upper bound.
                        if only.isTopClassifier: ref1.transClassifiers
                        else if only == defn.NothingClass: ClassifiedAs(Nil)
                        else: ClassifiedAs(only :: Nil)
                    case ReadOnly(ref1): ref1.transClassifiers
                    case Maybe(ref1): ref1.transClassifiers
                    case (_self_ : CoreCapability):
                        if _self_.derivesFromCapability: toClassifiers(_self_.inheritedClassifier)
                        else if caches.computingInfo:
                            # We are inside the computation of `captureSetOfInfo`, which reports the
                            # empty set in that case. That must not be taken as having no parts.
                            UnknownClassifier
                        else: captureSetOfInfo.transClassifiers
                if caches.myClassifiers != UnknownClassifier: caches.classifiersValid := currentId
            caches.myClassifiers
        end transClassifiers

        open def tryClassifyAs(cls: ClassSymbol)(using Context): Boolean =
            """ May this capability be admitted into a capture set classified as `cls`? The
                classifier gate for adding an element to a classified variable. Permissive:
                roots fit anywhere, a `.only[O]` fits iff `O <: cls`.
            """
            cls.isTopClassifier
            or self.matchWith:
                case (_self_ : LocalCap):
                    if _self_.isClassified: _self_.hiddenSet.classifier.derivesFrom(cls)
                    else: _self_.hiddenSet.tryClassifyAs(cls)
                case (_self_ : RootCapability): True
                case Classified(ref1, only, _): if only.isTopClassifier: ref1.tryClassifyAs(cls) else: only.isSubClass(cls)
                case ReadOnly(ref1): ref1.tryClassifyAs(cls)
                case Maybe(ref1): ref1.tryClassifyAs(cls)
                case (_self_ : TermRef) if _self_.symbol.`is`(Case) and ccState.ignoreClassifiers: True
                case (_self_ : CoreCapability): if _self_.derivesFromCapability: _self_.derivesFrom(cls) else: captureSetOfInfo.tryClassifyAs(cls)

        # Ignores exclusions: sound but loose. `CaptureSet.accountsFor` takes exclusions
        # into account when it splits a capability across several projections.
        open def isKnownClassifiedAs(cls: ClassSymbol)(using Context): Boolean =
            """ Is every part of this capability provably classified as `cls` or a subclass?"""
            match transClassifiers:
            case ClassifiedAs(cs): cs.forall(_.isSubClass(cls))
            case _: False

        open def isKnownDisjointFrom(cls: ClassSymbol)(using Context): Boolean =
            """ Is this capability provably free of any parts classified under `cls`?
                True if all its classifiers are on branches unrelated to `cls`, or an exclusion
                already removed the `cls` subtree. Unlike `transClassifiers`, this looks at
                exclusions everywhere along `captureSetOfInfo`.
            """
            match self:
            case (_self_ : LocalCap):
                if _self_.isClassified: leastClassifier(_self_.hiddenSet.classifier, cls) == defn.NothingClass
                else: _self_.hiddenSet.isKnownDisjointFrom(cls)
            case (_self_ : RootCapability): False
            case Classified(ref1, _, _): isProjectionDisjointFrom(cls) or ref1.isKnownDisjointFrom(cls)
            case ReadOnly(ref1): ref1.isKnownDisjointFrom(cls)
            case Maybe(ref1): ref1.isKnownDisjointFrom(cls)
            case (_self_ : CoreCapability):
                leastClassifier(_self_.inheritedClassifier, cls) == defn.NothingClass
                or captureSetOfInfo.isKnownDisjointFrom(cls)

        open def isKnownEmpty(using Context): Boolean =
            """ Is this capability provably the empty capture set?"""
            match self:
            case Classified(ref1, only, _):
                # empty if the projection removes every classifier of the underlying capability
                only == defn.NothingClass or:
                    match ref1.transClassifiers:
                    case ClassifiedAs(cs): cs.forall(isProjectionDisjointFrom(_))
                    case _: False
                or ref1.isKnownEmpty
            case ReadOnly(ref1): ref1.isKnownEmpty
            case Maybe(ref1): ref1.isKnownEmpty
            case (_: RootCapability): False
            case (_: ObjectCapability) if ccState.isSepCheck: captureSetOfInfo.dropEmpties().elems.isEmpty
            case _: False

        open def invalidateCaches() =
            caches.captureSetValid := invalid
            caches.classifiersValid := invalid

        def subsumes(y: Capability)(using ctx: Context)(using vs: VarState = VarState.Separate): Boolean =
            "  x subsumes x\n  x =:= y       ==>  x subsumes y\n  x subsumes y  ==>  x subsumes y.f\n  x subsumes y  ==>  x subsumes y?\n  x subsumes y  ==>  x? subsumes y?\n  x subsumes y  ==>  x subsumes y.rd\n  x subsumes y, y classified as O, y disjoint from each Ei  ==>  x.only[O].except[Ei..] subsumes y\n  x subsumes y  ==>  x subsumes y.only[O].except[Ei..]\n  x: x1.type /\\ x1 subsumes y  ==>  x subsumes y\n  X = CapSet^cx, exists rx in cx, rx subsumes y     ==>  X subsumes y\n  Y = CapSet^cy, forall ry in cy, x subsumes ry     ==>  x subsumes Y\n  X: CapSet^c1...CapSet^c2, (CapSet^c1) subsumes y  ==>  X subsumes y\n  Y: CapSet^c1...CapSet^c2, x subsumes (CapSet^c2)  ==>  x subsumes Y\n  Contains[X, y]  ==>  X subsumes y"
            def subsumingRefs(x: Type | Capability, y: Type | Capability): Boolean =
                """ Are `x` and `y` capabilities such that x subsumes y?"""
                match x:
                case (x: Capability):
                    match y:
                    case (y: Capability): x.subsumes(y)
                    case _: False
                case _: False

            def viaInfo(info: Type)(test: Type => Boolean): Boolean =
                """ Perform `test` on all object capabilities in `info`"""
                match info.dealias:
                case (info: ObjectCapability): test(info)
                case CapturingType(parent, _): viaInfo(parent)(test)
                case (info: AndType): viaInfo(info.tp1)(test) or viaInfo(info.tp2)(test)
                case (info: OrType): viaInfo(info.tp1)(test) and viaInfo(info.tp2)(test)
                case _: False

            # if vs is open, we should add new elements to the set containing `this`
            # instead of adding them to the hidden set of of `this`.
            printOnAssertionError(i"error while subsumes {self} >> {y}")((self `eq` y)) or maxSubsumes(y, canAddHidden = not vs.isOpen) or y.matchWith:
                case (y: TermRef):
                    y.prefix.matchWith:
                        case (ypre: Capability):
                            self.subsumes(ypre) or self.matchWith:
                                case TermRef(xpre: Capability, _) as x if x.symbol == y.symbol:
                                    # To show `{x.f} <:< {y.f}`, it is important to prove `x` and `y`
                                    # are equvalent, which means `x =:= y` in terms of subtyping,
                                    # not just `{x} =:= {y}` in terms of subcapturing.
                                    # It is possible to construct two singleton types `x` and `y`,
                                    # which subsume each other, but are not equal references.
                                    # See `tests/neg-custom-args/captures/path-prefix.scala` for example.
                                    withMode(Mode.IgnoreCaptures)(TypeComparer.isSameRef(xpre, ypre))
                                case _: False
                        case _: False
                    or viaInfo(y.info)(subsumingRefs(self, _))
                case Maybe(y1): self.stripMaybe.subsumes(y1)
                case ReadOnly(y1): self.stripReadOnly.subsumes(y1)
                case Classified(y1, only, _ as `except`): `except`.foldLeft(self)((c, e) => c.stripExcluded(e)).stripRestricted(only).subsumes(y1)
                case (y: TypeRef) if y.derivesFromCapSet:
                    # The upper and lower bounds don't have to be in the form of `CapSet^{...}`.
                    # They can be other capture set variables, which are bounded by `CapSet`,
                    # like `def test[X^, Y^, Z >: X <: Y]`.
                    match y.info:
                    case TypeBounds(_, CapturingType(parent, refs) as hi): refs.elems.forall(self.subsumes)
                    case TypeBounds(_, hi: Capability): self.subsumes(hi)
                    case _: y.captureSetOfInfo.elems.forall(self.subsumes)
                case (y: ThisType) if y.cls.`is`(Module): self.subsumes(y.cls.sourceModule.termRef)
                case _: False
            or self.matchWith:
                case Classified(x1, only, _ as `except`):
                    (only.isTopClassifier or y.isKnownClassifiedAs(only)) and `except`.forall(e => y.isKnownDisjointFrom(e))
                    and x1.subsumes(y)
                case (x: TermRef): viaInfo(x.info)(subsumingRefs(_, y))
                case (x: TypeRef) if assumedContainsOf(x).contains(y): True
                case (x: TypeRef) if x.derivesFromCapSet:
                    match x.info:
                    case TypeBounds(CapturingType(_, lorefs), _): lorefs.elems.exists(_.subsumes(y))
                    case TypeBounds(lo: Capability, _): lo.subsumes(y)
                    case _: x.captureSetOfInfo.elems.exists(_.subsumes(y))
                case (x: ThisType) if x.cls.`is`(Module): x.cls.sourceModule.termRef.subsumes(y)
                case _: False
        end subsumes

        open def maxSubsumes(y: Capability, canAddHidden: Boolean)(using ctx: Context)(using vs: VarState = VarState.Separate): Boolean =
            """ This is a maximal capability that subsumes `y` in given context and VarState.
                @param canAddHidden  If true we allow maximal capabilities to subsume all other capabilities.
                                     We add those capabilities to the hidden set if this is a LocalCap instance.
                                     If false we only accept `y` elements that are already in the
                                     hidden set of this LocalCap instance. The idea is that in a VarState that
                                     accepts additions we first run `maxSubsumes` with `canAddHidden = false`
                                     so that new variables get added to the sets. If that fails, we run
                                     the test again with canAddHidden = true as a last effort before we
                                     fail a comparison.
            """
            (self `eq` y) or self.matchWith:
                case (x: LocalCap):
                    def classifierOK =
                        if y.tryClassifyAs(x.hiddenSet.classifier): True
                        else:
                            capt.println(i"{y} cannot be classified as {x}")
                            False

                    def prefixAllowsAddHidden: Boolean =
                        CCState.collapseLocalCaps or x.prefix.matchWith:
                            case NoPrefix: True
                            case (pre: ThisType): x.ccOwner.isContainedIn(pre.cls)
                            case pre:
                                capt.println(i"LocalCap not open {x}, {x.rootId}, {pre}, {x.ccOwner.skipStrictValDef.thisType}")
                                False

                    vs.ifNotSeen(self)(x.hiddenSet.elems.exists(_.subsumes(y))) or x.coversLocalCap(y)
                    or x.acceptsLevelOf(y) and classifierOK and canAddHidden and prefixAllowsAddHidden and vs.addHidden(x.hiddenSet, y)
                case (x: ResultCap):
                    match y:
                    case (y: ResultCap): vs.unify(x, y)
                    case _: y.derivesFromCapTrait(defn.Caps_SharedCapability)
                case (_: GlobalCap):
                    def globalCapSubsumes = canAddHidden and vs != VarState.HardSeparate and CCState.globalCapIsRoot
                    match y:
                    case (_: GlobalCap): self `eq` y
                    case (_: ResultCap): False
                    case (_: LocalCap) if CCState.collapseLocalCaps or globalCapSubsumes: True
                    case _: globalCapSubsumes
                # also had: || y.derivesFromCapTrait(defn.Caps_SharedCapability)
                # but this fails i25863a.scala, i.e compilers without errors where there should be
                case Classified(x1, only, _ as `except`):
                    (only.isTopClassifier or y.isKnownClassifiedAs(only)) and `except`.forall(e => y.isKnownDisjointFrom(e))
                    and x1.maxSubsumes(y, canAddHidden)
                case _:
                    match y:
                    case ReadOnly(y1): self.stripReadOnly.maxSubsumes(y1, canAddHidden)
                    case Classified(y1, only, _ as `except`):
                        `except`.foldLeft(self)((c, e) => c.stripExcluded(e)).stripRestricted(only).maxSubsumes(
                            y1,
                            canAddHidden
                        )
                    case _: False

        def covers(y: Capability)(using Context): Boolean =
            """ `x covers y` if we should retain `y` when computing the overlap of
                two footprints which have `x` respectively `y` as elements.
                We assume that .rd have already been stripped on both sides.
                We have:

                 x covers x
                 x covers y  ==>  x covers y.f
                 x covers y  ==>  x* covers y*, x? covers y?
                 x covers y  ==>  <any hiding x> covers y
                 x covers y  ==>  x.only[C] covers y, x covers y.only[C]
                 x covers y  ==>  x.except[C] covers y, x covers y.except[C]

                 TODO what other clauses from subsumes do we need to port here?
                 The last two clauses are a conservative over-approximation: basically, we can't achieve
                 separation by having different classifiers for now. It would be good to
                 have a test that would expect such separation, then we can try to refine
                 the clause to make the test pass.
            """
            val seen: util.EqHashSet[LocalCap] = new util.EqHashSet

            def recur(x: Capability, y: Capability): Boolean =
                (x `eq` y) or y.matchWith:
                    case TermRef(ypre: Capability, _) as y: recur(x, ypre)
                    case Maybe(y1):
                        match x:
                        case Maybe(x1): recur(x1, y1)
                        case _: False
                    case Classified(y1, _, _): recur(x, y1)
                    case _: False
                or x.matchWith:
                    case (x: LocalCap):
                        if x.coversLocalCap(y): True
                        else if not seen.contains(x):
                            seen.add(x)
                            x.hiddenSet.exists(recur(_, y))
                        else: False
                    case Classified(x1, _, _): recur(x1, y)
                    case _: False

            recur(self, y)
        end covers

        def coversLocalCap(y: Capability)(using Context): Boolean =
            """ `x eq y` or `x` is a LocalCap, `y` is a LocalCap with prefix
                `p`, and there is a prefix of `p` that contains `x` in its
                capture set.
            """
            (self `eq` y) or self.matchWith:
                case (x: LocalCap):
                    match y:
                    case (y: LocalCap):
                        match x.origin:
                        case Origin.InDecl(sym, _):
                            def occursInPrefix(pre: Type): Boolean =
                                match pre:
                                case TermRef(pre1, _) as pre:
                                    pre.symbol == sym and pre.info.captureSet.elems.contains(x) or occursInPrefix(pre1)
                                case _: False

                            occursInPrefix(y.prefix)
                        case _: False
                    case _: False
                case _: False

        open def assumedContainsOf(x: TypeRef)(using Context): SimpleIdentitySet[Capability] =
            CaptureSet.assumedContains.getOrElse(x, SimpleIdentitySet.empty)

        open def toType(using Context): Type =
            """ The type representing this capability.
                Note this method does not distinguish different `RootCapability` instances,
                and should only be used for printing or phases not related to CC.
            """
            match self:
            case (c: RootCapability): defn.Caps_any.termRef
            case (c: CoreCapability): c
            case (c: DerivedCapability):
                c1 = c.underlying.toType
                match c:
                case (_: ReadOnly): ReadOnlyCapability(c1)
                case Classified(_, only, _ as `except`):
                    t0 = if only.isTopClassifier: c1 else: OnlyCapability(c1, only)
                    `except`.foldLeft(t0)((t, e) => ExceptCapability(t, e))
                case (_: Maybe): MaybeCapability(c1)
                case _: c1

        open def showAsCapability(using Context) = i"{ctx.printer.toTextCapability(self).show}"
        open def toText(printer: Printer): Text = printer.toTextCapability(self)
    end Capability

    enum Classifiers:
        """ Result type of `transClassifiers`. Interprete as follows:
              UnknownClassifier: No list could be computed since some capture sets
                                 are still unsolved variables
              Unclassified     : No set exists since some parts of tcs are not classified
              ClassifiedAs(clss: All parts of tcss are classified with classes in clss
        """
        derive CanEqual
        case UnknownClassifier
        case Unclassified
        case ClassifiedAs(clss: List[ClassSymbol])

    from Classifiers export UnknownClassifier, Unclassified, ClassifiedAs

    def leastClassifier(cls1: ClassSymbol, cls2: ClassSymbol)(using Context): ClassSymbol =
        """ The least classifier between `cls1` and `cls2`, which are either
            AnyClass, NothingClass, or a class directly extending caps.Classifier.
            @return if one of cls1, cls2 is a subclass of the other, the subclass
                    otherwise NothingClass (which is a subclass of all classes)
        """
        if cls1.isSubClass(cls2): cls1
        else if cls2.isSubClass(cls1): cls2
        else: defn.NothingClass

    def greatestClassifier(cls1: ClassSymbol, cls2: ClassSymbol)(using Context): ClassSymbol =
        """ The least classifier that both `cls1` and `cls2` extend, or `AnyClass`,
            if `cls1` and `cls2` don't have a common ancestor classifier. It is
            assumed that each of `cls1` and `cls2` is either a classifier class or
            is equal to AnyClass.
        """
        if cls1.isSubClass(cls2): cls2
        else if cls2.isSubClass(cls1): cls1
        else:
            cls1.classDenot.baseClasses.find(bc1 => bc1.isClassifiedCapabilityClass and cls2.isSubClass(bc1)).getOrElse:
                defn.AnyClass

    def dominators(cs1: List[ClassSymbol], cs2: List[ClassSymbol])(using Context): List[ClassSymbol] =
        """ The smallest list D of class symbols in cs1 and cs2 such that
            every class symbol in cs1 and cs2 is a subclass of a class symbol in D
        """
        # Drop classes that subclass classes of the other set
        # @param proper  If true, only drop proper subclasses of a class of the other set
        def filterSub(cs1: List[ClassSymbol], cs2: List[ClassSymbol], proper: Boolean) =
            cs1.filter(cls1 => not cs2.exists(cls2 => cls1.isSubClass(cls2) and (not proper or cls1 != cls2)))

        filterSub(cs1, cs2, proper = True) ++ filterSub(cs2, cs1, proper = False)

    def joinClassifiers(cs1: Classifiers, cs2: Classifiers)(using Context): Classifiers =
        match (cs1, cs2):
        case (Unclassified, _) | (_, Unclassified): Unclassified
        case (UnknownClassifier, _) | (_, UnknownClassifier): UnknownClassifier
        case (ClassifiedAs(cs1), ClassifiedAs(cs2)): ClassifiedAs(dominators(cs1, cs2))

    enum Origin:
        """ The place of - and cause for - creating a LocalCap capability. Used for
            error diagnostics
        """
        derive CanEqual
        case InDecl(sym: Symbol, fields: List[Symbol] = Nil)
        case TypeArg(tp: Type)
        case UnsafeAssumePure
        case Formal(pref: ParamRef, app: tpd.Apply)
        case ResultInstance(result: ResultCap, methType: Type, tree: Tree = EmptyTree)
        case UnapplyInstance(info: MethodType)
        case LocalInstance(restpe: Type)
        case NewInstance(tp: Type, fields: List[Symbol])
        case LambdaExpected(respt: Type)
        case LambdaActual(restp: Type)
        case OverriddenType(member: Symbol)
        case DeepCS(ref: TypeRef)
        case Parameter(param: Symbol)
        case Unknown

        def contributingFields: List[Symbol] =
            match self:
            case InDecl(sym, fields): fields
            case NewInstance(tp, fields): fields
            case _: Nil

        private def contributingStr(using Context): String =
            match contributingFields:
            case Nil: ""
            case field :: Nil: s" with contributing field {field}"
            case fields: s" with contributing fields {fields.map(_.show).mkString(", ")}"

        def explanation(using Context): String =
            match self:
            case InDecl(sym, fields):
                if sym.`is`(Method): i" in the result type of {sym}{contributingStr}"
                else if sym.isAbstractOrParamType: i" in the bound of {sym}"
                else if sym.exists: i" in the type of {sym}{contributingStr}"
                else: ""
            case TypeArg(tp: Type): i" of type argument {tp}"
            case UnsafeAssumePure: " when instantiating argument of unsafeAssumePure"
            case Formal(pref, app):
                meth = app.symbol
                if meth.exists: i" when checking argument to parameter {pref.paramName} of {meth}" else: ""
            case ResultInstance(rc, mt, tree):
                def methDescr(tree: Tree): String =
                    match tree:
                    case (app: GenericApply): methDescr(app.fun)
                    case Select(qual, nme.apply) if defn.isFunctionType(qual.tpe.widen.stripCapturing):
                        i"function {methDescr(qual)}"
                    case _ if tree.symbol.exists: i"{tree.symbol}'s type "
                    case _: ""

                i" when instantiating {methDescr(tree)}{mt}"
            case UnapplyInstance(info): i" when instantiating argument of unapply with type {info}"
            case LocalInstance(restpe): i" when instantiating expected result type {restpe} of function literal"
            case NewInstance(tp, fields):
                if tp.typeSymbol.`is`(Module): contributingStr
                else: i" when constructing instance {tp}{contributingStr}"
            case LambdaExpected(respt): i" when instantiating expected result type {respt} of lambda"
            case LambdaActual(restp: Type): i" when instantiating result type {restp} of lambda"
            case OverriddenType(member: Symbol):
                i" when instantiating upper bound of member overridden by {member}"
            case DeepCS(ref: TypeRef): i" when computing deep capture set of {ref}"
            case Parameter(param): i" of parameter {param} of {param.owner}"
            case Unknown: ""
    end Origin

    # ---------- Maps between different kinds of root capabilities -----------------

    open class GlobalCapToLocal(origin: Origin)(using Context) extends BiTypeMap, FollowAliasesMap:
        """ Map each occurrence of `caps.any` to a different LocalCap instance
            Exception: Capture set references like an `X` with `type X^ = {caps.any}`
            are kept as they are. The `caps.any` in the alias is freshened once when
            the alias definition itself is set up, so all uses of `X` refer to that
            same instance. Following the alias in `mapCapability` instead would map
            `X` to a capture set, which cannot be an element of a mapped set (i26180).
        """
        private val thisMap: {self} = self

        #[protected]# open def globalizes(c: LocalCap): Boolean = True
        """ Should the inverse map `c` back to `caps.any`? Overridden in `localCapToGlobal`."""

        override open def apply(t: Type) =
            if variance < 0: t
            else:
                match t:
                case CapturingType(_, _) as t: mapOver(t)
                case AnnotatedType(parent, ann: RetainingAnnotation) as t if ann.isStrict and ann.toCaptureSet.elems.exists(_.core.isInstanceOf[GlobalCap]):
                    # Applying `this` can cause infinite recursion in some cases during printing.
                    # scalac -Vprint:all tests/pos/i23885/S_1.scala tests/pos/i23885/S_2.scala
                    mapOver(CapturingType(self(parent), ann.toCaptureSet))
                case AnnotatedType(parent, ann) as t: t.derivedAnnotatedType(self(parent), ann)
                case defn.RefinedFunctionOf(mt) as t: t.derivedRefinedType(refinedInfo = mapOver(mt))
                case _: mapFollowingAliases(t)

        override open def mapCapability(c: Capability): Capability =
            match c:
            case GlobalAny:
                # Roots at invariant positions are not adopted into closure parameter
                # types, see `localCapToGlobal`. This revives the reach capability era
                # rule that `withReachCaptures` narrowed only covariant occurrences of
                # `cap` to reach capabilities, so invariant occurrences were never
                # connected to their environment.
                LocalCap(origin, atInvariantPos = variance == 0)
            case (c: TypeRef) if c.derivesFromCapSet: c
            case _: super.mapCapability(c)

        override open def fuse(next: BiTypeMap)(using Context) =
            match next:
            case (next: Inverse):
                assert(False)
                Some(IdentityTypeMap)
            case _: `None`

        override open def toString = "GlobalToLocalCap"

        open class Inverse extends BiTypeMap, FollowAliasesMap:
            open def apply(t: Type): Type =
                match t:
                case CapturingType(_, refs) as t: mapOver(t)
                case _: mapFollowingAliases(t)

            override open def mapCapability(c: Capability): Capability =
                match c:
                case (c: LocalCap) if globalizes(c): GlobalAny
                case (c: TypeRef) if c.derivesFromCapSet: c
                case _: super.mapCapability(c)

            open def inverse = thisMap
            override open def toString = thisMap.toString + ".inverse"

        open lazy val inverse = Inverse()
    end GlobalCapToLocal

    def globalCapToLocal(tp: Type, origin: Origin)(using Context): Type =
        """ Maps caps.any to LocalCap instances. GlobalCapToLocal is a BiTypeMap since we don't want to
            freeze a set when it is mapped. On the other hand, we do not want LocalCap
            values to flow back to caps.any since that would fail disallowRootCapability
            tests elsewhere. We therefore use `withNoVarsMapped` to prevent
            the map being installed for future use.
        """
        ccState.withNoVarsMapped(GlobalCapToLocal(origin)(tp))

    def localCapToGlobal(param: Symbol, tp: Type)(using Context): Type =
        """ Maps LocalCap instances created within `param`'s method to `caps.any`.
            LocalCaps adopted from the environment are kept, so that inferred
            parameter types of closures stay connected to the expected type (i26347).
            Exception: environment roots created at invariant positions are also
            mapped to `caps.any`; like reach capabilities, adoption is covariant-only.
        """
        meth = param.owner

        map =
            new GlobalCapToLocal(Origin.Parameter(param)):
                override def globalizes(c: LocalCap): Boolean = c.owner.isContainedIn(meth) or c.atInvariantPos

        map.inverse(tp)

    open class Internalize(binder: MethodType)(using Context) extends BiTypeMap:
        """ The local dual of a result type of a closure type.
            @param binder  the method type of the anonymous function whose result is mapped
            @pre           the context's owner is the anonymous function
        """
        private val thisMap: {self} = self
        open val sym = ctx.owner
        assert(sym.isAnonymousFunction)
        # We need to ask one phase before since `sym` should not be completed as a side effect.
        # The result of Internalize is used to se the result type of an anonymous function, and
        # the new info of that function is built with the result.
        open val paramSyms = atPhase(ctx.phase.prev)(sym.paramSymss.head)
        open val resultToAny = EqHashMap[ResultCap, LocalCap]()
        open val anyToResult = EqHashMap[LocalCap, ResultCap]()

        override open def apply(t: Type) =
            if variance < 0: t
            else:
                match t:
                case (t: ParamRef): if t.binder == self.binder: paramSyms(t.paramNum).termRef else: t
                case _: mapOver(t)

        override open def mapCapability(c: Capability): Capability =
            match c:
            case (r: ResultCap) if r.binder == self.binder:
                match resultToAny.get(r):
                case Some(f): f
                case `None`:
                    f = LocalCap(Origin.LocalInstance(binder.resType))
                    resultToAny(r) := f
                    anyToResult(f) := r
                    f
            case _: super.mapCapability(c)

        open class Inverse extends BiTypeMap:
            open def apply(t: Type): Type =
                if variance < 0: t
                else:
                    match t:
                    case (t: TermRef) if paramSyms.contains(t): binder.paramRefs(paramSyms.indexOf(t.symbol))
                    case _: mapOver(t)

            override open def mapCapability(c: Capability): Capability =
                match c:
                case (f: LocalCap) if f.owner == sym:
                    match anyToResult.get(f):
                    case Some(r): r
                    case `None`:
                        r = ResultCap(binder)
                        resultToAny(r) := f
                        anyToResult(f) := r
                        r
                case _: super.mapCapability(c)

            open def inverse = thisMap
            override open def toString = thisMap.toString + ".inverse"
        end Inverse

        override open def toString = "InternalizeClosureResult"
        open def inverse = Inverse()
    end Internalize

    def resultToAny(tp: Type, mkOrigin: ResultCap => Origin)(using Context): Type =
        """ Map top-level free ResultCaps one-to-one to LocalCap instances"""
        subst =
            new TypeMap:
                val seen = EqHashMap[ResultCap, LocalCap | GlobalCap]()
                var localBinders: SimpleIdentitySet[MethodType] := SimpleIdentitySet.empty

                def apply(t: Type): Type =
                    match t:
                    case (t: MethodType):
                        # skip parameters
                        saved = localBinders
                        if t.marksExistentialScope: localBinders := localBinders + t
                        try: t.derivedLambdaType(resType = self(t.resType))
                        finally: localBinders := saved
                    case (t: PolyType):
                        # skip parameters
                        t.derivedLambdaType(resType = self(t.resType))
                    case _: mapOver(t)

                override def mapCapability(c: Capability) =
                    match c:
                    case ResultCap(binder) as c:  # keep bound references
                        if localBinders.contains(binder): c
                        else:
                            # Create a LocalCap skolem that does not subsume anything
                            def localCapSkolem =
                                lc = LocalCap(mkOrigin(c))
                                lc.hiddenSet.markSolved(provisional = False)
                                lc

                            seen.getOrElseUpdate(c, localCapSkolem)  # map free references to LocalCap
                    case _: super.mapCapability(c)
        end subst

        subst(tp)
    end resultToAny

    abstract class CapMap(using Context) extends BiTypeMap:
        override open def mapOver(t: Type): Type =
            match t:
            case FunctionOrMethod(_, _) as t if variance > 0 and not t.isAliasFun: t  # `t` should be mapped in this case by a different call to `toResult`. See [[toResultInResults]].
            case (t: (LazyRef | TypeVar)): mapConserveSuper(t)
            case _: super.mapOver(t)

    open class ToResult(mt: MethodicType, sym: Symbol)(using Context) extends CapMap:
        open def apply(t: Type) = mapOver(t)

        override open def mapCapability(c: Capability) =
            match c:
            case (c: LocalCap):
                if variance >= 0:
                    if sym.exists and not c.ccOwner.isContainedIn(sym):
                        #println(i"not mapping $c with ${c.ccOwner} in $sym")
                        c
                    else: ResultCap(mt).setOrigin(c)
                else:
                    # we accept variance < 0, and leave the `any` as it is          c
                    c
            case GlobalFresh: ResultCap(mt)  # if variance <= 0 we leave the fresh to be flagged later
            case _: super.mapCapability(c)

        #.showing(i"mapcap $t = $result")
        override open def toString = "toVar"

        object inverse extends BiTypeMap:
            def apply(t: Type) = mapOver(t)

            override def mapCapability(c: Capability) =
                match c:
                case ResultCap(`mt`) as c:
                    primary = c.primaryResultCap
                    match primary.origin:
                    case (_: GlobalCap):
                        localCap = LocalCap(Origin.LocalInstance(mt.resType))
                        primary.setOrigin(localCap)
                        localCap
                    case (origin: LocalCap): origin
                case _: super.mapCapability(c)

            def inverse = self[ToResult]
            override def toString = "toVar.inverse"
        end inverse
    end ToResult

    open class RetractResult(rcs: SimpleIdentitySet[ResultCap])(using Context) extends TypeMap:
        """ Map all ResultCaps that have the same primaryResultCap as one of the elements
            of `rcs` to their LocalCap origins.
        """
        open def apply(t: Type) = mapOver(t)

        override open def mapCapability(c: Capability) =
            match c:
            case (c: ResultCap) if rcs.exists(_.primaryResultCap == c.primaryResultCap):
                match c.primaryResultCap.origin:
                case (origin: LocalCap): origin
                case _: c
            case _: super.mapCapability(c)

    def toResult(tp: Type, mt: MethodicType, sym: Symbol)(using Context): Type =
        """ Replace all occurrences of `caps.any` or LocalCap in parts of this type by an existentially bound
            variable bound by `mt`. Stop at function or method types since these have been mapped before.
        """
        ToResult(mt, sym)(tp)
end Capabilities
