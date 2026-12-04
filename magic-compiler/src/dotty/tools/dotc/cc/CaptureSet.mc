# package dotty.tools
# package dotc
# package cc
from .Capability import Capabilities
from .CaptureOps import DeepTypeAccumulator, boxed, captureSet, ccState, classifier, derivesFromCapSet, derivesFromCapTrait, derivesFromStateful, isBoxed, isTopClassifier, qualString, unboxed
from .core import *
from .Types import *
from .Symbols import *
from .Flags import *
from .Contexts import *
from .Decorators import *
from .config.Printers import capt, captDebug
from .Annotations import Annotation
from .annotation import threadUnsafe
from .annotation import constructorOnly
from .annotation.internal import sharable
from .reporting import trace
from .reporting.Message import Note
from .printing import Showable, Printer
from .printing.Texts import *
from .util import SimpleIdentitySet, MutableIdentitySet, Property, EqHashMap
from scala.collection import mutable, immutable
from .CCState import *
from .TypeOps import AvoidMap
from .compiletime import uninitialized
from .Capabilities import *
from .Names import Name
from .NameKinds import CapsetName
from .StdNames import nme

sealed abstract class CaptureSet extends Showable:
    """ A class for capture sets. Capture sets can be constants or variables.
        Capture sets support inclusion constraints <:< where <:< is subcapturing.

        They also allow
         - mapping with functions from elements to capture sets
         - filtering with predicates on elements
         - intersecting wo capture sets

        That is, constraints can be of the forms

          cs1 <:< cs2
          cs1 = ∪ {f(x) | x ∈ cs2}     where f is a function from capabilities to capture sets.
          cs1 = ∪ {x | x ∈ cs2, p(x)}  where p is a predicate on capabilities
          cs1 = cs2 ∩ cs2

        We call the resulting constraint system "monadic set constraints".
        To support capture propagation across maps, mappings are supported only
        if the mapped function is either a bijection or if it is idempotent
        on capabilities (c.f. doc comment on `map` below).
    """
    from .CaptureSet import *
    from .Mutability import *

    def elems: Refs
    """ The elements of this capture set. For capture variables,
        the elements known so far.
    """

    #[protected]# var myMut: Mutability := Ignored

    def mutability(using Context): Mutability = myMut
    """ The access kind of this CaptureSet."""

    def mutability_=(x: Mutability): Unit = myMut := x

    def associateWithStateful()(using Context): CaptureSet
    """ Mark this capture set as belonging to a Stateful type. Called when a new
        CapturingType is formed. This is different from the setter `mutability_=`
        in that it can be defined with different behaviors:

         - set mutability to Writer unless it is already known (for normal Vars)
         - take mutability from the set's sources (for DerivedVars)
         - compute mutability on demand based on mutability of elements (for Consts)
    """

    def isConst(using Context): Boolean
    """ Is this capture set constant (i.e. not an unsolved capture variable)?
        Solved capture variables count as constant.
    """

    def isAlwaysEmpty(using Context): Boolean
    """ Is this capture set always empty? For unsolved capture veriables, returns
        always false.
    """

    def isProvisionallySolved(using Context): Boolean
    """ Is this set provisionally solved, so that another cc run might unfreeze it?"""

    def owner: Symbol
    """ An optional owner, or NoSymbol if none exists. Used for diagnostics"""

    def dropEmpties()(using Context): {self}
    """ If this set is a variable: Drop capabilities that are known to be empty
        This is called during separation checking so that capabilities that turn
        out to be always empty because of conflicting clasisifiers don't contribute
        to peaks. We can't do it before that since classifiers are set during
        capture checking.
    """

    def isNotEmpty: Boolean = not elems.isEmpty
    """ Is this capture set definitely non-empty?"""

    def maybeId: Int = -1
    """ If this is a Var, its `id`, otherwise -1"""

    def asConst(using Context): Const =
        """ Convert to Const. @pre: isConst"""
        match self:
        case (c: Const): c
        case (v: Var):
            assert(v.isConst)
            Const(v.elems)

    def asVar(using Context): Var =
        """ Cast to variable. @pre: !isConst"""
        assert(not isConst)
        asInstanceOf[Var]

    def toConst: Const =
        """ Convert to Const with current elements unconditionally"""
        match self:
        case (c: Const): c
        case (v: Var): Const(v.elems)

    def isUniversal(using Context) =
        """ Does this capture set contain the root reference `caps.any` as element?"""
        elems.contains(GlobalAny)

    def containsTerminalCapability(using Context) =
        """ Does this capture set contain a root capability `any` or `fresh` or
            a derived instance thereof as element?
        """
        elems.exists(_.isTerminalCapability)

    def containsResultCapability(using Context) =
        """ Does this capture set contain a ResultCap element?"""
        elems.exists(_.core.isInstanceOf[ResultCap])

    def containsGlobalOrLocalCap(using Context) =
        """ Does this capture set contain a GlobalCap or LocalCap, and at the same time
            does not contain a ResultCap?
        """
        elems.exists: elem =>
            match elem.core:
            case GlobalAny: True
            case (_: LocalCap): True
            case _: False

    def isReadOnly(using Context): Boolean = elems.forall(_.isReadOnly)
    def isAlwaysReadOnly(using Context): Boolean = isConst and isReadOnly

    def isExclusive(required: Boolean = False)(using Context): Boolean =
        """ Is capture set exclusive? If `required` is true, a variable capture set
            is forced to Writer mutability which makes it exclusive. Otherwise a set
            is exclusive if one of its elements is exclusive.
            Possible issue: If required is true, and the set is a constant, with
            multiple elements that each have a variable capture set, then we make
            the set exclusive by updating the first such variable capture set with
            Ignore mutability to have Write mutability. That makes the effect
            order dependent.
        """
        if required and not isConst and mutability == Ignored: mutability := Writer
        mutability == Writer or elems.exists(_.isExclusive(required))

    def maybeExclusive(using Context): Boolean =
        """ Similar to isExclusive, but also includes capture set variables
            with unknown status.
        """
        reporting.trace(i"mabe exclusive {self}"):
            if isConst: elems.exists(_.maybeExclusive) else: mutability != Reader

    def keepAlways: Boolean = self.isInstanceOf[EmptyWithProvenance]

    def failWith(note: Note)(using Context): {False} =
        TypeComparer.addErrorNote(note)
        False

    #[protected]# def tryInclude(elem: Capability, origin: CaptureSet)(using Context, VarState): Boolean =
        """ Try to include an element in this capture set.
            @param elem    The element to be added
            @param origin  The set that originated the request, or `empty` if the request came from outside.

            If the set already accounts for the element, return OK.
            Otherwise, try to add a new element to the set. This is OK if
              - the set is a variable, and
              - the element is not at a deeper nesting level than the set, and
              - the element can also be added (in mapped/filtered form) to all
                dependent sets.
            If the `origin` is the same as the `source` of the set variable, the
            element might be filtered or mapped according to the class of the variable.
            Otherwise, the element might have to be back-propagated to the source
            of the variable.

            If the element itself cannot be added to the set for some reason, and the
            element is not the root capability, try instead to include its underlying
            capture set.
        """
        reporting.trace(i"try include {elem} in {self} # {maybeId}")(accountsFor(elem) or addNewElem(elem))

    #[protected]# def tryInclude(newElems: Refs, origin: CaptureSet)(using Context, VarState): Boolean =
        """ Try to include all elements in `refs` to this capture set."""
        if newElems.size == 0: True
        else if newElems.size == 1: tryInclude(newElems.nth(0), origin)
        else: TypeComparer.atomicOp(newElems.forall(tryInclude(_, origin)))

    #[protected]# def mutableToReader(origin: CaptureSet)(using Context): Boolean =
        if mutability == Writer: toReader() else: True

    #[protected]# def addNewElem(elem: Capability)(using ctx: Context, vs: VarState): Boolean =
        """ Add an element to this capture set, assuming it is not already accounted for,
            and omitting any mapping or filtering.

            If the element itself cannot be added to the set for some reason, and the
            element is not the root capability, try instead to include its underlying
            capture set.
        """
        addThisElem(elem) or not elem.isTerminalCapability and vs.isOpen and:
            underlying = elem.captureSetOfInfo
            res = ifNotTried(elem)(tryInclude(underlying.elems, self))
            if res: underlying.addDependent(self)
            res

    #[protected]# def addThisElem(elem: Capability)(using Context, VarState): Boolean
    """ Add a specific element, assuming it is not already accounted for,
        and omitting any mapping or filtering, without possibility to backtrack
        to the underlying capture set.
    """

    #[protected]# def toReader()(using Context): Boolean

    #[protected]# def addIfHiddenOrFail(elem: Capability)(using ctx: Context, vs: VarState): Boolean =
        elems.exists(_.maxSubsumes(elem, canAddHidden = True)) or elem.isKnownEmpty
        or failWith(IncludeFailure(self, elem))

    #[protected]# def addDependent(cs: CaptureSet)(using Context, VarState): Boolean
    """ If this is a variable, add `cs` as a dependent set"""

    #[protected]# def addAsDependentTo(cs: CaptureSet)(using Context): {self} =
        """ If `cs` is a variable, add this capture set as one of its dependent sets"""
        cs.addDependent(self)(using ctx, VarState.Unrecorded)
        self

    private def coveredByProjections(x: Capability)(coversPiece: Capability => Boolean)(using Context): Boolean =
        """ Classifier splitting: the projections of `x`'s base in this set may cover `x` where
            `subsumes` cannot show it, typically several of them together. A projection under
            `.rd` or `?` takes part only if `x` has that wrapper too. Subtract the projections
            from `x` in turn. `x` is covered if nothing remains, if what remains lies outside
            the classifiers of the base, or if `coversPiece` covers each remaining piece, for
            instance by widening it. A root base is not asked for its classifiers, since a
            local root that is not yet classified would cache an answer that can still change.
        """
        base = x.core
        def isReadOnly(c: Capability) = c.stripMaybe.isInstanceOf[ReadOnly]

        def peer(elem: Capability): Classified | Null =
            match elem.stripMaybe.stripReadOnly:
            case (p: Classified) if (p.underlying `eq` base) and p.only != defn.NothingClass and (x.isMaybe or not elem.isMaybe) and (isReadOnly(x) or not isReadOnly(elem)):
                p
            case _: None

        def emptyUnderBase(rest: List[Capability]) =
            not x.isTerminalCapability and:
                match base.transClassifiers:
                case ClassifiedAs(cs): rest.forall(r => cs.forall(r.isProjectionDisjointFrom(_)))
                case _: False

        elems.exists(peer(_) != None) and:
            rest =
                elems.toList.foldLeft(x :: Nil): (rest, elem) =>
                    match peer(elem):
                    case (p: Classified): rest.flatMap(_.remainderAfter(p))
                    case None: rest

            rest.isEmpty or emptyUnderBase(rest) or rest.forall(coversPiece)

    def accountsFor(x: Capability)(using ctx: Context)(using vs: VarState = VarState.Separate): Boolean =
        """ {x} <:< this   where <:< is subcapturing, but treating all variables
                           as frozen.
        """
        def debugInfo(using Context) =
            suffix = if ctx.settings.YccVerbose.value: i" with {x.captureSetOfInfo}" else: ""
            i"{self} accountsFor {x}{suffix}"

        def subsumed(y: Capability) = elems.exists(_.subsumes(y))

        # Even though subsumes already follows captureSetOfInfo, this is not enough.
        # For instance x: C^{y, z}. Then neither y nor z subsumes x but {y, z} accounts for x.
        # in VarState.Separate, don't try to widen to `any` since that might succeed with {any} <: {any}
        # and might therefore insert an element that is too unspecific.
        def widened(y: Capability) =
            not y.isTerminalCapability and not (vs.isSeparating and y.captureSetOfInfo.containsTerminalCapability)
            and ifNotTried(y)(y.captureSetOfInfo.subCaptures(self, VarState.Separate))

        def test(using Context) =
            reporting.trace(debugInfo):
                TypeComparer.noNotes:
                    #[ Any failures in accountsFor should not lead to error notes ]# subsumed(x) or coveredByProjections(x)(r => subsumed(r) or widened(r)) or widened(x)

        match comparer:
        case (comparer: ExplainingTypeComparer): comparer.traceIndented(debugInfo)(test)
        case _: test
    end accountsFor

    def mightAccountFor(x: Capability)(using Context): Boolean =
        """ A more optimistic version of accountsFor, which does not take variable supersets
            of the `x` reference into account. A set might account for `x` if it accounts
            for `x` in a state where we assume all supersets of `x` have just the elements
            known at this point. On the other hand if x's capture set has no known elements,
            a set `cs` might account for `x` only if it subsumes `x` or it contains the
            root capability `any`.
        """
        # TODO Can we drop withCollapsedLocalCaps?. Without it we get errors in
        # LazyListIterable.scala.
        def subsumed(y: Capability) =
            CCState.withCollapsedLocalCaps:
                TypeComparer.noNotes(elems.exists(_.subsumes(y)(using ctx)(using VarState.ClosedUnrecorded)))

        def widened(y: Capability) =
            not y.isTerminalCapability and ifNotTried(y):
                yelems = y.captureSetOfInfo.elems
                not yelems.isEmpty and yelems.forall(mightAccountFor(_))

        reporting.trace(i"{self} mightAccountFor {x}, {x.captureSetOfInfo}?", show = True):
            subsumed(x) or coveredByProjections(x)(r => subsumed(r) or widened(r)) or widened(x)

    def mightSubcapture(that: CaptureSet)(using Context): Boolean =
        """ A more optimistic version of subCaptures used to choose one of two typing rules
            for selections and applications. `cs1 mightSubcapture cs2` if `cs2` might account for
            every element currently known to be in `cs1`, and the same is not true in reverse
            when we compare elements of cs2 vs cs1.
        """
        elems.forall(that.mightAccountFor) and not that.elems.forall(self.mightAccountFor)

    def subCaptures(that: CaptureSet, vs: VarState)(using Context): Boolean =
        """ The subcapturing test, taking an explicit VarState."""
        subCaptures(that)(using ctx, vs)

    def subCaptures(that: CaptureSet)(using ctx: Context, vs: VarState = VarState()): Boolean =
        """ The subcapturing test, using a given VarState"""
        TypeComparer.inNestedLevel:
            this1 = if vs.isOpen: self.adaptMutability(that) else: self
            if this1 == None: False
            else if this1 `ne` self:
                capt.println(i"WIDEN ro {self} with {self.mutability} <:< {that} with {that.mutability} to {this1}")
                this1.subCaptures(that, vs)
            else:
                printOnAssertionError(i"error while subcap {self} <:< {that}"):
                    that.tryInclude(elems, self) and addDependent(that)

    def =:=(that: CaptureSet)(using Context): Boolean =
        """ Two capture sets are considered =:= equal if they mutually subcapture each other
            in a frozen state.
        """
        self.subCaptures(that, VarState.Separate) and that.subCaptures(self, VarState.Separate)

    def adaptMutability(that: CaptureSet)(using Context): CaptureSet | Null =
        m1 = self.mutability
        m2 = that.mutability
        if m1 == Writer and m2 == Reader: self.readOnly
        else if m1 == Reader and m2 == Writer: if that.toReader(): self else: None
        else: self

    def ++(that: CaptureSet)(using Context): CaptureSet =
        """ The smallest capture set (via <:<) that is a superset of both
            `this` and `that`
        """
        if self.subCaptures(that, VarState.HardSeparate):
            if that.isAlwaysEmpty and self.keepAlways: self else: that
        else if that.subCaptures(self, VarState.HardSeparate): self
        else if self.isConst and that.isConst: Const(self.elems ++ that.elems)
        else: Union(self, that)

    def ++(that: CaptureSet.Const)(using Context): CaptureSet.Const = Const(self.elems ++ that.elems)

    def +(ref: Capability)(using Context): CaptureSet =
        """ The smallest superset (via <:<) of this capture set that also contains `ref`."""
        self ++ ref.singletonCaptureSet

    def **(that: CaptureSet)(using Context): CaptureSet =
        """ The largest capture set (via <:<) that is a subset of both `this` and `that`"""
        if self.subCaptures(that, VarState.Closed()): self
        else if that.subCaptures(self, VarState.Closed()): that
        else if self.isConst and that.isConst: Const(elemIntersection(self, that))
        else: Intersection(self, that)

    def --(that: CaptureSet.Const)(using Context): CaptureSet =
        """ The largest subset (via <:<) of this capture set that does not account for
            any of the elements in the constant capture set `that`
        """
        if self.isConst:
            elems1 = elems.filter(not that.accountsFor(_))
            if elems1.size == elems.size: self else: Const(elems1)
        else if that.isAlwaysEmpty: self
        else: Diff(asVar, that)

    def -(ref: Capability)(using Context): CaptureSet =
        """ The largest subset (via <:<) of this capture set that does not account for `ref`"""
        self -- ref.singletonCaptureSet

    def filter(p: Context ?=> Capability => Boolean)(using Context): CaptureSet =
        """ The largest subset (via <:<) of this capture set that only contains elements
            for which `p` is true.
        """
        if self.isConst:
            elems1 = elems.filter(p)
            if elems1 == elems: self else: Const(elems.filter(p))
        else:
            match self:
            case (_self_ : Filtered): Filtered(_self_.source, ref => _self_.p(ref) and p(ref))
            case _: Filtered(asVar, p)

    def map(tm: TypeMap)(using Context): CaptureSet =
        """ Capture set obtained by applying `tm` to all elements of the current capture set
            and joining the results. If the current capture set is a variable we handle this as
            follows:
              - If the map is a BiTypeMap, and CCState.mapVars is true,
                the same transformation is applied to all future additions of new elements.
                We try to fuse with previous maps to avoid long paths of BiTypeMapped sets.
              - If the map is a BiTypeMap, and CCState.mapVars is false,
                return the original capture set if all current elements are invariant
                under the mapping; otherwise freeze the set (i.e. make it provisionally
                solved) and return the mapped elements as a constant set,  This mode is
                necessary for bootstrap when we create capset variables the first time.
              - If the map is some other map that maps the current set of elements
                to itself, return the current var. We implicitly assume that the map
                will also map any elements added in the future to themselves. This assumption
                can be tested to hold by setting the ccConfig.checkSkippedMaps setting to true.
              - If the map is some other map that does not map all elements to themselves,
                freeze the current set (i.e. make it provisionally solved) and return
                the mapped elements as a constant set.
        """
        match tm:
        case (tm: BiTypeMap):
            mappedElems = elems.map(tm.mapCapability(_))
            if isConst: if mappedElems == elems: self else: Const(mappedElems)
            else if ccState.mapVars:
                def unfused =
                    if debugVars:
                        try: BiMapped(asVar, tm, mappedElems)
                        except AssertionError as ex:
                            println(i"error while mapping {self}")
                            raise ex
                    else: BiMapped(asVar, tm, mappedElems)

                match self:
                case (_self_ : BiMapped):
                    match _self_.bimap.fuse(tm):
                    case Some(fused: BiTypeMap): BiMapped(_self_.source, fused, mappedElems)
                    case _: unfused
                case _: unfused
            else if mappedElems == elems: self
            else:
                # The map changes existing elements but cannot be installed for future
                # additions (mapVars == false). Freeze the set and return the mapped
                # elements as a constant set.
                asVar.markSolved(provisional = True)
                Const(mappedElems)
        case (tm: IdentityCaptRefMap): self
        case (tm: AvoidMap) if self.isInstanceOf[HiddenSet]: self
        case _:
            mapped = mapRefs(elems, tm, tm.variance)
            if mapped.elems == elems:
                if ccConfig.checkSkippedMaps and not isConst: asVar.skippedMaps += tm
                self
            else:
                if not isConst: asVar.markSolved(provisional = True)
                mapped

    def substParams(tl: BindingType, to: List[Type])(using Context) =
        """ A mapping resulting from substituting parameters of a BindingType to a list of types"""
        map(Substituters.SubstParamsMap(tl, to))

    def maybe(using Context): CaptureSet = map(MaybeMap())

    def restrict(cls: ClassSymbol)(using Context): CaptureSet =  # identity, as in Capability.restrict
        if cls.isTopClassifier: self else: map(RestrictMap(cls))

    def exclude(cls: ClassSymbol)(using Context): CaptureSet = map(ExceptMap(cls))

    def readOnly(using Context): CaptureSet =
        res = map(ReadOnlyMap())
        if mutability != Ignored: res.mutability := Reader
        res

    def transClassifiers(using Context): Classifiers =
        def elemClassifiers = (ClassifiedAs(Nil) /: elems.map(_.transClassifiers))(joinClassifiers)
        if ccState.isSepCheck:
            dropEmpties()
            elemClassifiers
        else if isConst: elemClassifiers
        else: UnknownClassifier

    def isKnownDisjointFrom(cls: ClassSymbol)(using Context): Boolean =
        """ Is every element of this set provably free of parts classified under `cls`?
            Like `transClassifiers`, refuses to answer for unsolved variables, whose
            elements can still grow.
        """
        def elemsDisjoint = elems.forall(_.isKnownDisjointFrom(cls))
        if ccState.isSepCheck:
            dropEmpties()
            elemsDisjoint
        else if isConst: elemsDisjoint
        else: False

    def tryClassifyAs(cls: ClassSymbol)(using Context): Boolean = elems.forall(_.tryClassifyAs(cls))

    def adoptClassifier(cls: ClassSymbol)(using Context): Unit =
        for elem in elems:
            match elem.stripReadOnly:
            case (localCap: LocalCap): localCap.adoptClassifier(cls, freeze = isConst)
            case _: ()

    def freeInResult(mt: MethodicType)(using Context): CaptureSet =
        """ All capabilities of this set except those Termrefs and LocalCaps that
            are bound by `mt`.
        """
        filter:
            case TermParamRef(binder, _): binder `ne` mt
            case ResultCap(binder): binder `ne` mt
            case _: True

    #[protected]# def isBadRoot(rootLimit: Symbol | Null, elem: Capability)(using Context): Boolean =
        """ A bad root `elem` is inadmissible as a member of this set. What is a bad roots depends
            on the value of `rootLimit`.
            If the limit is null, all capture roots are good.
            If the limit is NoSymbol, all local roots are good, but
            `caps.any`, `caps.fresh` and Result roots are bad.
            If the limit is some other symbol, global and result roots are bad, as well as
            all local roots that are contained (via ccOwner) in `rootLimit`.
        """
        if rootLimit == None: False
        else:
            match elem.core:
            case (_: GlobalCap) | (_: ResultCap): True
            case (elem: LocalCap): elem.ccOwner.isContainedIn(rootLimit)
            case _: False

    def disallowBadRoots(upto: Symbol)(handler: () => Context ?=> Unit)(using Context): Unit =
        """ Invoke `handler` if this set has (or later aquires) a bad root capability.
            Local roots count as good as long as their ccOwner is outside `upto`.
            If `upto` is NoSymbol, all local roots are admitted.
        """
        checkAddedElems(elem => if isBadRoot(upto, elem): handler())

    def checkAddedElems(handler: Capability => Context ?=> Unit)(using Context): Unit =
        """ Invoke handler for each element currently in the set and each element
            added to it in the future.
        """
        elems.foreach(elem => handler(elem))

    def ensureWellformed(handler: Capability => Context ?=> Unit)(using Context): {self} =
        """ Invoke handler on the elements to ensure wellformedness of the capture set.
            The handler might add additional elements to the capture set.
        """
        elems.foreach(handler(_))
        self

    #[protected]# def upperApprox(origin: CaptureSet)(using Context): CaptureSet
    """ An upper approximation of this capture set, i.e. a constant set that is
        subcaptured by this set. If the current set is a variable
        it is the intersection of all upper approximations of known supersets
        of the variable.
        The upper approximation is meaningful only if it is constant. If not,
        `upperApprox` can return an arbitrary capture set variable.
        `upperApprox` is used in `solve`.
    """

    #[protected]# def propagateSolved(provisional: Boolean)(using Context): Unit = ()
    """ Assuming set this set dependds on was just solved to be constant, propagate this info
        to this set. This might result in the set being solved to be constant
        itself.
    """

    def withDescription(description: String): CaptureSet
    """ This capture set with a description that tells where it comes from"""

    def description: String
    " The provided description (set via `withDescription`) for this capture set or else \"\""

    def optionalInfo(using Context): String = ""
    """ More info enabled by -Y flags"""

    override def toText(printer: Printer): Text = printer.toTextCaptureSet(self) ~~ description

    def processElems[T](f: Refs => T): T = f(elems)
    """ Apply function `f` to the elements. Typically used for printing.
        Overridden in HiddenSet so that we don't run into infinite recursions
    """

object CaptureSet:
    type Refs = SimpleIdentitySet[Capability]
    type Vars = SimpleIdentitySet[Var]
    type Deps = MutableIdentitySet[CaptureSet]

    enum Mutability:
        derive CanEqual
        case Writer, Reader, Ignored

        def |(that: Mutability): Mutability =
            if self == that: self
            else if self == Ignored or that == Ignored: Ignored
            else if self == Reader or that == Reader: Reader
            else: Writer

        def &(that: Mutability): Mutability =
            if self == that: self
            else if self == Ignored: that
            else if that == Ignored: self
            else if self == Reader: that
            else: self
    end Mutability

    from .Mutability import *

    private inline val debugSets = False
    """ If set to `true`, capture stack traces that tell us where sets are created"""

    val emptyRefs: Refs = SimpleIdentitySet.empty

    @sharable val empty: CaptureSet.Const = Const(emptyRefs)  # sharable since the set is empty, so mutability won't be set
    """ The empty capture set `{}`"""

    @sharable val emptyOfStateful: CaptureSet.Const =  # sharable since the set is empty, so mutability won't be re-set
        """ The empty capture set `{}` of a Stateful type, with Reader status"""
        cs = Const(emptyRefs)
        cs.mutability := Mutability.Reader
        cs

    open class EmptyOfBoxed(open val tp1: Type, open val tp2: Type) extends Const(emptyRefs):
        override open def description = "{} of boxed mismatch"
        override open def toString = "{} of boxed mismatch"

    def universal(using Context): Const =
        """ The universal capture set `{caps.any}`"""
        Const(SimpleIdentitySet(GlobalAny))

    def shared(using Context): Const =
        """ The shared capture set `{caps.any.rd}`"""
        GlobalAny.readOnly.singletonCaptureSet

    def apply(elems: *Capability)(using Context): Const =
        if elems.isEmpty: empty
        else:
            for elem in elems: assert(elem.isWellformed, i"not a trackable ref: {elem}")
            Const(SimpleIdentitySet(*elems))

    def apply(elems: Refs)(using Context): Const = if elems.isEmpty: empty else: Const(elems)

    open class Const #[private[CaptureSet]]# (open val elems: Refs, descr: String = "") extends CaptureSet:
        """ The subclass of constant capture sets with given elements `elems`"""
        open def isConst(using Context) = True
        open def isAlwaysEmpty(using Context) = elems.isEmpty
        open def isProvisionallySolved(using Context) = False

        open def addThisElem(elem: Capability)(using Context, VarState): Boolean =
            addIfHiddenOrFail(elem) or:
                if self.isProvisionallySolved: capt.println(i"Cannot add {elem} to provisionally solved {self}")
                False

        open def toReader()(using Context) = failWith(MutAdaptFailure(self))
        open def addDependent(cs: CaptureSet)(using Context, VarState) = True
        open def upperApprox(origin: CaptureSet)(using Context): CaptureSet = self
        open def withDescription(description: String): Const = Const(elems, description)
        open def owner = NoSymbol
        open def dropEmpties()(using Context) = self
        private var isComplete := True

        open def associateWithStateful()(using Context): CaptureSet =
            if elems.isEmpty: emptyOfStateful
            else:
                isComplete := False  # delay computation of Mutability status
                self

        override open def mutability(using Context): Mutability =
            if not isComplete:
                myMut := if maybeExclusive: Writer else: Reader
                isComplete := True
            myMut

        open def description = descr
        override open def toString = elems.toString
    end Const

    case class EmptyWithProvenance(ref: Capability, mapped: CaptureSet) extends Const(SimpleIdentitySet.empty):
        override def optionalInfo(using Context): String =
            if ctx.settings.YccDebug.value: i" under-approximating the result of mapping {ref} to {mapped}"
            else: ""

    private def capImpliedByCapability(parent: Type, sym: Symbol, variance: Int)(using Context): Capability =
        # Since standard library classes are not compiled with separation checking,
        # they treat Array as a Pure class. That means, no effort is made to distinguish
        # between exclusive and read-only arrays. To compensate in code compiled under
        # strict mutability, we treat contravariant arrays in signatures of stdlib
        # members as read-only (so all arrays may be passed to them), and co- and
        # invariant arrays as exclusive.
        # TODO This scheme should also apply whenever code under strict mutability interfaces
        # with code compiled without. To do that we will need to store in the Tasty format
        # a flag whether code was compiled with separation checking on. This will have
        # to wait until 3.10.
        def isArrayFromScalaPackage =
            parent.classSymbol == defn.ArrayClass and ccConfig.strictMutability and variance >= 0
            and sym.isContainedIn(defn.ScalaPackageClass)

        if parent.derivesFromStateful and parent.derivesFromCapTrait(defn.Caps_ExclusiveCapability) and not isArrayFromScalaPackage:
            GlobalAny.readOnly
        else: GlobalAny

    #[ The same as {caps.any} but generated implicitly for references of Capability subtypes.
     *  @param parent   the type to which the capture set will be attached
     *  @param sym      the symbol carrying that type
     *  @param variance the variance in which `parent` appears in the type of `sym`
    ]#
    open class CSImpliedByCapability(parent: Type, sym: Symbol, variance: Int)(using @constructorOnly ctx: Context) extends Const(SimpleIdentitySet(capImpliedByCapability(parent, sym, variance)))

    @sharable object Fluid extends Const(emptyRefs):
        """ A special capture set that gets added to the types of symbols that were not
            themselves capture checked, in order to admit arbitrary corresponding capture
            sets in subcapturing comparisons. Similar to platform types for explicit
            nulls, this provides more lenient checking against compilation units that
            were not yet compiled with capture checking on.
        """
        override def isAlwaysEmpty(using Context) = False
        override def addThisElem(elem: Capability)(using Context, VarState) = True
        override def toReader()(using Context) = True
        override def accountsFor(x: Capability)(using Context)(using VarState): Boolean = True
        override def mightAccountFor(x: Capability)(using Context): Boolean = True
        override def mutability_=(x: Mutability): Unit = ()
        override def toString = "<fluid>"
    end Fluid

    inline val debugVars = False
    """ If true emit info when var with id debugTarget is created or gets a new element"""

    inline val debugTarget = 1745

    open class Var(initialOwner: Symbol = NoSymbol, initialElems: Refs = emptyRefs, nestedOK: Boolean = True)(using #[@constructorOnly]# ictx: Context) extends CaptureSet:
        """ The subclass of captureset variables with given initial elements
            @param initialOwner  the initial owner. This is the real owner, except that
                                 it can be change in HiddenSets. Used for level checking
                                 if different from NoSymbol.
            @param initialElems  the initial elements
            @param nestedOK      relevant only if owner != NoSymbol. If true the set accepts
                                 elements that are directly owned by owner.
        """
        override open def owner = initialOwner

        open val id =
            """ A unique identification number for diagnostics"""
            ccs = ccState
            ccs.varId += 1
            ccs.varId

        override open def maybeId = id

        #assert(id != 8, this)

        private var solved: Int := 0
        """ A variable is solved if it is aproximated to a from-then-on constant set.
            Interpretation:
              0              not solved
              Int.MaxValue   definitively solved
              n > 0          provisionally solved in iteration n
        """

        private var ignored := False
        """ A variable that indicates that a solved empty capture set should be ignored
            when printing error messages. Capturing types with ignored capsets are printed
            like their parents.
        """

        #[protected]# var myElems: Refs := initialElems
        """ The elements currently known to be in the set"""

        if debugVars and id == debugTarget:
            println:
                i"###INIT ELEMS of {id} of class {getClass} in {initialOwner}, {nestedOK} to {initialElems}"
        open def elems: Refs = myElems

        open def elems_=(refs: Refs): Unit =
            if debugVars and id == debugTarget: println(i"###SET ELEMS of {id} to {refs}")
            myElems := refs

        open val deps: Deps = new MutableIdentitySet[CaptureSet]
        """ The sets currently known to be dependent sets (i.e. new additions to this set
            are propagated to these dependent sets.)
        """

        open def associateWithStateful()(using Context): CaptureSet =
            if mutability == Ignored: mutability := Writer
            self

        open def isConst(using Context) = solved >= ccState.iterationId
        open def isAlwaysEmpty(using Context) = isConst and elems.isEmpty
        open def isProvisionallySolved(using Context): Boolean = solved > 0 and solved != Int.MaxValue
        open def isIgnored: Boolean = ignored
        open def isMaybeSet = False  # overridden in BiMapped
        private var emptiesDropped := False

        open def dropEmpties()(using Context): {self} =
            assert(ccState.isSepCheck)
            if not emptiesDropped:
                emptiesDropped := True
                for elem in elems: if elem.isKnownEmpty: elems -= elem
            self

        var newElemAddedHandlers: List[Capability => Context ?=> Unit] := Nil
        """ A list of handlers to be invoked when a new element is added to this set"""

        private[CaptureSet] var rootLimit: Symbol | Null := None
        """ The limit deciding which capture roots are bad (i.e. cannot be contained in this set).
            @see isBadRoot for details.
        """

        open def isBadRoot(elem: Capability)(using Context): Boolean = isBadRoot(rootLimit, elem)
        private var myClassifier: ClassSymbol := defn.AnyClass
        open def classifier: ClassSymbol = myClassifier

        private def narrowClassifier(cls: ClassSymbol)(using Context): Unit =
            newClassifier = leastClassifier(classifier, cls)
            if newClassifier == defn.NothingClass:
                capt.println(i"conflicting classifications for {self}, was {classifier}, now {cls}")
            myClassifier := newClassifier

        override open def adoptClassifier(cls: ClassSymbol)(using Context): Unit =  # serves as recursion brake
            if not classifier.isSubClass(cls):
                narrowClassifier(cls)
                super.adoptClassifier(cls)

        override open def tryClassifyAs(cls: ClassSymbol)(using Context): Boolean =
            classifier.isSubClass(cls) or super.tryClassifyAs(cls) and:
                narrowClassifier(cls)
                True

        var description: String := ""
        private var myRepr: Name | Null := None

        open def repr(using Context): Name =
            """ A represtentation of this capture set as a unique name. We print
                empty capture set variables in this representation. Bimapped sets have
                the representation of their source set.
            """
            if (myRepr == None): myRepr := CapsetName.fresh()
            myRepr.nn

        private def checkSkippedMaps(elem: Capability)(using Context): Unit =
            """ Check that all maps recorded in skippedMaps map `elem` to itself
                or something subsumed by it.
            """
            for tm in skippedMaps:
                for elem1 in mappedSet(elem, tm, variance = 1).elems:
                    assert(
                        elem.subsumes(elem1),
                        i"Skipped map {tm.getClass} maps newly added {elem} to {elem1} in {self}"
                    )

        #[protected]# open def includeElem(elem: Capability)(using Context, VarState): Unit =
            if not elems.contains(elem):
                if debugVars and id == debugTarget: println(i"###INCLUDE {elem} in {self}")
                #new Error().printStackTrace()
                elems += elem
                TypeComparer.logUndoAction(() => elems -= elem)

        open def includeDep(cs: CaptureSet)(using Context): Unit =
            if not deps.contains(cs):
                deps += cs
                TypeComparer.logUndoAction(() => deps -= cs)

        def addThisElem(elem: Capability)(using Context, VarState): Boolean =  # or `elem` is not visible at the level of the set.
            if isConst or not varState.canRecord: #[ Fail if variable is solved or given VarState is frozen ]# addIfHiddenOrFail(elem)
            else if not levelOK(elem): failWith(IncludeFailure(self, elem, levelError = True))
            else if not elem.tryClassifyAs(classifier):
                #println(i"cannot classify $elem as $classifier, ${elem.asInstanceOf[CoreCapability].classifier}")
                failWith(IncludeFailure(self, elem))
            else:
                # id == 108 then assert(false, i"trying to add $elem to $this")
                assert(elem.isWellformed, elem)
                assert(not self.isInstanceOf[HiddenSet] or summon[VarState].isSeparating, summon[VarState])
                printOnAssertionError(i"error for incl {elem} in {self}, {summon[VarState].toString}"):
                    includeElem(elem)
                newElemAddedHandlers.foreach(_(elem))
                normElem = if isMaybeSet: elem else: elem.stripMaybe

                # assert(id != 5 || elems.size != 3, this)
                res =
                    deps.forall: dep =>
                        reporting.trace(i"forward {normElem} from {self} # {id} to {dep} # {dep.maybeId} of class {dep.getClass.toString}"):
                            dep.tryInclude(normElem, self)

                if ccConfig.checkSkippedMaps and res: checkSkippedMaps(elem)
                if not res:
                    elems -= elem
                    TypeComparer.updateErrorNotes:
                        case (note: IncludeFailure): note.addToTrace(self)
                res

        def toReader()(using Context) =
            if isConst: failWith(MutAdaptFailure(self))
            else:
                mutability := Reader
                TypeComparer.logUndoAction(() => mutability := Writer)
                deps.forall(_.mutableToReader(self))

        private def isPartOf(binder: Type)(using Context): Boolean =
            find =
                new TypeAccumulator[Boolean]:
                    def apply(b: Boolean, t: Type) =
                        b or t.matchWith:
                            case CapturingType(p, refs): (refs `eq` self[Var]) or self(b, p)
                            case _: foldOver(b, t)

            find(False, binder)

        open def levelOK(elem: Capability)(using Context): Boolean =
            match elem.core:
            case ResultCap(binder) as core: rootLimit == None and isPartOf(binder.resType)
            case (_: GlobalCap): rootLimit == None
            case (core: ParamRef): isPartOf(core.binder.resType)
            case _:
                if owner.exists:
                    elemVis = elem.visibility
                    not elemVis.isProperlyContainedIn(owner) or nestedOK and elemVis.owner == owner
                else: True

        open def addDependent(cs: CaptureSet)(using Context, VarState): Boolean =
            (cs `eq` self) or cs.isUniversal or isConst or varState.canRecord and:
                includeDep(cs)
                True

        override open def disallowBadRoots(upto: Symbol)(handler: () => Context ?=> Unit)(using Context): Unit =
            rootLimit := upto
            super.disallowBadRoots(upto)(handler)

        override open def checkAddedElems(handler: Capability => Context ?=> Unit)(using Context): Unit =
            newElemAddedHandlers := handler :: newElemAddedHandlers
            super.checkAddedElems(handler)

        private var computingApprox := False

        def upperApprox(origin: CaptureSet)(using Context): CaptureSet =
            """ Roughly: the intersection of all constant known supersets of this set.
                The aim is to find an as-good-as-possible constant set that is a superset
                of this set. The universal set {caps.any} is a sound fallback.
            """
            if isConst: self
            else if isUniversal or computingApprox: universal
            else if elems.exists(_.core == GlobalAny) and isReadOnly: shared
            else:
                computingApprox := True
                try:
                    approx = computeApprox(origin).ensuring(_.isConst)
                    if approx.elems.exists(_.isInstanceOf[ResultCap]):
                        ccState.approxWarnings += em"Capture set variable {self} gets upper-approximated\n                  |to existential variable from {approx}, using {{any}} instead."
                        universal
                    else: approx
                finally: computingApprox := False

        #[protected]# open def computeApprox(origin: CaptureSet)(using Context): CaptureSet =
            """ The intersection of all upper approximations of dependent sets"""
            deps.foldLeft(universal: CaptureSet)((acc, sup) => acc ** sup.upperApprox(self))

        open def solve()(using Context): Unit =  # OK here since we infer parameter types that get checked later
            """ Widen the variable's elements to its upper approximation and
                mark it as constant from now on. This is used for contra-variant type variables
                in the results of defs and vals.
            """
            CCState.withGlobalCapAsRoot:
                approx =  # local -> global
                    upperApprox(empty).map(GlobalCapToLocal(Origin.Unknown).inverse).showing(
                        i"solve {self} = {result}",
                        capt
                    )

                #println(i"solving var $this $approx ${approx.isConst} deps = ${deps.toList}")
                newElems = approx.elems -- elems
                witness object given_VarState extends VarState()
                if tryInclude(newElems, empty): markSolved(provisional = False)

        open def markSolved(provisional: Boolean)(using Context): Unit =
            """ Mark set as solved and propagate this info to all dependent sets"""
            solved := if provisional: ccState.iterationId else: Int.MaxValue
            deps.foreach(_.propagateSolved(provisional))
            if mutability == Writer and not maybeExclusive: mutability := Reader

        open def markIgnored()(using Context): Unit =
            """ Mark an empty capture set solved and ignored for printing"""
            assert(elems.isEmpty)
            markSolved(provisional = False)
            ignored := True

        # See Config.checkSkippedMaps
        var skippedMaps: Set[TypeMap] := Set.empty

        open def withDescription(description: String): {self} =
            self.description := self.description.join(" and ", description)
            self

        open def withElems(elems: Refs): Var =
            """ A Var with the given elems and the same owner as this Var. Used for error diagnsotcis."""
            Var(owner, elems, nestedOK)

        override open def optionalInfo(using Context): String =
            """ Adds variables to the ShownVars context property if that exists, which
                establishes a record of all variables printed in an error message.
                Returns variable `ids` under -Ycc-debug, and owner/nesting level info
                under -Yprint-level.
            """
            for vars in ctx.property(ShownVars): vars += self
            if not ctx.settings.YccDebug.value: ""
            else if isConst: ids + "(solved)"
            else: ids

        #[protected]# open def ids(using Context): String =
            """ Used for diagnostics and debugging: A string that traces the creation
                history of a variable by following source links. Each variable on the
                path is characterized by the variable's id and the first letter of the
                variable's class name. The path ends in a plain variable with letter `V` that
                is not derived from some other variable.
            """
            def descr = getClass.getSimpleName.nn.take(1)

            trail =
                self.matchWith:
                    case (dv: DerivedVar):
                        # A summary can show types with further variables; don't summarize those again
                        def summary =
                            if ctx.settings.YccVerbose.value and ctx.property(InSummary).isEmpty:
                                dv.summarize(using ctx.withProperty(InSummary, Some(())))
                            else: descr

                        s"{summary}{dv.source.ids}"
                    case _: descr

            s"{id}{trail}"

        override open def toString = s"Var{id}{elems}"
    end Var

    open class VarInTypeTree(override open val owner: Symbol, initialElems: Refs = emptyRefs, open val nestedOK: Boolean = True, open val isRefining: Boolean)(using #[@constructorOnly]# ictx: Context) extends Var(owner, initialElems, nestedOK):
        """ Variables created in types of inferred type trees"""
        open def normalizeLocalCaps()(using ctx: Context): Unit =
            """ Make sure that capset variables in types of vals and result types of
                non-anonymous functions contain only a single LocalCap, and furthermore
                that that LocalCap has as origin InDecl(owner), where owner is the val
                or def for which the type is defined. If the capture set does not satisfy
                this condition, create a LocalCap with the right origin and move other
                LocalCaps to its hidden set.
                Note: This currently does not apply to classified or read-only LocalCaps.
            """
            if not nestedOK and not owner.isAnonymousFunction:
                var inDeclRoots :=
                    elems.filter:
                        case (elem: LocalCap): elem.origin == Origin.InDecl(owner)
                        case _: False

                oldElems = elems
                elems := inDeclRoots
                witness val given_VarState: VarState = VarState.Closed()
                for elem in oldElems:
                    def fail = i"attempting to add {elem} to {self}"

                    def hideIn(ac: LocalCap): Boolean =
                        if not elem.tryClassifyAs(ac.hiddenSet.classifier): False
                        else if isRefining:
                            # If a variable is added by addCaptureRefinements in a synthetic
                            # refinement of a class type, don't do level checking. The problem is
                            # that the variable might be matched against a type that does not have
                            # a refinement, in which case LocalCaps of the class definition would
                            # leak out in the corresponding places. This will fail level checking.
                            # The disallowBadRoots override below has a similar reason.
                            # TODO: We should instead mark the variable as impossible to instantiate
                            # and drop the refinement later in the inferred type.
                            # Test case is drop-refinement.scala.
                            True
                        else if ac.acceptsLevelOf(elem):
                            ac.hiddenSet.add(elem)
                            True
                        else:
                            capt.println:
                                i"level failure when subsuming in a LocalCap, cannot add {elem} with {elem.levelOwner} to {owner} / {fail}"
                            False

                    match elem:
                    case (elem: LocalCap):
                        if elem.origin != Origin.InDecl(owner):
                            isSubsumed = inDeclRoots.exists(root => hideIn(root.asInstanceOf[LocalCap]))
                            if not isSubsumed:
                                fc = LocalCap(owner, Origin.InDecl(owner, elem.origin.contributingFields))
                                assert(fc.tryClassifyAs(elem.hiddenSet.classifier), fail)
                                if hideIn(fc):
                                    inDeclRoots += fc
                                    elems += fc
                                else: elems += elem
                    case _: elems += elem

        override open def disallowBadRoots(upto: Symbol)(handler: () => Context ?=> Unit)(using Context) =
            """ Variables that represent refinements of class parameters can have the universal
                capture set, since they represent only what is the result of the constructor.
                Test case: Without that tweak, logger.scala would not compile.
            """
            if not isRefining: super.disallowBadRoots(upto)(handler)

    abstract class DerivedVar(owner: Symbol, initialElems: Refs)(using @constructorOnly ctx: Context) extends Var(owner, initialElems):
        """ A variable that is derived from some other variable via a map or filter."""
        override open def levelOK(elem: Capability)(using Context): Boolean = True

        # For debugging: A trace where a set was created. Note that logically it would make more
        # sense to place this variable in Mapped, but that runs afoul of the initialization checker.
        # val stack = if debugSets && this.isInstanceOf[Mapped] then (new Throwable).getStackTrace().take(20) else null

        def source: Var
        """ The variable from which this variable is derived"""

        mutability := source.mutability
        addAsDependentTo(source)

        override open def associateWithStateful()(using Context): CaptureSet = self
        """ Mutability is same as in source, except for readOnly"""

        override open def mutableToReader(origin: CaptureSet)(using Context): Boolean =
            super.mutableToReader(origin) and ((origin `eq` source) or source.mutableToReader(self))

        override open def propagateSolved(provisional: Boolean)(using Context) =
            if source.isConst and not isConst: markSolved(provisional)

        # ----------- Longest path recording -------------------------

        open def summarize(using Context): String = getClass.toString
        """ Summarize set when displaying a propagation path"""

        open def pathLength: Int =
            """ The length of the path of DerivedVars ending in this set"""
            match source:
            case (source: DerivedVar): source.pathLength + 1
            case _: 1

        open def path: List[DerivedVar] =
            """ The path of DerivedVars ending in this set"""
            match source:
            case (source: DerivedVar): self :: source.path
            case _: self :: Nil

        if ctx.settings.YccLog.value or util.Stats.enabled: ctx.run.nn.recordPath(pathLength, path)
    end DerivedVar

    class BiMapped #[private[CaptureSet]]# (val source: Var, val bimap: BiTypeMap, initialElems: Refs)(using @constructorOnly ctx: Context) extends DerivedVar(source.owner, initialElems):
        """ A mapping where the type map is required to be a bijection.
            Parameters as in Mapped.
        """
        if debugVars and id == debugTarget: println(i"variable {id} is derived from {source}")

        override def tryInclude(elem: Capability, origin: CaptureSet)(using Context, VarState): Boolean =
            if origin `eq` source:
                mappedElem = bimap.mapCapability(elem)
                accountsFor(mappedElem) or addNewElem(mappedElem)
            else if accountsFor(elem): True
            else:
                # Propagate backwards to source. The element will be added then by another
                # forward propagation from source that hits the first branch `if origin eq source then`.
                printOnAssertionError(i"fail while prop backwards tryInclude {elem} of {elem.getClass} from {self} # {id} / {self.summarize} to {source} # {source.id}"):
                    reporting.trace(i"prop backwards {elem} from {self} # {id} to {source} # {source.id} via {summarize}"):
                        source.tryInclude(bimap.inverse.mapCapability(elem), self)

        override def computeApprox(origin: CaptureSet)(using Context): CaptureSet =
            """ For a BiTypeMap, supertypes of the mapped type also constrain
                the source via the inverse type mapping and vice versa. That is, if
                 B = f(A) and B <: C, then A <: f^-1(C), so C should flow into
                the upper approximation of A.
                Conversely if A <: C2, then we also know that B <: f(C2).
                These situations are modeled by the two branches of the conditional below.
            """
            supApprox = super.computeApprox(self)
            if source `eq` origin: supApprox.map(bimap.inverse)
            else: source.upperApprox(self).map(bimap) ** supApprox

        override def isMaybeSet: Boolean = bimap.isInstanceOf[MaybeMap]
        override def toString = s"BiMapped{id}({source}, elems = {elems})"
        override def summarize(using Context) = bimap.summarize
        override def repr(using Context): Name = source.repr
    end BiMapped

    open class Filtered #[private[CaptureSet]]# (open val source: Var, open val p: Context ?=> Capability => Boolean)(using @constructorOnly ctx: Context) extends DerivedVar(source.owner, source.elems.filter(p)):
        """ A variable with elements given at any time as { x <- source.elems | p(x) }"""
        # Filtered elements have to be back-propagated to source.
        # Elements that don't satisfy `p` are not allowed.
        override open def tryInclude(elem: Capability, origin: CaptureSet)(using Context, VarState): Boolean =
            if accountsFor(elem): True
            else if origin `eq` source: not p(elem) or addNewElem(elem)
            else if p(elem): source.tryInclude(elem, self)
            else: failWith(IncludeFailure(self, elem))

        override open def computeApprox(origin: CaptureSet)(using Context): CaptureSet =
            if source `eq` origin:
                # it's a filter of origin, so not a superset of `origin`,
                # therefore don't contribute to the intersection.
                universal
            else: source.upperApprox(self).filter(p)

        override open def toString = s"{getClass.getSimpleName}{id}({source}, elems = {elems})"
    end Filtered

    open class Diff(source: Var, other: Const)(using Context) extends Filtered(source, not other.accountsFor(_))
    """ A variable with elements given at any time as { x <- source.elems | !other.accountsFor(x) }"""

    open class Union(cs1: CaptureSet, cs2: CaptureSet)(using Context) extends Var(initialElems = cs1.elems ++ cs2.elems):
        addAsDependentTo(cs1)
        addAsDependentTo(cs2)
        mutability := cs1.mutability | cs2.mutability

        override open def tryInclude(elem: Capability, origin: CaptureSet)(using Context, VarState): Boolean =
            if accountsFor(elem): True
            else if (origin `eq` cs1) or (origin `eq` cs2): super.tryInclude(elem, origin)
            else:
                not cs1.isConst and cs1.tryInclude(elem, origin) or not cs2.isConst and cs2.tryInclude(elem, origin)
                or addIfHiddenOrFail(elem)

        override open def mutableToReader(origin: CaptureSet)(using Context): Boolean =
            super.mutableToReader(origin) and:
                if (origin `eq` cs1) or (origin `eq` cs2): True
                else if cs1.isConst and cs1.mutability == Writer: cs2.mutableToReader(self)
                else if cs2.isConst and cs2.mutability == Writer: cs1.mutableToReader(self)
                else: True

        override open def propagateSolved(provisional: Boolean)(using Context) =
            if cs1.isConst and cs2.isConst and not isConst: markSolved(provisional)
    end Union

    open class Intersection(cs1: CaptureSet, cs2: CaptureSet)(using Context) extends Var(initialElems = elemIntersection(cs1, cs2)):
        addAsDependentTo(cs1)
        addAsDependentTo(cs2)
        deps += cs1
        deps += cs2
        mutability := cs1.mutability & cs2.mutability

        override open def tryInclude(elem: Capability, origin: CaptureSet)(using Context, VarState): Boolean =
            inIntersection =
                if origin `eq` cs1: cs2.accountsFor(elem)
                else if origin `eq` cs2: cs1.accountsFor(elem)
                else: True

            not inIntersection or accountsFor(elem)
            or TypeComparer.atomicOp(addNewElem(elem) and ((origin `eq` cs1) or cs1.tryInclude(elem, self)) and ((origin `eq` cs2) or cs2.tryInclude(elem, self)))

        override open def mutableToReader(origin: CaptureSet)(using Context): Boolean =
            super.mutableToReader(origin) and ((origin `eq` cs1) or cs1.mutableToReader(self))
            and ((origin `eq` cs2) or cs2.mutableToReader(self))

        override open def computeApprox(origin: CaptureSet)(using Context): CaptureSet =
            if (origin `eq` cs1) or (origin `eq` cs2):
                # it's a combination of origin with some other set, so not a superset of `origin`,
                # therefore don't contribute to the intersection.
                universal
            else: CaptureSet(elemIntersection(cs1.upperApprox(self), cs2.upperApprox(self)))

        override open def propagateSolved(provisional: Boolean)(using Context) =
            if cs1.isConst and cs2.isConst and not isConst: markSolved(provisional)
    end Intersection

    def elemIntersection(cs1: CaptureSet, cs2: CaptureSet)(using Context): Refs =
        cs1.elems.filter(cs2.accountsFor) ++ cs2.elems.filter(cs1.accountsFor)

    open class HiddenSet(initialOwner: Symbol, open val owningCap: LocalCap)(using @constructorOnly ictx: Context) extends Var(initialOwner):
        """ A capture set variable used to record the references hidden by a local root,
            The elems and deps members are repurposed as follows:
              elems: Set of hidden references
              deps : Set of hidden sets for which the local root owning this set
                     is a hidden element.
            Hidden sets may become aliases of other hidden sets, which means that
            reads and writes of elems go to the alias.
            If H is an alias of R.hidden for some local root R then:
              H.elems == {R}
              H.deps = {R.hidden}
            This encoding was chosen because it relies only on the elems and deps fields
            which are already subject through snapshotting and rollbacks in VarState.
            It's advantageous if we don't need to deal with other pieces of state there.
        """
        # Updated by anchorCaps in CheckCaptures, but owner can be changed only
        # if it was NoSymbol before.
        var givenOwner: Symbol := initialOwner
        override open def owner = givenOwner

        open val derivedCaps = new EqHashMap[Type, LocalCap]
        """ The LocalCaps generated by derivedLocalCap, indexed by prefix"""

        #assert(id != 3)

        description := i"of elements subsumed by an `any` in {initialOwner}"

        open def add(elem: Capability)(using ctx: Context, vs: VarState): Unit =
            """ Add element to hidden set."""
            assert(elem `ne` owningCap)
            includeElem(elem)

        override open def processElems[T](f: Refs => T): T =
            """ Apply function `f` to `elems` while setting `elems` to empty for the
                duration. This is used to escape infinite recursions if two Freshs
                refer to each other in their hidden sets.
            """
            savedElems = elems
            elems := emptyRefs
            try: f(savedElems)
            finally: elems := savedElems
    end HiddenSet

    def mappedSet(r: Capability, tm: TypeMap, variance: Int)(using Context): CaptureSet =
        """ Extrapolate tm(r) according to `variance`. Let r1 be the result of tm(r).
              - If r1 is a tracked capability, return {r1}
              - If r1 has an empty capture set, return {}
              - Otherwise,
                  - if the variance is covariant, return r1's capture set
                  - if the variance is contravariant, return {}
                  - Otherwise assertion failure
        """
        match tm.mapCapability(r):
        case (c: CoreCapability): c.captureSet
        case (c: Capability): c.singletonCaptureSet
        case (cs: CaptureSet, exact):
            if cs.isAlwaysEmpty or exact or variance > 0: cs
            else if variance < 0: CaptureSet.EmptyWithProvenance(r, cs)
            else: cs.maybe

    def mapRefs(xs: Refs, f: Capability => CaptureSet)(using Context): CaptureSet =
        """ Apply `f` to each element in `xs`, and join result sets with `++`"""
        ((empty: CaptureSet) /: xs)((cs, x) => cs ++ f(x))

    def mapRefs(xs: Refs, tm: TypeMap, variance: Int)(using Context): CaptureSet =
        """ Apply extrapolated `tm` to each element in `xs`, and join result sets with `++`"""
        mapRefs(xs, mappedSet(_, tm, variance))

    def subCapturesRange(arg1: TypeBounds, arg2: Type)(using Context): Boolean =
        """ Return true iff
             - arg1 is a TypeBounds >: CL T <: CH T of two capturing types with equal parents.
             - arg2 is a capturing type CA U
             - CH <: CA <: CL
            In other words, we can unify CL, CH and CA.
        """
        match arg1:
        case TypeBounds(CapturingType(lo, loRefs), CapturingType(hi, hiRefs)) if lo =:= hi:
            witness object given_VarState extends VarState()
            cs2 = arg2.captureSet
            hiRefs.subCaptures(cs2) and cs2.subCaptures(loRefs)
        case _: False

    trait IdentityCaptRefMap extends TypeMap
    """ A TypeMap that is the identity on capabilities"""

    case class IncludeFailure(cs: CaptureSet, elem: Capability, levelError: Boolean = False) extends Note, Showable:
        """ Failure indicating that `elem` cannot be included in `cs`"""
        private var myTrace: List[CaptureSet] := cs :: Nil
        def trace: List[CaptureSet] = myTrace

        def addToTrace(cs1: CaptureSet) =
            res = IncludeFailure(cs, elem, levelError)
            res.myTrace := cs1 :: self.myTrace
            res

        #assert(elem != GlobalFresh)
        #assert(!cs.elems.contains(GlobalFresh))

        override def showAsPrefix(using Context) =
            match cs:
            case (cs: Var): not cs.levelOK(elem) or cs.isBadRoot(elem) and elem.isInstanceOf[LocalCap]
            case _: False

        override def covers(other: Note)(using Context) =
            """ An include failure F1 covers another include failure F2 unless one
                of the following two conditons holds:
                 1. F2 strictly subsumes F1, which means they describe the same capture sets
                    and the element in F2 is more specific than the element in F1.
                 2. Both F1 and F2 are the empty set, but only F2 is an empty set synthesized
                    when comparing types with different box status
            """
            match other:
            case IncludeFailure(cs2, elem2, _) as other:
                def isStaticOwner(elem: Capability) =
                    match elem.core:
                    case (elem: TermRef): elem.symbol.moduleClass.isStaticOwner
                    case (elem: ThisType): elem.cls.isStaticOwner
                    case _: False

                strictlySubsumes2 =
                    cs.elems == cs2.elems
                    and (elem2.singletonCaptureSet.mightSubcapture(elem.singletonCaptureSet) or cs2.isInstanceOf[EmptyOfBoxed] and not cs.isInstanceOf[EmptyOfBoxed] or isStaticOwner(elem) and not isStaticOwner(elem2))

                not strictlySubsumes2
            case _: False

        def trailing(msg: String)(using Context): String = i"\n         |\n         |Note that {msg}."

        def leading(msg: String)(using Context): String =
            i"{msg}.\n         |The leakage occurred when trying to match the following types:\n         |\n         |"

        def render(using Context): String =
            msg =
                match cs:
                case (cs: Var):
                    def ownerStr = if not cs.description.isEmpty: "" else: cs.owner.qualString("which is owned by")
                    if not cs.levelOK(elem):
                        outlivesStr =
                            match elem:
                            case (ref: TermRef): i"{ref.symbol.maybeOwner.qualString("defined in")} outlives its scope:\n"
                            case _: " outlives its scope: "

                        leading:
                            i"Capability `{elem.showAsCapability}`{outlivesStr}it leaks into outer capture set {cs}{ownerStr}"
                    else if not elem.tryClassifyAs(cs.classifier):
                        trailing:
                            i"capability `{elem.showAsCapability}` is not classified as {cs.classifier}, therefore it\n                |cannot flow into capture set {cs} of {cs.classifier.name} elements"
                    else if cs.isBadRoot(elem):
                        match elem:
                        case (elem: LocalCap):
                            leading:
                                i"Local capability `{elem.showAsCapability}` created in {elem.ccOwner} outlives its scope:\n                      |It leaks into outer capture set {cs}{ownerStr}"
                        case _:
                            trailing(i"universal capability `{elem.showAsCapability}` cannot flow into capture set {cs}")
                    else: trailing(i"capability `{elem.showAsCapability}` cannot flow into capture set {cs}")
                case (cs: EmptyOfBoxed):
                    trailing:
                        val (boxed, unboxed) = if cs.tp1.isBoxed: (cs.tp1, cs.tp2) else: (cs.tp2, cs.tp1)
                        i"{cs.tp1} does not conform to {cs.tp2} because {boxed} is boxed but {unboxed} is not"
                case _:
                    def why =
                        reasons =
                            cs.elems.toList.collect:
                                case (c: LocalCap) if not c.acceptsLevelOf(elem):
                                    i"{elem}{elem.levelOwner.qualString("in")} is not visible from {c}{c.ccOwner.qualString("in")}"
                                case (c: LocalCap) if not elem.tryClassifyAs(c.hiddenSet.classifier):
                                    i"`{c}` is classified as {c.hiddenSet.classifier} but `{elem.showAsCapability}` is not"
                                case (c: ResultCap) if not c.subsumes(elem):
                                    toAdd = if elem.isTerminalCapability: "" else: " since that capability is not a SharedCapability"
                                    i"`{c}`, which is existentially bound in {c.originalBinder.resType}, cannot subsume `{elem.showAsCapability}`{toAdd}"

                        if reasons.isEmpty: "" else: reasons.mkString("\nbecause ", "\nand ", "")

                    trailing(i"capability `{elem.showAsCapability}` cannot flow into capture set {cs}{why}")

            def moduleExplanation(sym: Symbol, ref: CoreCapability): String =
                allElems = sym.info.captureSet.elems.toList
                val (rootElems, otherElems) = allElems.partition(_.isTerminalCapability)

                fields =
                    [field for case (rootElem: LocalCap) in rootElems.map(_.core) for field in rootElem.origin.contributingFields]

                shownElems = if otherElems.nonEmpty: otherElems else: allElems

                why =
                    if fields.nonEmpty and otherElems.isEmpty: i"contains fields {fields.map(_.show).mkString(", ")}"
                    else: i"uses capabilities {CaptureSet(*shownElems)}"

                i"\nNote that {sym} is a capability because it {why}"

            elemNote =
                match elem:
                case (elem: TermRef) if elem.symbol.`is`(Module): moduleExplanation(elem.symbol, elem)
                case (elem: ThisType) if elem.cls.`is`(Module): moduleExplanation(elem.cls.sourceModule, elem)
                case elem: ""

            msg ++ elemNote

        override def mentions = cs.elems + elem

        override def toText(printer: Printer): Text =
            inContext(printer.printerContext):
                if levelError: i"({elem} at wrong level for {cs} in {cs.owner.showLocated})"
                else if ctx.settings.YccDebug.value: i"{elem} cannot flow into {trace}"
                else: i"{elem} cannot flow into in {cs}"
    end IncludeFailure

    case class MutAdaptFailure(cs: CaptureSet, lo: Type = NoType, hi: Type = NoType) extends Note:
        """ Failure indicating that a read-only capture set of a stateful type cannot be
            widened to an exclusive set.
            @param  cs    the exclusive set in question
            @param  lo    the lower type of the orginal type comparison, or NoType if not known
            @param  hi    the upper type of the orginal type comparison, or NoType if not known
        """
        def render(using Context): String =
            def ofType(tp: Type) = if tp.exists: i"of the stateful type {tp}" else: "of a stateful type"
            i"\n         |\n         |Note that {cs} is an exclusive capture set {ofType(hi)},\n         |it cannot subsume a read-only capture set {ofType(lo)}."

        # Show only one failure of this kind
        override def covers(other: Note)(using Context) = other.isInstanceOf[MutAdaptFailure]
        override def mentions = cs.elems

    open class VarState:
        """ A VarState serves as a snapshot mechanism that can undo
            additions of elements or super sets if an operation fails
        """
        private var eqResultMap: util.SimpleIdentityMap[ResultCap, ResultCap] :=
            util.SimpleIdentityMap.empty
        """ A map from ResultCap values to other ResultCap values. If two result values
            `a` and `b` are unified, then `eqResultMap(a) = b` and `eqResultMap(b) = a`.
        """

        open def canRecord: Boolean = True
        """ Record elements, return whether this was allowed.
            By default, recording is allowed in regular but not in frozen states.
        """

        open def isOpen = True
        """ Does this state allow additions of elements to capture set variables?"""

        open def isSeparating = False

        open def addHidden(hidden: HiddenSet, elem: Capability)(using Context): Boolean =
            """ Add element to hidden set, recording it in elemsMap,
                return whether this was allowed. By default, recording is allowed
                but the special state VarState.Separate overrides this.
            """
            if hidden.isConst: False
            else:
                if not CCState.collapseLocalCaps: hidden.add(elem)(using ctx, self)
                True

        open def unify(c1: ResultCap, c2: ResultCap)(using Context): Boolean =  # (**)
            """ If root1 and root2 belong to the same binder but have different originalBinders
                it means that one of the roots was mapped to the binder of the other by a
                substBinder when comparing two method types. In that case we can unify
                the two roots1, provided none of the two roots have already been unified
                themselves. So unification must be 1-1.

                Note, see (**) below: We also allow unifications of results that have different ExprType
                binders. This is necessary because ExprTypes don't get updated with SubstBindingMaps.
                It's sound since ExprTypes always appear alone and at the top-level, so there is
                no problem with confusing results at different levels.
                See pos-customargs/captures/overrides.scala for a test case.
            """
            ((c1.binder `eq` c2.binder) or c1.binder.isInstanceOf[ExprType] and c2.binder.isInstanceOf[ExprType]) and (c1.originalBinder `ne` c2.originalBinder) and eqResultMap(c1) == None and eqResultMap(c2) == None and:
                eqResultMap := eqResultMap.updated(c1, c2).updated(c2, c1)
                TypeComparer.logUndoAction: () =>
                    eqResultMap.remove(c1)
                    eqResultMap.remove(c2)
                True

        private var seen: util.EqHashSet[Capability] := new util.EqHashSet

        open def ifNotSeen(ref: Capability)(pred: => Boolean): Boolean =
            """ Run test `pred` unless `ref` was seen in an enclosing `ifNotSeen` operation"""
            if seen.add(ref):
                try: pred
                finally: seen -= ref
            else: False

        override open def toString = "open varState"

    object VarState:
        open class Closed extends VarState:
            """ A class for states that do not allow to record elements or dependent sets.
                In effect this means that no new elements or dependent sets can be added
                in these states (since the previous state cannot be recorded in a snapshot)
                On the other hand, these states do allow by default local roots to
                subsume arbitrary types, which are then recorded in their hidden sets.
            """
            override open def canRecord = False
            override open def isOpen = False
            override open def toString = "closed varState"

        open class Separating extends Closed:
            """ A closed state that allows a local root to subsume a reference `r`
                only if `r` is already present in the hidden set of the instance.
                No new references can be added.
            """
            override open def addHidden(hidden: HiddenSet, elem: Capability)(using Context): Boolean = False
            override open def toString = "separating varState"
            override open def isSeparating = True

        def Separate(using Context): Separating = ccState.Separate
        """ The default Separating state"""

        def HardSeparate(using Context): Separating = ccState.HardSeparate
        """ Like Separate but in addition we assume that `any` never subsumes anything else.
            Used in `++` to not lose track of dependencies between function parameters.
        """

        trait Stateless extends VarState:
            """ A mixin trait that overrides the addHidden and unify operations to
                not depend in state.
            """
            override open def addHidden(hidden: HiddenSet, elem: Capability)(using Context): Boolean = True
            """ Allow adding hidden elements, but don't store them"""

            override open def unify(c1: ResultCap, c2: ResultCap)(using Context): Boolean = False
            """ Don't allow to unify result caps"""
        end Stateless

        open class Unrecorded extends VarState, Stateless:
            """ An open state that turns off recording of hidden elements (but allows
                adding them). Used in `addAsDependentTo`. Instantiated in ccState.Unrecorded.
            """
            override open def toString = "unrecorded varState"

        def Unrecorded(using Context): Unrecorded = ccState.Unrecorded

        open class ClosedUnrecorded extends Closed, Stateless:
            """ A closed state that turns off recording of hidden elements (but allows
                adding them). Used in `mightAccountFor`. Instantiated in ccState.ClosedUnrecorded.
            """
            override open def toString = "closed unrecorded varState"

        def ClosedUnrecorded(using Context): ClosedUnrecorded = ccState.ClosedUnrecorded
    end VarState

    def varState(using state: VarState): VarState = state
    """ The current VarState, as passed by the implicit context"""

    private abstract class NarrowingCapabilityMap(using Context) extends BiTypeMap:
        """ A template for maps on capabilities where f(c) <: c and f(f(c)) = c"""
        def apply(t: Type) = mapOver(t)
        #[protected]# def isSameMap(other: BiTypeMap) = other.getClass == getClass

        override def fuse(next: BiTypeMap)(using Context) =
            match next:
            case (next: Inverse) if isSameMap(next.inverse): Some(IdentityTypeMap)
            case (next: NarrowingCapabilityMap) if isSameMap(next): Some(self)
            case _: `None`

        open class Inverse extends BiTypeMap:
            open def apply(t: Type) = t  # since f(c) <: c, this is the best inverse
            override open def mapCapability(c: Capability): Capability = c
            open def inverse = self[NarrowingCapabilityMap]
            override open def toString = self[NarrowingCapabilityMap].toString ++ ".inverse"

            override open def fuse(next: BiTypeMap)(using Context) =
                match next:
                case (next: NarrowingCapabilityMap) if isSameMap(next.inverse): Some(IdentityTypeMap)
                case (next: NarrowingCapabilityMap) if isSameMap(next): Some(self)
                case _: `None`

        lazy val inverse = Inverse()
    end NarrowingCapabilityMap

    private class MaybeMap(using Context) extends NarrowingCapabilityMap:
        """ Maps `x` to `x?`"""
        override def mapCapability(c: Capability) = c.maybe
        override def toString = "Maybe"

    private class ReadOnlyMap(using Context) extends NarrowingCapabilityMap:
        """ Maps `x` to `x.rd`"""
        override def mapCapability(c: Capability) = c.readOnly
        override def toString = "ReadOnly"

    private class RestrictMap(val cls: ClassSymbol)(using Context) extends NarrowingCapabilityMap:
        override def mapCapability(c: Capability) = c.restrict(cls)
        override def toString = "Restrict"

        override def isSameMap(other: BiTypeMap) =
            match other:
            case (other: RestrictMap): cls == other.cls
            case _: False

    private class ExceptMap(val cls: ClassSymbol)(using Context) extends NarrowingCapabilityMap:
        """ Maps `x` to `x.except[cls]`"""
        override def mapCapability(c: Capability) = c.exclude(cls)
        override def toString = "Except"

        # TODO: once except carries a list of classes, fuse except[A] ∘ except[B] into one map;
        # distinct-cls excepts don't fuse today (sound, just unoptimized).
        override def isSameMap(other: BiTypeMap) =
            match other:
            case (other: ExceptMap): cls == other.cls
            case _: False

    #[ Not needed:
    def ofClass(cinfo: ClassInfo, argTypes: List[Type])(using Context): CaptureSet =
      CaptureSet.empty
        def captureSetOf(tp: Type): CaptureSet = tp match
          case tp: TypeRef if tp.symbol.is(ParamAccessor) =>
            def mapArg(accs: List[Symbol], tps: List[Type]): CaptureSet = accs match
              case acc :: accs1 if tps.nonEmpty =>
                if acc == tp.symbol then tps.head.captureSet
                else mapArg(accs1, tps.tail)
              case _ =>
                empty
            mapArg(cinfo.cls.paramAccessors, argTypes)
          case _ =>
            tp.captureSet
        val css =
          for
            parent <- cinfo.parents if parent.classSymbol == defn.RetainingClass
            arg <- parent.argInfos
          yield captureSetOf(arg)
        css.foldLeft(empty)(_ ++ _)
    ]#

    def ofInfo(c: Capability)(using Context): CaptureSet =
        """ The capture set of the type underlying the capability `c`"""
        match c:
        case Classified(c1, only, _ as `except`):
            # cheap check; classifier-dependent empties are dropped per-element downstream
            if only == defn.NothingClass: CaptureSet.empty
            else:
                cs0 = if only.isTopClassifier: c1.captureSetOfInfo else: c1.captureSetOfInfo.restrict(only)
                `except`.foldLeft(cs0)((s, e) => s.exclude(e))
        case ReadOnly(c1): c1.captureSetOfInfo.readOnly
        case Maybe(c1): c1.captureSetOfInfo.maybe
        case (c: RootCapability): c.singletonCaptureSet
        case (c: ParamRef) if not c.underlying.exists:
            # might happen during construction of lambdas, assume `{caps.any}` in this case,
            # so that `ref` will not seem subsumed by other capabilities in a `++`.
            universal
        case (c: TermRef) if isAssumedPure(c.symbol): CaptureSet.empty
        case (c: CoreCapability): ofType(c.underlying, followResult = ccConfig.useSpanCapset)

    def ofType(tp: Type, followResult: Boolean)(using Context): CaptureSet =
        """ Capture set of a type
            @param followResult  If true, also include capture sets of function results.
        """
        def recur(tp: Type): CaptureSet =
            trace(i"ofType {tp}, {tp.getClass} {followResult}", show = True):
                match tp.dealiasKeepAnnots:
                case (tp: TermRef): tp.captureSet
                case (tp: TermParamRef): tp.captureSet
                case (tp: (TypeRef | TypeParamRef)): if tp.derivesFromCapSet: tp.captureSet else: empty
                case CapturingType.OrRetains(parent, refs) as tp:
                    if parent.isBoxed and not tp.isBoxed: refs else: recur(parent) ++ refs
                case defn.RefinedFunctionOf(rinfo: MethodOrPoly) as tpd if followResult:  # pick up capture set from parent type
                    ofType(tpd.parent, followResult = False) ++ recur(rinfo.resType).freeInResult(rinfo)
                # add capture set of result
                # must be (pure) FunctionN type since ImpureFunctions have already
                # been eliminated in selector's dealias. Use capture set of result.
                case AppliedType(tycon, args) as tpd:
                    if followResult and defn.isNonRefinedFunction(tpd): recur(args.last)
                    else:
                        cs = recur(tycon)
                        match tycon.typeParams:
                        case (LambdaParam(tl, _) :: _) as tparams: cs.substParams(tl, args)
                        case _: cs
                case (tp: TypeProxy): recur(tp.superType)
                case AndType(tp1, tp2): recur(tp1) ** recur(tp2)
                case OrType(tp1, tp2): recur(tp1) ++ recur(tp2)
                case _: empty

        recur(tp)

    #.showing(i"capture set of $tp = $result", captDebug)

    def ofTypeDeeply(tp: Type, includeTypevars: Boolean = False, includeBoxed: Boolean = True)(using Context): CaptureSet =
        """ The deep capture set of a type is the union of all covariant occurrences of
            capture sets. Nested existential sets are approximated with `any`.
        """
        collect =
            new DeepTypeAccumulator[CaptureSet]:
                def capturingCase(acc: CaptureSet, parent: Type, refs: CaptureSet, boxed: Boolean) =
                    if includeBoxed or not boxed: self(acc, parent) ++ refs else: self(acc, parent)

                def abstractTypeCase(acc: CaptureSet, t: TypeRef, upperBound: Type) =
                    if t.derivesFromCapSet: t.singletonCaptureSet
                    else if includeTypevars and upperBound.isExactlyAny: LocalCap(Origin.DeepCS(t)).singletonCaptureSet
                    else: self(acc, upperBound)

        collect(CaptureSet.empty, tp)

    def isAssumedPure(sym: Symbol)(using Context): Boolean =  # sym is an enum $values array, which for backwards  # compatible reasons is an array, but should really be an IArray.
        """ Is `sym` assumed to be pure even though it would have a non-empty capture
            set by the normal rules?
        """
        sym.name == nme.DOLLAR_VALUES and sym.owner.`is`(Module) and sym.owner.companionClass.`is`(Enum)

    type AssumedContains = immutable.Map[TypeRef, SimpleIdentitySet[Capability]]
    val AssumedContains: Property.Key[AssumedContains] = Property.Key()

    def assumedContains(using Context): AssumedContains =
        ctx.property(AssumedContains).getOrElse(immutable.Map.empty)

    private val ShownVars: Property.Key[mutable.Set[Var]] = Property.Key()

    private val InSummary: Property.Key[Unit] = Property.Key()
    """ Set while printing the summary of a derived variable's map"""

    def withCaptureSetsExplained[T](op: Context ?=> T)(using ctx: Context): T =
        """ Perform `op`. Under -Ycc-debug, collect and print info about all variables reachable
            via `(_.deps)*` from the variables that were shown in `op`.
        """
        if ctx.settings.YccDebug.value:
            shownVars = mutable.Set[Var]()
            inContext(ctx.withProperty(ShownVars, Some(shownVars))):
                try: op
                finally:
                    reachable = mutable.Set[Var]()
                    todo = mutable.Queue[Var]() ++= shownVars
                    def incl(cv: Var): Unit = if not reachable.contains(cv): todo += cv
                    while todo.nonEmpty:
                        cv = todo.dequeue()
                        if not reachable.contains(cv):
                            reachable += cv
                            cv.deps.foreach:
                                case (cv: Var): incl(cv)
                                case _: ()
                            match cv:
                            case (cv: DerivedVar): incl(cv.source)
                            case _: ()
                    allVars = reachable.toArray.sortBy(_.id)
                    println(i"Capture set dependencies:")
                    for cv in allVars: println(i"  {cv.show.padTo(20, c' ')} :: {cv.deps.toList}%, %")
        else: op
end CaptureSet
