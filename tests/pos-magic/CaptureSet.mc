#> using options -Ystop-after:parser
# A port of CaptureSet.scala to test the parser at scale.

from dotty.tools.dotc.core import *
from .Types import *
from .Symbols import *
from .Flags import *
from .Contexts import *
from .Decorators import *
from .TypeOps import AvoidMap
from .Capabilities import *
from .Names import Name
from .NameKinds import CapsetName
from .Annotations import Annotation
from .StdNames import nme

from dotty.tools.dotc.config.Printers import capt, capt_debug
from dotty.tools.dotc.reporting import trace
from dotty.tools.dotc.reporting.Message import Note
from dotty.tools.dotc.printing.Texts import *
from dotty.tools.dotc.util import SimpleIdentitySet, MutableIdentitySet, Property, EqHashMap
from scala.collection import mutable, immutable
from scala.annotation import thread_unsafe, constructor_only
from scala.annotation.internal import sharable
from scala.compiletime import uninitialized

from .CCState import *

sealed trait CaptureSet extends Showable:
    """A class for capture sets. Capture sets can be constants or variables.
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
        """The elements of this capture set. For capture variables,
        the elements known so far.
        """

    private[CaptureSet] var my_mut : Mutability := Ignored0

    def mutability(using Context): Mutability =
        my_mut
    """The access kind of this captureSet."""

    def mutability_:=(x: Mutability): Unit =
        my_mut := x

    def associate_with_stateful()(using Context): CaptureSet
        """Mark this capture set as belonging to a Stateful type. Called when a new
        CapturingType is formed. This is different from the setter `mutability_:=`
        in that it can be defined with different behaviors:

         - set mutability to Writer (for normal Vars)
         - take mutability from the set's sources (for DerivedVars)
         - compute mutability on demand based on mutability of elements (for Consts)
        """

    def is_const(using Context): Boolean
    """Is this capture set constant (i.e. not an unsolved capture variable)?
    Solved capture variables count as constant.
    """

    def is_always_empty(using Context): Boolean
    """Is this capture set always empty? For unsolved capture variables, returns
    always False.
    """

    def is_provisionally_solved(using Context): Boolean
    """Is this set provisionally solved, so that another cc run might unfreeze it?"""

    def owner: Symbol
    """An optional owner, or NoSymbol if none exists. Used for diagnostics"""

    def drop_empties()(using Context): {self}
    """If this set is a variable: Drop capabilities that are known to be empty
    This is called during separation checking so that capabilities that turn
    out to be always empty because of conflicting classifiers don't contribute
    to peaks. We can't do it before that since classifiers are set during
    capture checking.
    """

    def is_not_empty: Boolean = not elems.is_empty
    """Is this capture set definitely non-empty?"""

    def maybe_id: Int = -1
    """If self is a Var, its `id`, otherwise -1"""

    def as_const(using Context): Const =
        """Convert to Const. @pre: is_const"""
        match self:
        case (c: Const): c
        case (v: Var):
            assert: v.is_const
            Const(v.elems)

    def as_var(using Context): Var =
        """Cast to variable. @pre: not is_const"""
        assert: not is_const
        as_instance_of[Var]

    def to_const: Const =
        """Convert to Const with current elements unconditionally"""
        match self:
        case (c: Const): c
        case (v: Var): Const(v.elems)

    def is_universal(using Context) = elems.contains(GlobalAny)
    """Does this capture set contain the root reference `caps.any` as element?"""

    def contains_terminal_capability(using Context) =
        """ Does this capture set contain a root capability `any` or `fresh` or
            a derived instance thereof as element?
        """
        elems.exists(_.is_terminal_capability)

    def contains_result_capability(using Context) =
        """ Does this capture set contain a ResultCap element? """
        elems.exists(_.core.is_instance_of[ResultCap])

    def contains_global_or_local_cap(using Context) =
        """ Does this capture set contain a GlobalCap or LocalCap, and at the same time
            does not contain a ResultCap?
        """
        elems.exists: elem =>
            match elem.core:
            case GlobalAny: True
            case (_: LocalCap): True
            case _: False

    def is_read_only(using Context): Boolean =
        elems.forall(_.is_read_only)

    def is_always_read_only(using Context): Boolean = is_const and is_read_only

    def is_exclusive(required: Boolean = False)(using Context): Boolean =
        """ Is capture set exclusive? If `required` is True, a variable capture set
            is forced to Writer mutability which makes it exclusive. Otherwise a set
            is exclusive if one of its elements is exclusive.
            Possible issue: If required is True, and the set is a constant, with
            multiple elements that each have a variable capture set,: we make
            the set exclusive by updating the first such variable capture set with
            Ignore mutability to have Write mutability. That makes the effect
            order dependent.
        """
        if required and not is_const and mutability == Ignored:
            mutability := Writer
        mutability == Writer
        or elems.exists(_.is_exclusive(required))

    def maybe_exclusive(using Context): Boolean =
        """ Similar to is_exclusive, but also includes capture set variables
            with unknown status.
        """
        reporting.trace(i"maybe exclusive {self}"):
            if is_const: elems.exists(_.maybe_exclusive)
            else: mutability != Reader

    def keep_always: Boolean = self.is_instance_of[EmptyWithProvenance]

    def fail_with(note: Note)(using Context): {False} =
        TypeComparer.add_error_note(note)
        False

    private[CaptureSet] def try_include(elem: Capability, origin: CaptureSet)(using Context, VarState): Boolean =
        """Try to include an element in this capture set.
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
        reporting.trace(i"try include {elem} in {self} # {maybe_id}"):
            accounts_for(elem) or add_new_elem(elem)

    private[CaptureSet] def try_include(new_elems: Refs, origin: CaptureSet)(using Context, VarState): Boolean =
        """Try to include all elements in `refs` to this capture set."""
        if new_elems.size == 0: True
        else if new_elems.size == 1: try_include(new_elems.nth(0), origin)
        else: TypeComparer.atomic_op(new_elems.forall(try_include(_, origin)))

    private[CaptureSet]
    def mutable_to_reader(origin: CaptureSet)(using Context): Boolean =
        if mutability == Writer: to_reader() else: True

    private[CaptureSet]
    def add_new_elem(elem: Capability)(using ctx: Context, vs: VarState): Boolean =
        """ Add an element to this capture set, assuming it is not already accounted for,
            and omitting any mapping or filtering.

            If the element itself cannot be added to the set for some reason, and the
            element is not the root capability, try instead to include its underlying
            capture set.
        """
        add_this_elem(elem)
        or not elem.is_terminal_capability
            and vs.is_open
            and:
                underlying = elem.capture_set_of_info
                res = if_not_tried(elem)(try_include(underlying.elems, self))
                if res: underlying.add_dependent(self)
                res

    private[CaptureSet]
    def add_this_elem(elem: Capability)(using Context, VarState): Boolean
        """ Add a specific element, assuming it is not already accounted for,
            and omitting any mapping or filtering, without possibility to backtrack
            to the underlying capture set.
        """

    private[CaptureSet]
    def to_reader()(using Context): Boolean

    private[CaptureSet]
    def add_if_hidden_or_fail(elem: Capability)(using ctx: Context, vs: VarState): Boolean =
        elems.exists(_.max_subsumes(elem, can_add_hidden = True))
        or elem.is_known_empty
        or fail_with(IncludeFailure(self, elem))

    private[CaptureSet] def add_dependent(cs: CaptureSet)(using Context, VarState): Boolean
        """ If self is a variable, add `cs` as a dependent set"""

    private[CaptureSet] def add_as_dependent_to(cs: CaptureSet)(using Context): {self} =
        """ If `cs` is a variable, add this capture set as one of its dependent sets"""
        cs.add_dependent(self)(using ctx, VarState.Unrecorded)
        self

    def accounts_for(x: Capability)(using ctx: Context)(using vs: VarState = VarState.Separate): Boolean =
        """ {x} <:< self   where <:< is subcapturing, but treating all variables
                           as frozen.
        """

        def debug_info(using Context) =
            suffix = if ctx.settings.YccVerbose.value: i" with {x.capture_set_of_info}" else: ""
            i"{self} accounts_for {x}{suffix}"

        def test(using Context) = reporting.trace(debug_info):
            TypeComparer.no_notes:  # Any failures in accounts_for should not lead to error notes
                elems.exists(_.subsumes(x))
                or: # Even though subsumes already follows capture_set_of_info, this is not enough.
                    # For instance x: C^{y, z}: neither y nor z subsumes x but {y, z} accounts for x.
                    not x.is_terminal_capability
                    and not x.core_type.derives_from_cap_set
                    and not (vs.is_separating and x.capture_set_of_info.contains_terminal_capability)
                        # in VarState.Separate, don't try to widen to `any` since that might succeed with {any} <: {any}
                        # and might therefore insert an element that is too unspecific.
                    and if_not_tried(x):
                        x.capture_set_of_info.sub_captures(self, VarState.Separate)

        match comparer:
        case (comparer: ExplainingTypeComparer): comparer.trace_indented(debug_info)(test)
        case _: test

    def might_account_for(x: Capability)(using Context): Boolean =
        """ spec:
            A more optimistic version of accounts_for, which does not take variable supersets
            of the `x` reference into account. A set might account for `x` if it accounts
            for `x` in a state where we assume all supersets of `x` have just the elements
            known at this point. On the other hand if x's capture set has no known elements,
            a set `cs` might account for `x` only if it subsumes `x` or it contains the
            root capability `any`.
        """
        reporting.trace(i"{self} might_account_for {x}, {x.capture_set_of_info}?", show = True):
            CCState.with_collapsed_local_caps:
                # TODO Can we drop with_collapsed_local_caps?. Without it we get errors in
                # LazyListIterable.scala.
                TypeComparer.no_notes:
                    elems.exists(_.subsumes(x)(using ctx)(using VarState.ClosedUnrecorded))
            or not x.is_terminal_capability
                and if_not_tried(x):
                    xelems = x.capture_set_of_info.elems
                    not xelems.is_empty and xelems.forall(might_account_for(_))

    def might_subcapture(that: CaptureSet)(using Context): Boolean =
        """ A more optimistic version of sub_captures used to choose one of two typing rules
            for selections and applications. `cs1 might_subcapture cs2` if `cs2` might account for
            every element currently known to be in `cs1`, and the same is not True in reverse
            when we compare elements of cs2 vs cs1.
        """
        elems.forall(that.might_account_for)
        and not that.elems.forall(self.might_account_for)

    def sub_captures(that: CaptureSet, vs: VarState)(using Context): Boolean =
        """ The subcapturing test, taking an explicit VarState."""
        sub_captures(that)(using ctx, vs)

    def sub_captures(that: CaptureSet)(using ctx: Context, vs: VarState = VarState()): Boolean =
        """ The subcapturing test, using a given VarState"""
        TypeComparer.in_nested_level:
            self1 = if vs.is_open: self.adapt_mutability(that) else: self
            if self1 == None: False
            else if self1 is not self:
                capt.println(i"WIDEN ro {self} with {self.mutability} <:< {that} with {that.mutability} to {self1}")
                self1.sub_captures(that, vs)
            else:
                print_on_assertion_error(i"error while subcap {self} <:< {that}"):
                    that.try_include(elems, self) and add_dependent(that)

    def =:= (that: CaptureSet)(using Context): Boolean =
        """ Two capture sets are considered =:= equal if they mutually subcapture each other
            in a frozen state.
        """
        self.sub_captures(that, VarState.Separate)
        and that.sub_captures(self, VarState.Separate)

    def adapt_mutability(that: CaptureSet)(using Context): CaptureSet | Null =
        m1 = self.mutability
        m2 = that.mutability
        if m1 == Writer and m2 == Reader: self.read_only
        else if m1 == Reader and m2 == Writer:
            if that.to_reader(): self else: None
        else: self

    def ++ (that: CaptureSet)(using Context): CaptureSet =
        """ The smallest capture set (via <:<) that is a superset of both
            `self` and `that`
        """
        if self.sub_captures(that, VarState.HardSeparate):
            if that.is_always_empty and self.keep_always: self else: that
        else if that.sub_captures(self, VarState.HardSeparate): self
        else if self.is_const and that.is_const: Const(self.elems ++ that.elems)
        else: Union(self, that)

    def ++ (that: CaptureSet.Const)(using Context): CaptureSet.Const =
        Const(self.elems ++ that.elems)

    def + (ref: Capability)(using Context): CaptureSet =
        """ The smallest superset (via <:<) of this capture set that also contains `ref`."""
        self ++ ref.singleton_capture_set

    def **(that: CaptureSet)(using Context): CaptureSet =
        """ The largest capture set (via <:<) that is a subset of both `self` and `that` """
        if self.sub_captures(that, VarState.Closed()): self
        else if that.sub_captures(self, VarState.Closed()): that
        else if self.is_const and that.is_const: Const(elem_intersection(self, that))
        else: Intersection(self, that)

    def -- (that: CaptureSet.Const)(using Context): CaptureSet =
        """ The largest subset (via <:<) of this capture set that does not account for
            any of the elements in the constant capture set `that`
        """
        if self.is_const:
            elems1 = elems.filter(not that.accounts_for(_))
            if elems1.size == elems.size: self else: Const(elems1)
        else:
            if that.is_always_empty: self else: Diff(as_var, that)

    def - (ref: Capability)(using Context): CaptureSet =
        """ The largest subset (via <:<) of this capture set that does not account for `ref`"""
        self -- ref.singleton_capture_set

    def filter(p: Context ?=> Capability => Boolean)(using Context): CaptureSet =
        """ The largest subset (via <:<) of this capture set that only contains elements
            for which `p` is True.
        """
        if self.is_const:
            elems1 = elems.filter(p)
            if elems1 == elems: self
            else: Const(elems.filter(p))
        else:
            match self:
            case (fs: Filtered): Filtered(fs.source, ref => fs.p(ref) and p(ref))
            case _: Filtered(as_var, p)

    def map(tm: TypeMap)(using Context): CaptureSet =
        """ Capture set obtained by applying `tm` to all elements of the current capture set
            and joining the results. If the current capture set is a variable we handle this as
            follows:
            - If the map is a BiTypeMap, and CCState.map_vars is True,
                the same transformation is applied to all future additions of new elements.
                We try to fuse with previous maps to avoid long paths of BiTypeMapped sets.
            - If the map is a BiTypeMap, and CCState.map_vars is False,
                return the original capture set if all current elements are invariant
                under the mapping; otherwise freeze the set (i.e. make it provisionally
                solved) and return the mapped elements as a constant set,  This mode is
                necessary for bootstrap when we create capset variables the first time.
            - If the map is some other map that maps the current set of elements
                to itself, return the current var. We implicitly assume that the map
                will also map any elements added in the future to themselves. This assumption
                can be tested to hold by setting the cc_config.check_skipped_maps setting to True.
            - If the map is some other map that does not map all elements to themselves,
                freeze the current set (i.e. make it provisionally solved) and return
                the mapped elements as a constant set.
        """
        match tm:
        case (tm: BiTypeMap):
            mapped_elems = elems.map(tm.map_capability(_))
            if is_const:
                if mapped_elems == elems: self
                else: Const(mapped_elems)
            else if cc_state.map_vars:
                def unfused =
                    if debug_vars:
                        try: BiMapped(as_var, tm, mapped_elems)
                        except AssertionError:
                            println(i"error while mapping {self}")
                            raise
                    else: BiMapped(as_var, tm, mapped_elems)
                match self:
                case (bm: BiMapped) if match bm.bimap.fuse(tm):
                    case Some(fused: BiTypeMap): BiMapped(bm.source, fused, mapped_elems)
                case _: unfused
            else if mapped_elems == elems: self
            else:
                # The map changes existing elements but cannot be installed for future
                # additions (map_vars == False). Freeze the set and return the mapped
                # elements as a constant set.
                as_var.mark_solved(provisional = True)
                Const(mapped_elems)
        case (tm: IdentityCaptRefMap):
            self
        case (tm: AvoidMap) if self.is_instance_of[HiddenSet]:
            self
        case _:
            mapped = map_refs(elems, tm, tm.variance)
            if mapped.elems == elems:
                if cc_config.check_skipped_maps and not is_const: as_var.skipped_maps += tm
                self
            else:
                if not is_const: as_var.mark_solved(provisional = True)
                mapped

    def subst_params(tl: BindingType, to: List[Type])(using Context) =
        """ A mapping resulting from substituting parameters of a BindingType to a list of types"""
        map(Substituters.SubstParamsMap(tl, to))

    def maybe(using Context): CaptureSet = map(MaybeMap())

    def restrict(cls: ClassSymbol)(using Context): CaptureSet =
        if cls.is_top_classifier: self # identity, as in Capability.restrict
        else: map(RestrictMap(cls))

    def exclude(cls: ClassSymbol)(using Context): CaptureSet = map(ExceptMap(cls))

    def read_only(using Context): CaptureSet =
        res = map(ReadOnlyMap())
        if mutability != Ignored: res.mutability := Reader
        res

    def trans_classifiers(using Context): Classifiers =
        def elem_classifiers =
            elems.map(_.trans_classifiers).fold_left(ClassifiedAs(Nil)): join_classifiers
        if cc_state.is_sep_check:
            drop_empties()
            elem_classifiers
        else if is_const:
            elem_classifiers
        else:
            UnknownClassifier

    def is_known_disjoint_from(cls: ClassSymbol)(using Context): Boolean =
        """ Is every element of this set provably free of parts classified under `cls`?
            Like `trans_classifiers`, refuses to answer for unsolved variables, whose
            elements can still grow.
        """
        def elems_disjoint = elems.forall(_.is_known_disjoint_from(cls))
        if cc_state.is_sep_check:
            drop_empties()
            elems_disjoint
        else if is_const:
            elems_disjoint
        else:
            False

    def try_classify_as(cls: ClassSymbol)(using Context): Boolean =
        elems.forall(_.try_classify_as(cls))

    def adopt_classifier(cls: ClassSymbol)(using Context): Unit =
        for elem in elems:
            match elem.strip_read_only:
            case (localcap: LocalCap):
                localcap.adopt_classifier(cls, freeze = is_const)
            case _:
                pass

    def free_in_result(mt: MethodicType)(using Context): CaptureSet =
        """ All capabilities of this set except those Termrefs and LocalCaps that
            are bound by `mt`.
        """
        filter:
            case TermParamRef(binder, _): binder is not mt
            case ResultCap(binder): binder is not mt
            case _: True

    private[CaptureSet]
    def is_bad_root(root_limit: Symbol | Null, elem: Capability)(using Context): Boolean =
        """ A bad root `elem` is inadmissible as a member of this set. What is a bad roots depends
            on the value of `root_limit`.
            If the limit is None, all capture roots are good.
            If the limit is NoSymbol, all local roots are good, but
            `caps.any`, `caps.fresh` and Result roots are bad.
            If the limit is some other symbol, global and result roots are bad, as well as
            all local roots that are contained (via cc_owner) in `root_limit`.
        """
        if root_limit == None: False
        else: match elem.core:
            case (_: GlobalCap | ResultCap): True
            case (elem: LocalCap): elem.cc_owner.is_contained_in(root_limit)
            case _: False

    def disallow_bad_roots(upto: Symbol)(handler: () => Context ?=> Unit)(using Context): Unit =
        """Invoke `handler` if this set has (or later acquires) a bad root capability.
        Local roots count as good as long as their cc_owner is outside `upto`.
        If `upto` is NoSymbol, all local roots are admitted.
        """
        check_added_elems: elem =>
            if is_bad_root(upto, elem): handler()

    def check_added_elems(handler: Capability => Context ?=> Unit)(using Context): Unit =
        """Invoke handler for each element currently in the set and each element
        added to it in the future.
        """
        elems.foreach: elem =>
            handler(elem)

    def ensure_wellformed(handler: Capability => Context ?=> Unit)(using Context): {self} =
        """Invoke handler on the elements to ensure wellformedness of the capture set.
        The handler might add additional elements to the capture set.
        """
        elems.foreach: handler(_)
        self

    private[CaptureSet] def upper_approx(origin: CaptureSet)(using Context): CaptureSet
        """An upper approximation of this capture set, i.e. a constant set that is
        subcaptured by this set. If the current set is a variable
        it is the intersection of all upper approximations of known supersets
        of the variable.
        The upper approximation is meaningful only if it is constant. If not,
        `upper_approx` can return an arbitrary capture set variable.
        `upper_approx` is used in `solve`.
        """

    private[CaptureSet] def propagate_solved(provisional: Boolean)(using Context): Unit =
        ()
    """Assuming set this set depends on was just solved to be constant, propagate this info
    to this set. This might result in the set being solved to be constant
    itself.
    """

    def with_description(description: String): CaptureSet
        """This capture set with a description that tells where it comes from"""

    def description: String
        """The provided description (set via `with_description`) for this capture set or else: ""
        """

    def optional_info(using Context): String =
        """More info enabled by -Y flags"""
        ""

    override def to_text(printer: Printer): Text =
        printer.to_text_capture_set(self) ~~ description

    def process_elems[T](f: Refs => T): T =
        f(elems)
    """Apply function `f` to the elements. Typically used for printing.
    Overridden in HiddenSet so that we don't run into infinite recursions
    """

object CaptureSet:
    type Refs = SimpleIdentitySet[Capability]
    type Vars = SimpleIdentitySet[Var]
    type Deps = MutableIdentitySet[CaptureSet]

    enum Mutability:
        derive CanEqual
        case Writer, Reader, Ignored

        def | (that: Mutability): Mutability =
            if self == that: self
            else if self == Ignored or that == Ignored: Ignored
            else if self == Reader or that == Reader: Reader
            else: Writer

        def & (that: Mutability): Mutability =
            if self == that: self
            else if self == Ignored: that
            else if that == Ignored: self
            else if self == Reader: that
            else: self

    from Mutability import *

    private val debug_sets = False
        """If set to `True`, capture stack traces that tell us where sets are created"""

    val empty_refs: Refs = SimpleIdentitySet.empty

    @sharable # sharable since the set is empty, so mutability won't be set
    val empty: CaptureSet.Const = Const(empty_refs)
        """The empty capture set `{}`"""

    @sharable # sharable since the set is empty, so mutability won't be re-set
    val empty_of_stateful: CaptureSet.Const =
        """The empty capture set `{}` of a Stateful type, with Reader status"""
        cs = Const(empty_refs)
        cs.mutability := Mutability.Reader
        cs

    class EmptyOfBoxed(val tp1: Type, val tp2: Type) extends Const(empty_refs):
        override def description = "{} of boxed mismatch"
        override def to_string = "{} of boxed mismatch"

    def universal(using Context): Const =
        Const(SimpleIdentitySet(GlobalAny))
    """The universal capture set `{caps.any}`"""

    def shared(using Context): Const =
        GlobalAny.read_only.singleton_capture_set
    """The shared capture set `{caps.any.rd}`"""

    @sharable private[dotc] val Pending = Const(SimpleIdentitySet.empty)

    def apply(elems: *Capability)(using Context): Const =
        """Used as a recursion brake"""
        if elems.is_empty: empty
        else:
            for elem in elems:
                assert(elem.is_wellformed, i"not a trackable ref: {elem}")
            Const(SimpleIdentitySet(*elems))

    def apply(elems: Refs)(using Context): Const =
        if elems.is_empty: empty else: Const(elems)

    class Const(val elems: Refs, descr: String = "") extends CaptureSet:
        """The subclass of constant capture sets with given elements `elems`"""
        def is_const(using Context) = True
        def is_always_empty(using Context) = elems.is_empty
        def is_provisionally_solved(using Context) = False

        def add_this_elem(elem: Capability)(using Context, VarState): Boolean =
            add_if_hidden_or_fail(elem)
            or:
                if self.is_provisionally_solved:
                    capt.println(i"Cannot add {elem} to provisionally solved {self}")
                False

        def to_reader()(using Context) = fail_with(MutAdaptFailure(self))

        def add_dependent(cs: CaptureSet)(using Context, VarState) = True

        def upper_approx(origin: CaptureSet)(using Context): CaptureSet = self

        def with_description(description: String): Const = Const(elems, description)

        def owner = NoSymbol

        def drop_empties()(using Context) = self

        private var is_complete := True

        def associate_with_stateful()(using Context): CaptureSet =
            if elems.is_empty: empty_of_stateful
            else:
                is_complete := False # delay computation of Mutability status
                self

        override def mutability(using Context): Mutability =
            if not is_complete:
                my_mut := if maybe_exclusive: Writer else: Reader
                is_complete := True
            my_mut

        def description = descr

        override def to_string = elems.to_string
    end Const

    case class EmptyWithProvenance(ref: Capability, mapped: CaptureSet) extends Const(SimpleIdentitySet.empty):
        override def optional_info(using Context): String =
            if ctx.settings.YccDebug.value
            : i" under-approximating the result of mapping {ref} to {mapped}"
            else: ""

    private def cap_implied_by_capability(parent: Type, sym: Symbol, variance: Int)(using Context): Capability =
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
        def is_array_from_scala_package =
            parent.class_symbol == defn.ArrayClass
            and cc_config.strict_mutability
            and variance >= 0
            and sym.is_contained_in(defn.ScalaPackageClass)
        if parent.derives_from_stateful
            and parent.derives_from_cap_trait(defn.Caps_ExclusiveCapability)
            and not is_array_from_scala_package
        : GlobalAny.read_only
        else: GlobalAny

    class CSImpliedByCapability(parent: Type, sym: Symbol, variance: Int)(using @constructor_only ctx: Context)
    extends Const(SimpleIdentitySet(cap_implied_by_capability(parent, sym, variance))):
        """The same as {caps.any} but generated implicitly for references of Capability subtypes.
        @param parent   the type to which the capture set will be attached
        @param sym      the symbol carrying that type
        @param variance the variance in which `parent` appears in the type of `sym`
        """

    @sharable
    object Fluid extends Const(empty_refs):
        """A special capture set that gets added to the types of symbols that were not
        themselves capture checked, in order to admit arbitrary corresponding capture
        sets in subcapturing comparisons. Similar to platform types for explicit
        nulls, this provides more lenient checking against compilation units that
        were not yet compiled with capture checking on.
        """
        override def is_always_empty(using Context) = False
        override def add_this_elem(elem: Capability)(using Context, VarState) = True
        override def to_reader()(using Context) = True
        override def accounts_for(x: Capability)(using Context)(using VarState): Boolean = True
        override def might_account_for(x: Capability)(using Context): Boolean = True
        override def mutability_=(x: Mutability): Unit = ()
        override def to_string = "<fluid>"
    end Fluid

    inline val debug_vars =
        False
    """If True emit info when var with id debug_target is created or gets a new element"""
    inline val debug_target = 1745

    class Var(initial_owner: Symbol = NoSymbol, initial_elems: Refs = empty_refs, nested_ok: Boolean = True)(using @constructor_only ictx: Context) extends CaptureSet:
        """The subclass of captureset variables with given initial elements
        @param initial_owner  the initial owner. This is the real owner, except that
                             it can be change in HiddenSets. Used for level checking
                             if different from NoSymbol.
        @param initial_elems  the initial elements
        @param nested_ok      relevant only if owner != NoSymbol. If True the set accepts
                             elements that are directly owned by owner.
        """

        override def owner = initial_owner

        val id =
            """A unique identification number for diagnostics"""
            ccs = cc_state
            ccs.var_id += 1
            ccs.var_id

        override def maybe_id = id

        # assert(id != 8, self)

        private var solved: Int := 0
            """A variable is solved if it is aproximated to a from-then-on constant set.
            Interpretation:
              0              not solved
              Int.MaxValue   definitively solved
              n > 0          provisionally solved in iteration n
            """

        private var ignored := False
            """A variable that indicates that a solved empty capture set should be ignored
            when printing error messages. Capturing types with ignored capsets are printed
            like their parents.
            """


        private[CaptureSet] var my_elems: Refs := initial_elems
            """The elements currently known to be in the set"""


        if debug_vars and id == debug_target:
            println(i"###INIT ELEMS of {id} of class {get_class} in {initial_owner}, {nested_ok} to {initial_elems}")

        def elems: Refs = my_elems
        def elems_:=(refs: Refs): Unit =
            if debug_vars and id == debug_target:
                println(i"###SET ELEMS of {id} to {refs}")
            my_elems = refs

        val deps: Deps = new MutableIdentitySet[CaptureSet]
            """The sets currently known to be dependent sets (i.e. new additions to this set
            are propagated to these dependent sets.)
            """

        def associate_with_stateful()(using Context): CaptureSet =
            mutability := Writer
            self

        def is_const(using Context) = solved >= cc_state.iteration_id
        def is_always_empty(using Context) = is_const and elems.is_empty
        def is_provisionally_solved(using Context): Boolean = solved > 0 and solved != Int.MaxValue
        def is_ignored: Boolean = ignored

        def is_maybe_set = False # overridden in BiMapped

        private var empties_dropped := False

        def drop_empties()(using Context): {self} =
            assert(cc_state.is_sep_check)
            if not empties_dropped:
                empties_dropped = True
                for elem in elems:
                    if elem.is_known_empty: elems -= elem
            self

        var new_elem_added_handlers: List[Capability => Context ?=> Unit] :=
            Nil
        """A list of handlers to be invoked when a new element is added to this set"""

        private[CaptureSet] var root_limit: Symbol | Null :=
            None
        """The limit deciding which capture roots are bad (i.e. cannot be contained in this set).
        @see is_bad_root for details.
        """

        def is_bad_root(elem: Capability)(using Context): Boolean =
            is_bad_root(root_limit, elem)

        private var my_classifier: ClassSymbol := defn.AnyClass
        def classifier: ClassSymbol = my_classifier

        private def narrow_classifier(cls: ClassSymbol)(using Context): Unit =
            new_classifier = least_classifier(classifier, cls)
            if new_classifier == defn.NothingClass:
                capt.println(i"conflicting classifications for {self}, was {classifier}, now {cls}")
            my_classifier = new_classifier

        override def adopt_classifier(cls: ClassSymbol)(using Context): Unit =
            if not classifier.is_sub_class(cls):# serves as recursion brake
                narrow_classifier(cls)
                super.adopt_classifier(cls)

        override def try_classify_as(cls: ClassSymbol)(using Context): Boolean =
            classifier.is_sub_class(cls)
            or super.try_classify_as(cls)
                and:
                    narrow_classifier(cls)
                    True

        var description: String := ""

        private var my_repr: Name? := None

        def repr(using Context): Name =
            """A represtentation of this capture set as a unique name. We print
            empty capture set variables in this representation. Bimapped sets have
            the representation of their source set.
            """
            if my_repr == None: my_repr := CapsetName.fresh()
            my_repr.nn

        private def check_skipped_maps(elem: Capability)(using Context): Unit =
            """Check that all maps recorded in skipped_maps map `elem` to itself
            or something subsumed by it.
            """
            for tm in skipped_maps:
                for elem1 in mapped_set(elem, tm, variance = 1).elems:
                    assert(elem.subsumes(elem1), i"Skipped map {tm.get_class} maps newly added {elem} to {elem1} in {self}")

        private[CaptureSet] def include_elem(elem: Capability)(using Context, VarState): Unit =
            if not elems.contains(elem):
                if debug_vars and id == debug_target:
                    println(i"###INCLUDE {elem} in {self}")
                    # new Error().print_stack_trace()
                elems += elem
                TypeComparer.log_undo_action: () =>
                    elems -= elem

        def include_dep(cs: CaptureSet)(using Context): Unit =
            if not deps.contains(cs):
                deps += cs
                TypeComparer.log_undo_action: () =>
                    deps -= cs

        def add_this_elem(elem: Capability)(using Context, VarState): Boolean =
            if is_const or not var_state.can_record:# Fail if variable is solved or given VarState is frozen
                add_if_hidden_or_fail(elem)
            else if not level_ok(elem):
                fail_with(IncludeFailure(self, elem, level_error = True))    # or `elem` is not visible at the level of the set.
            else if not elem.try_classify_as(classifier):
                # println(i"cannot classify {elem} as {classifier}, {elem.as_instance_of[CoreCapability].classifier}")
                fail_with(IncludeFailure(self, elem))
            else:
                # id == 108: assert(False, i"trying to add {elem} to {self}")
                assert(elem.is_wellformed, elem)
                assert(not self.is_instance_of[HiddenSet] or summon[VarState].is_separating, summon[VarState])
                print_on_assertion_error(i"error for incl {elem} in {self}, {summon[VarState].to_string}"):
                    include_elem(elem)
                new_elem_added_handlers.foreach: _(elem)
                norm_elem = if is_maybe_set: elem else: elem.strip_maybe
                # assert(id != 5 or elems.size != 3, self)
                res = deps.forall: dep =>
                    reporting.trace(i"forward {norm_elem} from {self} # {id} to {dep} # {dep.maybe_id} of class {dep.get_class.to_string}"):
                        dep.try_include(norm_elem, self)
                if cc_config.check_skipped_maps and res: check_skipped_maps(elem)
                if not res:
                    elems -= elem
                    TypeComparer.update_error_notes:
                        case (note: IncludeFailure): note.add_to_trace(self)
                res

        def to_reader()(using Context) =
            if is_const: fail_with(MutAdaptFailure(self))
            else:
                mutability := Reader
                TypeComparer.log_undo_action(() => mutability := Writer)
                deps.forall(_.mutable_to_reader(self))

        private def is_part_of(binder: Type)(using Context): Boolean =
            find = new TypeAccumulator[Boolean]:
                def apply(b: Boolean, t: Type) =
                    b or t.match_with:
                        case CapturingType(p, refs): refs is self[Var] or self(b, p)
                        case _: fold_over(b, t)
            find(False, binder)

        def level_ok(elem: Capability)(using Context): Boolean =
            match elem.core:
            case ResultCap(binder) as core:
                root_limit == None and is_part_of(binder.res_type)
            case (_: GlobalCap):
                root_limit == None
            case (core: ParamRef):
                is_part_of(core.binder.res_type)
            case _:
                if owner.exists:
                    elem_vis = elem.visibility
                    not elem_vis.is_properly_contained_in(owner)
                    or nested_ok and elem_vis.owner == owner
                else: True

        def add_dependent(cs: CaptureSet)(using Context, VarState): Boolean =
            (cs is self)
            or cs.is_universal
            or is_const
            or var_state.can_record
                and:
                    include_dep(cs)
                    True

        override def disallow_bad_roots(upto: Symbol)(handler: () => Context ?=> Unit)(using Context): Unit =
            root_limit = upto
            super.disallow_bad_roots(upto)(handler)

        override def check_added_elems(handler: Capability => Context ?=> Unit)(using Context): Unit =
            new_elem_added_handlers = handler :: new_elem_added_handlers
            super.check_added_elems(handler)

        private var computing_approx := False

        def upper_approx(origin: CaptureSet)(using Context): CaptureSet =
            """ spec:
                Roughly: the intersection of all constant known supersets of this set.
                The aim is to find an as-good-as-possible constant set that is a superset
                of this set. The universal set {caps.any} is a sound fallback.
            """
            if is_const:
                self
            else if is_universal or computing_approx:
                universal
            else if elems.exists(_.core == GlobalAny) and is_read_only:
                shared
            else:
                computing_approx := True
                try:
                    approx = compute_approx(origin).ensuring(_.is_const)
                    if approx.elems.exists(_.is_instance_of[ResultCap]):
                        cc_state.approx_warnings += em'''
                            Capture set variable {self} gets upper-approximated
                            to existential variable from {approx}, using {any} instead.
                            '''
                        universal
                    else: approx
                finally: computing_approx := False

        private[CaptureSet] def compute_approx(origin: CaptureSet)(using Context): CaptureSet =
            """The intersection of all upper approximations of dependent sets"""
            deps.fold_left(universal: CaptureSet): (acc, sup) =>
                acc ** sup.upper_approx(self)

        def solve()(using Context): Unit =
            """Widen the variable's elements to its upper approximation and
            mark it as constant from now on. This is used for contra-variant type variables
            in the results of defs and vals.
            """
            CCState.with_global_cap_as_root: # OK here since we infer parameter types that get checked later
                approx = upper_approx(empty)
                    .map(GlobalCapToLocal(Origin.Unknown).inverse)    # local -> global
                    .showing(i"solve {self} = {result}", capt)
                # println(i"solving var {self} {approx} {approx.is_const} deps = {deps.to_list}")
                new_elems = approx.elems -- elems
                witness val vs = VarState()
                if try_include(new_elems, empty):
                    mark_solved(provisional = False)

        def mark_solved(provisional: Boolean)(using Context): Unit =
            """Mark set as solved and propagate this info to all dependent sets"""
            solved := if provisional: cc_state.iteration_id else: Int.MaxValue
            deps.foreach: _.propagate_solved(provisional)
            if mutability == Writer and not maybe_exclusive: mutability := Reader

        def mark_ignored()(using Context): Unit =
            """Mark an empty capture set solved and ignored for printing"""
            assert(elems.is_empty)
            mark_solved(provisional = False)
            ignored = True

        # See Config.check_skipped_maps
        var skipped_maps: Set[TypeMap] := Set.empty

        def with_description(description: String): {self} =
            self.description := self.description.join(" and ", description)
            self

        def with_elems(elems: Refs): Var =
            Var(owner, elems, nested_ok)
        """A Var with the given elems and the same owner as this Var. Used for error diagnsotcis."""

        override def optional_info(using Context): String =
            """Adds variables to the ShownVars context property if that exists, which
            establishes a record of all variables printed in an error message.
            Returns variable `ids` under -Ycc-debug, and owner/nesting level info
            under -Yprint-level.
            """
            for vars in ctx.property(ShownVars): vars += self
            if not ctx.settings.YccDebug.value:""
            else if is_const: ids + "(solved)"
            else: ids

        private[CaptureSet] def ids(using Context): String =
            """Used for diagnostics and debugging: A string that traces the creation
            history of a variable by following source links. Each variable on the
            path is characterized by the variable's id and the first letter of the
            variable's class name. The path ends in a plain variable with letter `V` that
            is not derived from some other variable.
            """
            def descr = get_class.get_simple_name.nn.take(1)
            trail = match self:
                case (dv: DerivedVar):
                    def summary = if ctx.settings.YccVerbose.value: dv.summarize else: descr
                    s"{summary}{dv.source.ids}"
                case _: descr
            s"{id}{trail}"
        override def to_string = s"Var{id}{elems}"
    end Var

    class VarInTypeTree(override val owner: Symbol, initial_elems: Refs = empty_refs, val nested_ok: Boolean = True, is_refining: Boolean)(using @constructor_only ictx: Context)
    extends Var(owner, initial_elems, nested_ok):
        """Variables created in types of inferred type trees"""

        def normalize_local_caps()(using ctx: Context): Unit =
            """Make sure that capset variables in types of vals and result types of
            non-anonymous functions contain only a single LocalCap, and furthermore
            that that LocalCap has as origin InDecl(owner), where owner is the val
            or def for which the type is defined. If the capture set does not satisfy
            this condition, create a LocalCap with the right origin and move other
            LocalCaps to its hidden set.
            """
            if not nested_ok and not owner.is_anonymous_function:
                var in_decl_roots := elems.filter:
                    case (elem: LocalCap): elem.origin == Origin.InDecl(owner)
                    case _: False
                old_elems = elems
                elems := in_decl_roots
                witness val vs: VarState = VarState.Closed()
                for elem in old_elems:
                    def fail = i"attempting to add {elem} to {self}"

                    def hide_in(ac: LocalCap): Boolean =
                        if not elem.try_classify_as(ac.hidden_set.classifier):
                            False
                        else if is_refining:
                            # If a variable is added by add_capture_refinements in a synthetic
                            # refinement of a class type, don't do level checking. The problem is
                            # that the variable might be matched against a type that does not have
                            # a refinement, in which case LocalCaps of the class definition would
                            # leak out in the corresponding places. This will fail level checking.
                            # The disallow_bad_roots override below has a similar reason.
                            # TODO: We should instead mark the variable as impossible to instantiate
                            # and drop the refinement later in the inferred type.
                            # Test case is drop-refinement.scala.
                            True
                        else if ac.accepts_level_of(elem):
                            ac.hidden_set.add(elem)
                            True
                        else:
                            capt.println(i"level failure when subsuming in a LocalCap, cannot add {elem} with {elem.level_owner} to {owner} / {fail}")
                            False

                    match elem:
                    case (elem: LocalCap):
                        if elem.origin != Origin.InDecl(owner):
                            is_subsumed = in_decl_roots.exists: root =>
                                hide_in(root.as_instance_of[LocalCap])
                            if not is_subsumed:
                                fc = LocalCap(owner, Origin.InDecl(owner, elem.origin.contributing_fields))
                                assert(fc.try_classify_as(elem.hidden_set.classifier), fail)
                                if hide_in(fc):
                                    in_decl_roots += fc
                                    elems += fc
                                else:
                                    elems += elem
                    case _:
                        elems += elem

        override def disallow_bad_roots(upto: Symbol)(handler: () => Context ?=> Unit)(using Context) =
            if not is_refining: super.disallow_bad_roots(upto)(handler)
        """Variables that represent refinements of class parameters can have the universal
        capture set, since they represent only what is the result of the constructor.
        Test case: Without that tweak, logger.scala would not compile.
        """
    end VarInTypeTree

    trait DerivedVar(owner: Symbol, initial_elems: Refs)(using @constructor_only ctx: Context)
    extends Var(owner, initial_elems):
        """A variable that is derived from some other variable via a map or filter."""

        override def level_ok(elem: Capability)(using Context): Boolean =
            True

        # For debugging: A trace where a set was created. Note that logically it would make more
        # sense to place this variable in Mapped, but that runs afoul of the initialization checker.
        # val stack = if debug_sets and self.is_instance_of[Mapped]: (new Throwable).get_stack_trace().take(20) else: None

        def source: Var
            """The variable from which this variable is derived"""

        mutability := source.mutability

        add_as_dependent_to(source)

        override def associate_with_stateful()(using Context): CaptureSet =
            self
        """Mutability is same as in source, except for read_only"""

        override def mutable_to_reader(origin: CaptureSet)(using Context): Boolean =
            super.mutable_to_reader(origin)
            and ((origin is source) or source.mutable_to_reader(self))

        override def propagate_solved(provisional: Boolean)(using Context) =
            if source.is_const and not is_const: mark_solved(provisional)

        # ----------- Longest path recording -------------------------

        def summarize(using Context): String =
            """ Summarize set when displaying a propagation path"""
            get_class.to_string

        def path_length: Int =
            """ The length of the path of DerivedVars ending in this set"""
            match source:
            case (source: DerivedVar): source.path_length + 1
            case _: 1

        def path: List[DerivedVar] =
            """ The path of DerivedVars ending in this set"""
            match source:
            case (source: DerivedVar): self :: source.path
            case _: self :: Nil

        if ctx.settings.YccLog.value or util.Stats.enabled:
            ctx.run.nn.record_path(path_length, path)

    end DerivedVar

    class BiMapped(val source: Var, val bimap: BiTypeMap, initial_elems: Refs)(using @constructor_only ctx: Context)
    extends DerivedVar(source.owner, initial_elems):
        """ A mapping where the type map is required to be a bijection.
            Parameters as in Mapped.
        """

        if debug_vars and id == debug_target:
            println(i"variable {id} is derived from {source}")

        override def try_include(elem: Capability, origin: CaptureSet)(using Context, VarState): Boolean =
            if origin is source:
                mapped_elem = bimap.map_capability(elem)
                accounts_for(mapped_elem) or add_new_elem(mapped_elem)
            else if accounts_for(elem):
                True
            else:
                # Propagate backwards to source. The element will be added: by another
                # forward propagation from source that hits the first branch `if origin is source: `.
                print_on_assertion_error(i"fail while prop backwards try_include {elem} of {elem.get_class} from {self} # {id} / {self.summarize} to {source} # {source.id}"):
                    reporting.trace(i"prop backwards {elem} from {self} # {id} to {source} # {source.id} via {summarize}"):
                        source.try_include(bimap.inverse.map_capability(elem), self)

        override def compute_approx(origin: CaptureSet)(using Context): CaptureSet =
            """For a BiTypeMap, supertypes of the mapped type also constrain
            the source via the inverse type mapping and vice versa. That is, if
             B = f(A) and B <: C,: A <: f^-1(C), so C should flow into
            the upper approximation of A.
            Conversely if A <: C2,: we also know that B <: f(C2).
            These situations are modeled by the two branches of the conditional below.
            """
            sup_approx = super.compute_approx(self)
            if source is origin:
                sup_approx.map(bimap.inverse)
            else:
                source.upper_approx(self).map(bimap) ** sup_approx

        override def is_maybe_set: Boolean = bimap.is_instance_of[MaybeMap]
        override def to_string = s"BiMapped{id}({source}, elems = {elems})"
        override def summarize(using Context) = bimap.summarize
        override def repr(using Context): Name = source.repr
    end BiMapped

    class Filtered(val source: Var, val p: Context ?=> Capability => Boolean)(using @constructor_only ctx: Context)
    extends DerivedVar(source.owner, source.elems.filter(p)):
        """A variable with elements given at any time as { x <- source.elems | p(x) }"""

        override def try_include(elem: Capability, origin: CaptureSet)(using Context, VarState): Boolean =
            if accounts_for(elem):
                True
            else if origin is source:
                not p(elem) or add_new_elem(elem)
            else:
                # Filtered elements have to be back-propagated to source.
                # Elements that don't satisfy `p` are not allowed.
                if p(elem): source.try_include(elem, self)
                else: fail_with(IncludeFailure(self, elem))

        override def compute_approx(origin: CaptureSet)(using Context): CaptureSet =
            if source is origin:
                # it's a filter of origin, so not a superset of `origin`,
                # therefore don't contribute to the intersection.
                universal
            else:
                source.upper_approx(self).filter(p)

        override def to_string = s"{get_class.get_simple_name}{id}({source}, elems = {elems})"
    end Filtered

    class Diff(source: Var, other: Const)(using Context)
    extends Filtered(source, not other.accounts_for(_))
    """ A variable with elements given at any time as { x <- source.elems | not other.accounts_for(x) } """

    class Union(cs1: CaptureSet, cs2: CaptureSet)(using Context)
    extends Var(initial_elems = cs1.elems ++ cs2.elems):
        add_as_dependent_to(cs1)
        add_as_dependent_to(cs2)
        mutability := cs1.mutability | cs2.mutability

        override def try_include(elem: Capability, origin: CaptureSet)(using Context, VarState): Boolean =
            if accounts_for(elem): True
            else if origin is cs1 or origin is cs2:
                super.try_include(elem, origin)
            else:
                not cs1.is_const and cs1.try_include(elem, origin)
                or not cs2.is_const and cs2.try_include(elem, origin)
                or add_if_hidden_or_fail(elem)

        override def mutable_to_reader(origin: CaptureSet)(using Context): Boolean =
            super.mutable_to_reader(origin)
            and:
                if (origin is cs1) or (origin is cs2): True
                else if cs1.is_const and cs1.mutability == Writer: cs2.mutable_to_reader(self)
                else if cs2.is_const and cs2.mutability == Writer: cs1.mutable_to_reader(self)
                else: True

        override def propagate_solved(provisional: Boolean)(using Context) =
            if cs1.is_const and cs2.is_const and not is_const: mark_solved(provisional)
    end Union

    class Intersection(cs1: CaptureSet, cs2: CaptureSet)(using Context)
    extends Var(initial_elems = elem_intersection(cs1, cs2)):
        add_as_dependent_to(cs1)
        add_as_dependent_to(cs2)
        deps += cs1
        deps += cs2
        mutability := cs1.mutability & cs2.mutability

        override def try_include(elem: Capability, origin: CaptureSet)(using Context, VarState): Boolean =
            in_intersection =
                if origin is cs1: cs2.accounts_for(elem)
                else if origin is cs2: cs1.accounts_for(elem)
                else: True
            not in_intersection
            or accounts_for(elem)
            or TypeComparer.atomic_op:
                add_new_elem(elem)
                and (origin is cs1 or cs1.try_include(elem, self))
                and (origin is cs2 or cs2.try_include(elem, self))

        override def mutable_to_reader(origin: CaptureSet)(using Context): Boolean =
            super.mutable_to_reader(origin)
            and ((origin is cs1) or cs1.mutable_to_reader(self))
            and ((origin is cs2) or cs2.mutable_to_reader(self))

        override def compute_approx(origin: CaptureSet)(using Context): CaptureSet =
            if origin is cs1 or origin is cs2:
                # it's a combination of origin with some other set, so not a superset of `origin`,
                # therefore don't contribute to the intersection.
                universal
            else:
                CaptureSet(elem_intersection(cs1.upper_approx(self), cs2.upper_approx(self)))

        override def propagate_solved(provisional: Boolean)(using Context) =
            if cs1.is_const and cs2.is_const and not is_const: mark_solved(provisional)
    end Intersection

    def elem_intersection(cs1: CaptureSet, cs2: CaptureSet)(using Context): Refs =
        cs1.elems.filter(cs2.accounts_for) ++ cs2.elems.filter(cs1.accounts_for)

    class HiddenSet(initial_owner: Symbol, val owning_cap: LocalCap)(using @constructor_only ictx: Context)
    extends Var(initial_owner):
        """A capture set variable used to record the references hidden by a local root,
        The elems and deps members are repurposed as follows:
          elems: Set of hidden references
          deps : Set of hidden sets for which the local root owning this set
                 is a hidden element.
        Hidden sets may become aliases of other hidden sets, which means that
        reads and writes of elems go to the alias.
        If H is an alias of R.hidden for some local root R: :
          H.elems == {R}
          H.deps := {R.hidden}
        This encoding was chosen because it relies only on the elems and deps fields
        which are already subject through snapshotting and rollbacks in VarState.
        It's advantageous if we don't need to deal with other pieces of state there.
        """

        # Updated by anchor_caps in CheckCaptures, but owner can be changed only
        # if it was NoSymbol before.
        var given_owner: Symbol := initial_owner

        override def owner = given_owner

        val derived_caps =
            new EqHashMap[Type, LocalCap]()
        """The LocalCaps generated by derived_local_cap, indexed by prefix"""

        # assert(id != 3)

        description := i"of elements subsumed by an `any` in {initial_owner}"

        def add(elem: Capability)(using ctx: Context, vs: VarState): Unit =
            """Add element to hidden set."""
            assert: elem is not owning_cap
            include_elem(elem)

        override def process_elems[T](f: Refs => T): T =
            """Apply function `f` to `elems` while setting `elems` to empty for the
            duration. This is used to escape infinite recursions if two Freshs
            refer to each other in their hidden sets.
            """
            saved_elems = elems
            elems := empty_refs
            try: f(saved_elems)
            finally: elems := saved_elems
    end HiddenSet

    def mapped_set(r: Capability, tm: TypeMap, variance: Int)(using Context): CaptureSet =
        """Extrapolate tm(r) according to `variance`. Let r1 be the result of tm(r).
          - If r1 is a tracked capability, return {r1}
          - If r1 has an empty capture set, return {}
          - Otherwise,
              - if the variance is covariant, return r1's capture set
              - if the variance is contravariant, return {}
              - Otherwise assertion failure
        """
        match tm.map_capability(r):
        case (c: CoreCapability): c.capture_set
        case (c: Capability): c.singleton_capture_set
        case (cs: CaptureSet, exact):
            if cs.is_always_empty or exact or variance > 0: cs
            else if variance < 0: CaptureSet.EmptyWithProvenance(r, cs)
            else: cs.maybe

    def map_refs(xs: Refs, f: Capability => CaptureSet)(using Context): CaptureSet =
        ((empty: CaptureSet) /: xs)((cs, x) => cs ++ f(x))
    """Apply `f` to each element in `xs`, and join result sets with `++`"""

    def map_refs(xs: Refs, tm: TypeMap, variance: Int)(using Context): CaptureSet =
        map_refs(xs, mapped_set(_, tm, variance))
    """Apply extrapolated `tm` to each element in `xs`, and join result sets with `++`"""

    def sub_captures_range(arg1: TypeBounds, arg2: Type)(using Context): Boolean =
        """ Return True iff
            - arg1 is a TypeBounds >: CL T <: CH T of two capturing types with equal parents.
            - arg2 is a capturing type CA U
            - CH <: CA <: CL
            In other words, we can unify CL, CH and CA.
        """
        match arg1:
        case TypeBounds(CapturingType(lo, lo_refs), CapturingType(hi, hi_refs)) if lo =:= hi:
            witness val vs = VarState()
            cs2 = arg2.capture_set
            hi_refs.sub_captures(cs2) and cs2.sub_captures(lo_refs)
        case _:
            False

    trait IdentityCaptRefMap extends TypeMap:
        """ A TypeMap that is the identity on capabilities. """

    case class IncludeFailure(cs: CaptureSet, elem: Capability, level_error: Boolean = False)
    extends Note, Showable:
        """ Failure indicating that `elem` cannot be included in `cs`
        """

        private var my_trace: List[CaptureSet] := cs :: Nil

        def trace: List[CaptureSet] = my_trace
        def add_to_trace(cs1: CaptureSet) =
            res = IncludeFailure(cs, elem, level_error)
            res.my_trace := cs1 :: self.my_trace
            res

        # assert(elem != GlobalFresh)
        # assert(not cs.elems.contains(GlobalFresh))

        override def show_as_prefix(using Context) =
            match cs:
            case (cs: Var):
                not cs.level_ok(elem)
                or cs.is_bad_root(elem) and elem.is_instance_of[LocalCap]
            case _:
                False

        override def covers(other: Note)(using Context) =
            """An include failure F1 covers another include failure F2 unless one
            of the following two conditons holds:
             1. F2 strictly subsumes F1, which means they describe the same capture sets
                and the element in F2 is more specific than the element in F1.
             2. Both F1 and F2 are the empty set, but only F2 is an empty set synthesized
                when comparing types with different box status
            """
            match other:
            case IncludeFailure(cs2, elem2, _) as other:
                def is_static_owner(elem: Capability) =
                    match elem.core:
                    case (elem: TermRef): elem.symbol.module_class.is_static_owner
                    case (elem: ThisType): elem.cls.is_static_owner
                    case _: False
                strictly_subsumes2 =
                    cs.elems == cs2.elems
                    and (elem2.singleton_capture_set.might_subcapture(elem.singleton_capture_set)
                        or cs2.is_instance_of[EmptyOfBoxed] and not cs.is_instance_of[EmptyOfBoxed]
                        or is_static_owner(elem) and not is_static_owner(elem2)
                        )
                not strictly_subsumes2
            case _: False

        def trailing(msg: String)(using Context): String =
            i"""

            Note that {msg}.
            """

        def leading(msg: String)(using Context): String =
            i"""
            {msg}
            The leakage occurred when trying to match the following types:

            """

        def render(using Context): String =
            msg = match cs:
                case (cs: Var):
                    def owner_str =
                        if not cs.description.is_empty:"" else: cs.owner.qual_string("which is owned by")
                    if not cs.level_ok(elem):
                        outlives_str =
                            match elem:
                            case (ref: TermRef): i"{ref.symbol.maybe_owner.qual_string("defined in")} outlives its scope:\n"
                            case _: " outlives its scope: "
                        leading:
                            i"""Capability `{elem.show_as_capability}`{outlives_str}it leaks into outer capture set {cs}{owner_str}"""
                    else if not elem.try_classify_as(cs.classifier):
                        trailing:
                            i"""capability `{elem.show_as_capability}` is not classified as {cs.classifier}, therefore it
                              |cannot flow into capture set {cs} of {cs.classifier.name} elements"""
                    else if cs.is_bad_root(elem):
                        match elem:
                        case (elem: LocalCap):
                            leading:
                                i"""Local capability `{elem.show_as_capability}` created in {elem.cc_owner} outlives its scope:
                                    |It leaks into outer capture set {cs}{owner_str}"""
                        case _:
                            trailing:
                                i"universal capability `{elem.show_as_capability}` cannot flow into capture set {cs}"
                    else:
                        trailing:
                            i"capability `{elem.show_as_capability}` cannot flow into capture set {cs}"
                case (cs: EmptyOfBoxed):
                    trailing:
                        val (boxed, unboxed) =
                            if cs.tp1.is_boxed: (cs.tp1, cs.tp2) else: (cs.tp2, cs.tp1)
                        i"{cs.tp1} does not conform to {cs.tp2} because {boxed} is boxed but {unboxed} is not"
                case _:
                    def why =
                        reasons = cs.elems.to_list.collect:
                            case (c: LocalCap) if not c.accepts_level_of(elem):
                                i"{elem}{elem.level_owner.qual_string("in")} is not visible from {c}{c.cc_owner.qual_string("in")}"
                            case (c: LocalCap) if not elem.try_classify_as(c.hidden_set.classifier):
                                i"`{c}` is classified as {c.hidden_set.classifier} but `{elem.show_as_capability}` is not"
                            case (c: ResultCap) if not c.subsumes(elem):
                                to_add = if elem.is_terminal_capability:"" else: " since that capability is not a SharedCapability"
                                i"`{c}`, which is existentially bound in {c.original_binder.res_type}, cannot subsume `{elem.show_as_capability}`{to_add}"
                        if reasons.is_empty:""
                        else: reasons.mk_string("\nbecause ", "\nand ", "")
                    trailing:
                        i"capability `{elem.show_as_capability}` cannot flow into capture set {cs}{why}"

            def module_explanation(sym: Symbol, ref: CoreCapability): String =
                all_elems = sym.info.capture_set.elems.to_list
                val (root_elems, other_elems) = all_elems.partition(_.is_terminal_capability)
                fields = [ field
                    for case (root_elem: LocalCap) in root_elems.map(_.core)
                    for field in root_elem.origin.contributing_fields
                ]
                shown_elems = if other_elems.non_empty: other_elems else: all_elems
                why =
                    if fields.non_empty and other_elems.is_empty:
                        i"contains fields {fields.map(_.show).mk_string(", ")}"
                    else:
                        i"uses capabilities {CaptureSet(*shown_elems)}"
                i"\nNote that {sym} is a capability because it {why}"

            elem_note = match elem:
                case (elem: TermRef) if elem.symbol `is` Module: module_explanation(elem.symbol, elem)
                case (elem: ThisType) if elem.cls `is` Module: module_explanation(elem.cls.source_module, elem)
                case elem: ""

            msg ++ elem_note
        end render

        override def mentions = cs.elems + elem

        override def to_text(printer: Printer): Text =
            in_context(printer.printer_context):
                if level_error:
                    i"({elem} at wrong level for {cs} in {cs.owner.show_located})"
                else if ctx.settings.YccDebug.value:
                    i"{elem} cannot flow into {trace}"
                else:
                    i"{elem} cannot flow into in {cs}"
    end IncludeFailure

    case class MutAdaptFailure(cs: CaptureSet, lo: Type = NoType, hi: Type = NoType) extends Note:
        """ Failure indicating that a read-only capture set of a stateful type cannot be
            widened to an exclusive set.
            @param  cs    the exclusive set in question
            @param  lo    the lower type of the orginal type comparison, or NoType if not known
            @param  hi    the upper type of the orginal type comparison, or NoType if not known
        """

        def render(using Context): String =
            def of_type(tp: Type) =
                if tp.exists: i"of the stateful type {tp}"
                else: "of a stateful type"
            i"""

            Note that {cs} is an exclusive capture set {of_type(hi)},
            it cannot subsume a read-only capture set {of_type(lo)}.
            """

        # Show only one failure of this kind
        override def covers(other: Note)(using Context) =
            other.is_instance_of[MutAdaptFailure]

        override def mentions = cs.elems

    class VarState:
        """A VarState serves as a snapshot mechanism that can undo
        additions of elements or super sets if an operation fails
        """

        private var eq_result_map: util.SimpleIdentityMap[ResultCap, ResultCap] :=
            util.SimpleIdentityMap.empty
        """A map from ResultCap values to other ResultCap values. If two result values
        `a` and `b` are unified,:`eq_result_map(a) = b` and `eq_result_map(b) = a`.
        """

        def can_record: Boolean =
            True
        """Record elements, return whether this was allowed.
        By default, recording is allowed in regular but not in frozen states.
        """

        def is_open =
            True
        """Does this state allow additions of elements to capture set variables?"""
        def is_separating = False

        def add_hidden(hidden: HiddenSet, elem: Capability)(using Context): Boolean =
            """Add element to hidden set, recording it in elems_map,
            return whether this was allowed. By default, recording is allowed
            but the special state VarState.Separate overrides self.
            """
            if hidden.is_const: False
            else:
                if not CCState.collapse_local_caps: hidden.add(elem)(using ctx, self)
                True

        def unify(c1: ResultCap, c2: ResultCap)(using Context): Boolean =
            """If root1 and root2 belong to the same binder but have different original_binders
            it means that one of the roots was mapped to the binder of the other by a
            subst_binder when comparing two method types. In that case we can unify
            the two roots1, provided none of the two roots have already been unified
            themselves. So unification must be 1-1.

            Note, see (**) below: We also allow unifications of results that have different ExprType
            binders. This is necessary because ExprTypes don't get updated with SubstBindingMaps.
            It's sound since ExprTypes always appear alone and at the top-level, so there is
            no problem with confusing results at different levels.
            See pos-customargs/captures/overrides.scala for a test case.
            """
            and c1.original_binder is not c2.original_binder
            and eq_result_map(c1) == None
            and eq_result_map(c2) == None
            and:
                eq_result_map = eq_result_map.updated(c1, c2).updated(c2, c1)
                TypeComparer.log_undo_action: () =>
                    eq_result_map.remove(c1)
                    eq_result_map.remove(c2)
                True

        private var seen: util.EqHashSet[Capability] := new util.EqHashSet

        def if_not_seen(ref: Capability)(pred: => Boolean): Boolean =
            """Run test `pred` unless `ref` was seen in an enclosing `if_not_seen` operation"""
            if seen.add(ref):
                try: pred finally: seen -= ref
            else: False

        override def to_string = "open var_state"

    object VarState:

        class Closed extends VarState:
            """A class for states that do not allow to record elements or dependent sets.
            In effect this means that no new elements or dependent sets can be added
            in these states (since the previous state cannot be recorded in a snapshot)
            On the other hand, these states do allow by default local roots to
            subsume arbitrary types, which are: recorded in their hidden sets.
            """
            override def can_record = False
            override def is_open = False
            override def to_string = "closed var_state"

        class Separating extends Closed:
            """A closed state that allows a local root to subsume a reference `r`
            only if `r` is already present in the hidden set of the instance.
            No new references can be added.
            """
            override def add_hidden(hidden: HiddenSet, elem: Capability)(using Context): Boolean = False
            override def to_string = "separating var_state"
            override def is_separating = True

        def Separate(using Context): Separating =
            cc_state.Separate
        """The default Separating state"""

        def HardSeparate(using Context): Separating =
            cc_state.HardSeparate
        """Like Separate but in addition we assume that `any` never subsumes anything else:.
        Used in `++` to not lose track of dependencies between function parameters.
        """

        trait Stateless extends VarState:
            """A mixin trait that overrides the add_hidden and unify operations to
            not depend in state.
            """

            override def add_hidden(hidden: HiddenSet, elem: Capability)(using Context): Boolean =
                True
            """Allow adding hidden elements, but don't store them"""

            override def unify(c1: ResultCap, c2: ResultCap)(using Context): Boolean =
                False
            """Don't allow to unify result caps"""
        end Stateless

        class Unrecorded extends VarState, Stateless:
            """An open state that turns off recording of hidden elements (but allows
            adding them). Used in `add_as_dependent_to`. Instantiated in cc_state.Unrecorded.
            """
            override def to_string = "unrecorded var_state"

        def Unrecorded(using Context): Unrecorded = cc_state.Unrecorded

        class ClosedUnrecorded extends Closed, Stateless:
            """A closed state that turns off recording of hidden elements (but allows
            adding them). Used in `might_account_for`. Instantiated in cc_state.ClosedUnrecorded.
            """
            override def to_string = "closed unrecorded var_state"

        def ClosedUnrecorded(using Context): ClosedUnrecorded = cc_state.ClosedUnrecorded

    end VarState

    def var_state(using state: VarState): VarState =
        state
    """The current VarState, as passed by the implicit context"""

    private trait NarrowingCapabilityMap(using Context) extends BiTypeMap:
        """A template for maps on capabilities where f(c) <: c and f(f(c)) = c"""
        def apply(t: Type) = map_over(t)

        private[CaptureSet] def is_same_map(other: BiTypeMap) = other.get_class == get_class

        override def fuse(next: BiTypeMap)(using Context) =
            match next:
            case (next: Inverse) if is_same_map(next.inverse): Some(IdentityTypeMap)
            case (next: NarrowingCapabilityMap) if is_same_map(next): Some(self)
            case _: None

        class Inverse extends BiTypeMap:
            def apply(t: Type) = t # since f(c) <: c, this is the best inverse
            override def map_capability(c: Capability): Capability = c
            def inverse = self[NarrowingCapabilityMap]
            override def to_string = self[NarrowingCapabilityMap].to_string ++ ".inverse"
            override def fuse(next: BiTypeMap)(using Context) =
                match next:
                case (next: NarrowingCapabilityMap) if is_same_map(next.inverse): Some(IdentityTypeMap)
                case (next: NarrowingCapabilityMap) if is_same_map(next): Some(self)
                case _: None

        lazy val inverse = Inverse()
    end NarrowingCapabilityMap

    private class MaybeMap(using Context) extends NarrowingCapabilityMap:
        """Maps `x` to `x?`"""
        override def map_capability(c: Capability) = c.maybe
        override def to_string = "Maybe"

    private class ReadOnlyMap(using Context) extends NarrowingCapabilityMap:
        """Maps `x` to `x.rd`"""
        override def map_capability(c: Capability) = c.read_only
        override def to_string = "ReadOnly"

    private class RestrictMap(val cls: ClassSymbol)(using Context) extends NarrowingCapabilityMap:
        override def map_capability(c: Capability) = c.restrict(cls)
        override def to_string = "Restrict"
        override def is_same_map(other: BiTypeMap) =
            match other:
            case (other: RestrictMap): cls == other.cls
            case _: False

    private class ExceptMap(val cls: ClassSymbol)(using Context) extends NarrowingCapabilityMap:
        """Maps `x` to `x.except[cls]`"""
        override def map_capability(c: Capability) = c.exclude(cls)
        override def to_string = "Except"
        # TODO: once except carries a list of classes, fuse except[A] ∘ except[B] into one map;
        # distinct-cls excepts don't fuse today (sound, just unoptimized).
        override def is_same_map(other: BiTypeMap) =
            match other:
            case (other: ExceptMap): cls == other.cls
            case _: False

    # Not needed:
    # def of_class(cinfo: ClassInfo, arg_types: List[Type])(using Context): CaptureSet =
    #     def capture_set_of(tp: Type): CaptureSet =
    #         match tp:
    #         case (tp: TypeRef) if tp.symbol.is(ParamAccessor):
    #             def map_arg(accs: List[Symbol], tps: List[Type]): CaptureSet =
    #                 match accs:
    #                 case acc :: accs1 if tps.non_empty:
    #                     if acc == tp.symbol: tps.head.capture_set
    #                     else: map_arg(accs1, tps.tail)
    #                 case _:
    #                     empty
    #             map_arg(cinfo.cls.param_accessors, arg_types)
    #         case _:
    #             tp.capture_set
    #     css = [ capture_set_of(arg)
    #         for parent in cinfo.parents
    #         if parent.class_symbol == defn.RetainingClass
    #         for arg in parent.arg_infos
    #     ]
    #     css.fold_left(empty)(_ ++ _)

    def of_info(c: Capability)(using Context): CaptureSet =
        """The capture set of the type underlying the capability `c`"""
        match c:
        case Classified(c1, only, exclude):
            # cheap check; classifier-dependent empties are dropped per-element downstream
            if only == defn.NothingClass: CaptureSet.empty
            else:
                cs0 = if only.is_top_classifier: c1.capture_set_of_info else: c1.capture_set_of_info.restrict(only)
                exclude.fold_left(cs0)((s, e) => s.exclude(e))
        case ReadOnly(c1):
            c1.capture_set_of_info.read_only
        case Maybe(c1):
            c1.capture_set_of_info.maybe
        case (c: RootCapability):
            c.singleton_capture_set
        case (c: ParamRef) if not c.underlying.exists:
            # might happen during construction of lambdas, assume `{caps.any}` in this case,
            # so that `ref` will not seem subsumed by other capabilities in a `++`.
            universal
        case (c: TermRef) if is_assumed_pure(c.symbol):
            CaptureSet.empty
        case (c: CoreCapability):
            of_type(c.underlying, follow_result = cc_config.use_span_capset)

    def of_type(tp: Type, follow_result: Boolean)(using Context): CaptureSet =
        """Capture set of a type
        @param follow_result  If True, also include capture sets of function results.
        """
        def recur(tp: Type): CaptureSet = trace(i"of_type {tp}, {tp.get_class} {follow_result}", show = True):
            match tp.dealias_keep_annots:
            case (tp: TermRef):
                tp.capture_set
            case (tp: TermParamRef):
                tp.capture_set
            case (tp: TypeRef | TypeParamRef):
                if tp.derives_from_cap_set: tp.capture_set
                else: empty
            case CapturingOrRetainsType(parent, refs) as tp:
                if parent.is_boxed and not tp.is_boxed: refs
                else: recur(parent) ++ refs
            case defn.RefinedFunctionOf(rinfo: MethodOrPoly) as tpd if follow_result:
                of_type(tpd.parent, follow_result = False)            # pick up capture set from parent type
                ++ recur(rinfo.res_type).free_in_result(rinfo)         # add capture set of result
            case AppliedType(tycon, args) as tpd:
                if follow_result and defn.is_non_refined_function(tpd):
                    recur(args.last)
                        # must be (pure) FunctionN type since ImpureFunctions have already
                        # been eliminated in selector's dealias. Use capture set of result.
                else:
                    cs = recur(tycon)
                    match tycon.type_params:
                    case (LambdaParam(tl, _) :: _) as tparams: cs.subst_params(tl, args)
                    case _: cs
            case (tp: TypeProxy):
                recur(tp.super_type)
            case AndType(tp1, tp2):
                recur(tp1) ** recur(tp2)
            case OrType(tp1, tp2):
                recur(tp1) ++ recur(tp2)
            case _:
                empty
        recur(tp)

    def of_type_deeply(tp: Type, include_typevars: Boolean = False, include_boxed: Boolean = True)(using Context): CaptureSet =
        """The deep capture set of a type is the union of all covariant occurrences of
        capture sets. Nested existential sets are approximated with `any`.
        """
        collect = new DeepTypeAccumulator[CaptureSet]:

            def capturing_case(acc: CaptureSet, parent: Type, refs: CaptureSet, boxed: Boolean) =
                if include_boxed or not boxed: self(acc, parent) ++ refs
                else: self(acc, parent)

            def abstract_type_case(acc: CaptureSet, t: TypeRef, upper_bound: Type) =
                if t.derives_from_cap_set: t.singleton_capture_set
                else if include_typevars and upper_bound.is_exactly_any: LocalCap(Origin.DeepCS(t)).singleton_capture_set
                else: self(acc, upper_bound)

        collect(CaptureSet.empty, tp)

    def is_assumed_pure(sym: Symbol)(using Context): Boolean =
        """Is `sym` assumed to be pure even though it would have a non-empty capture
        set by the normal rules?
        """
        sym.name == nme.DOLLAR_VALUES  # sym is an enum $values array, which for backwards
        and sym.owner `is` Module       # compatible reasons is an array, but should really be an IArray.
        and sym.owner.companion_class `is` Enum

    type AssumedContains = immutable.Map[TypeRef, SimpleIdentitySet[Capability]]
    val AssumedContains: Property.Key[AssumedContains] = Property.Key()

    def assumed_contains(using Context): AssumedContains =
        ctx.property(AssumedContains).get_or_else:(immutable.Map.empty)

    private val ShownVars: Property.Key[mutable.Set[Var]] = Property.Key()

    def with_capture_sets_explained[T](op: Context ?=> T)(using ctx: Context): T =
        '''
        Perform `op`. Under -Ycc-debug, collect and print info about all variables reachable
        via `(_.deps)*` from the variables that were shown in `op`.
        '''
        if ctx.settings.YccDebug.value:
            shown_vars = mutable.Set[Var]()
            in_context(ctx.with_property(ShownVars, Some(shown_vars))):
                try: op
                finally:
                    reachable = mutable.Set[Var]()
                    todo = mutable.Queue[Var]() ++= shown_vars
                    def incl(cv: Var): Unit =
                        if not reachable.contains(cv): todo += cv
                    while todo.non_empty:
                        cv = todo.dequeue()
                        if not reachable.contains(cv):
                            reachable += cv
                            cv.deps.foreach:
                                case (cv: Var): incl(cv)
                                case _: ()
                            match cv:
                            case (cv: DerivedVar): incl(cv.source)
                            case _: ()
                    all_vars = reachable.to_array.sort_by(_.id)
                    println(i"Capture set dependencies:")
                    for cv in all_vars:
                        println(i"  {cv.show.pad_to(20, ' ')} :: {cv.deps.to_list}%, %")
        else: op
end CaptureSet
