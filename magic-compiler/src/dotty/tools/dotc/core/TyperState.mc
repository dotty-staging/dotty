# package dotty.tools
# package dotc
# package core
from .Types import *
from .Contexts import *
from .util import SimpleIdentitySet
from .reporting import *
from .config import Config
from .config.Printers import constr
from .collection import mutable
from java.lang.ref import WeakReference
from .util import Stats, SimpleIdentityMap
from .Decorators import *
from scala.annotation.internal import sharable
from scala.compiletime import uninitialized

object TyperState:
    @sharable private var nextId: Int := 0

    def initialState() =
        TyperState().init(None, OrderingConstraint.empty).setReporter(new ConsoleReporter).setCommittable:
            True

    type LevelMap = SimpleIdentityMap[TypeVar, Integer]
    opaque type Snapshot = (Constraint, TypeVars, LevelMap)
    open class BadTyperStateAssertion(msg: String) extends AssertionError(msg)

    extension (ts: TyperState):
        def snapshot()(using Context): Snapshot = (ts.constraint, ts.ownedVars, ts.upLevels)

        def resetTo(state: Snapshot)(using Context): Unit =
            val (constraint, ownedVars, upLevels) = state
            for tv in ownedVars: if not ts.ownedVars.contains(tv): #[ tv has been instantiated ]# tv.resetInst(ts)
            ts.constraint := constraint
            ts.ownedVars := ownedVars
            ts.upLevels := upLevels

open class TyperState():
    from .TyperState import LevelMap, BadTyperStateAssertion
    private var myId: Int := uninitialized
    open def id: Int = myId
    private var previous: TyperState | Null := None
    private var myReporter: Reporter := uninitialized
    open def reporter: Reporter = myReporter

    open def setReporter(reporter: Reporter): {self} =
        myReporter := reporter
        self
    """ A fresh type state with the same constraint as this one and the given reporter"""

    private var myConstraint: Constraint := uninitialized
    open def constraint: Constraint = myConstraint

    open def constraint_=(c: Constraint)(using Context): Unit =
        if (Config.debugCheckConstraintsClosed and isGlobalCommittable): c.checkClosed()
        myConstraint := c
        if Config.checkConsistentVars and not ctx.reporter.errorsReported: c.checkConsistentVars()

    private var previousConstraint: Constraint := uninitialized
    private var myIsCommittable: Boolean := uninitialized
    open def isCommittable: Boolean = myIsCommittable

    open def setCommittable(committable: Boolean): {self} =
        self.myIsCommittable := committable
        self

    open def isGlobalCommittable: Boolean =
        isCommittable and:
            match previous:
            case None: True
            case p: p.isGlobalCommittable

    private var isCommitted: Boolean := uninitialized

    private var myOwnedVars: TypeVars := uninitialized
    """ The set of uninstantiated type variables which have this state as their owning state.

        Invariant:
         if `tstate.isCommittable` then
           `tstate.ownedVars.contains(tvar)` iff `tvar.owningState.get eq tstate`
    """

    open def ownedVars: TypeVars = myOwnedVars
    open def ownedVars_=(vs: TypeVars): Unit = myOwnedVars := vs
    private var upLevels: LevelMap := uninitialized

    private[core] open def init(previous: TyperState | Null, constraint: Constraint): {self} =
        """ Initializes all fields except reporter, isCommittable, which need to be
            set separately.
        """
        self.myId := TyperState.nextId
        TyperState.nextId += 1
        self.previous := previous
        self.myConstraint := constraint
        self.previousConstraint := constraint
        self.myOwnedVars := SimpleIdentitySet.empty
        self.upLevels := SimpleIdentityMap.empty
        self.isCommitted := False
        self

    open def fresh(reporter: Reporter = StoreReporter(self.reporter, fromTyperState = True), committable: Boolean = self.isCommittable): TyperState =
        """ A fresh typer state with the same constraint as this one."""
        util.Stats.record("TyperState.fresh")
        ts = TyperState().init(self, self.constraint).setReporter(reporter).setCommittable(committable)
        ts.upLevels := upLevels
        ts

    open def uninstVars: collection.Seq[TypeVar] = constraint.uninstVars
    """ The uninstantiated variables"""

    open def nestingLevel(tv: TypeVar): Int =
        """ The nestingLevel of `tv` in this typer state"""
        own = upLevels(tv)
        if own == None: tv.initNestingLevel else: own.intValue()

    open def setNestingLevel(tv: TypeVar, level: Int) =
        """ Set the nestingLevel of `tv` in this typer state
            @pre this level must be smaller than `tv.initNestingLevel`
        """
        assert(level < tv.initNestingLevel)
        upLevels := upLevels.updated(tv, level)

    open def uncommittedAncestor: TyperState =
        """ The closest ancestor of this typer state (including possibly this typer state itself)
            which is not yet committed, or which does not have a parent.
        """
        match previous:
        case None: self
        case p if isCommitted: p.uncommittedAncestor
        case _: self

    open def commit()(using Context): Unit =
        """ Commit `this` typer state by copying information into the current typer state,
            where "current" means contextual, so meaning `ctx.typerState`.
            In addition (1) the owning state of undetermined or temporarily instantiated
            type variables changes from this typer state to the current one. (2) Variables
            that were temporarily instantiated in the current typer state are permanently
            instantiated instead.

            A note on merging: An interesting test case is isApplicableSafe.scala. It turns out that this
            requires a context merge using the new `&` operator. Sequence of actions:
            1) Typecheck argument in typerstate 1.
            2) Cache argument.
            3) Evolve same typer state (to typecheck other arguments, say)
               leading to a different constraint.
            4) Take typechecked argument in same state.

           It turns out that the merge is needed not just for
           isApplicableSafe but also for (e.g. erased-lubs.scala) as well as
           many parts of dotty itself.
        """
        Stats.record("typerState.commit")
        assert(isCommittable, s"{self} is not committable")
        assert(not isCommitted, s"{self} is already committed")
        targetState = ctx.typerState
        nothingToCommit = (constraint `eq` targetState.constraint) and not reporter.hasUnreportedMessages
        # Committing into an already committed TyperState usually doesn't make
        # sense since it means the constraints and messages we're committing won't be propagated
        # further, but it can happen if the targetState gets captured in a reported
        # Message, because forcing that Message might involve creating and
        # committing new TyperStates into the captured one after it's been committed.
        assert(
            not targetState.isCommitted or nothingToCommit or targetState.reporter.hasErrors or targetState.reporter.hasWarnings,
            s"Attempt to commit {self} into already committed {targetState}"
        )
        reporter.flush()
        setCommittable(False)
        if constraint `ne` targetState.constraint:
            Stats.record("typerState.commit.new constraint")
            constr.println:
                i"committing {self} to {targetState}, fromConstr = {constraint}, toConstr = {targetState.constraint}"
            if targetState.constraint `eq` previousConstraint:
                targetState.constraint := constraint
                if not ownedVars.isEmpty: ownedVars.foreach(targetState.includeVar)
            else: targetState.mergeConstraintWith(self)
        # Fast path: a fresh typer state shares its `upLevels` map by reference with
        # the state it was forked from (see `fresh`, which does `ts.upLevels = upLevels`).
        # If the speculative typing committed here did not lower any type variable's
        # nesting level, `upLevels` and `targetState.upLevels` are backed by the same
        # storage and this merge is a guaranteed no-op (every binding already holds the
        # level the target has). Skipping it avoids an O(n^2) rescan on every commit --
        # `foreachBinding` over the whole map times a linear-scan `nestingLevel`/
        # `setNestingLevel` per binding -- which otherwise dominates typer time for
        # macro/inline-heavy code that forks and commits many typer states while
        # carrying many level-lowered type variables.
        if not upLevels.sameBindings(targetState.upLevels):
            upLevels.foreachBinding: (tv, level) =>
                if level < targetState.nestingLevel(tv): targetState.setNestingLevel(tv, level)
        targetState.gc()
        isCommitted := True
        ownedVars := SimpleIdentitySet.empty

    open def ensureNotConflicting(other: Constraint)(using Context): Unit =
        """ Ensure that this constraint does not associate different TypeVars for the
            same type lambda than the `other` constraint. Do this by renaming type lambdas
            in this constraint and its predecessors where necessary.
        """
        conflicting = constraint.domainLambdas.filter(constraint.hasConflictingTypeVarsFor(_, other))
        for tl in conflicting:
            tl1 = constraint.ensureFresh(tl)
            for case (tvar: TypeVar, pref1) in tl.paramRefs.map(constraint.typeVarOfParam).lazyZip(tl1.paramRefs):
                tvar.setOrigin(pref1)
            var ts := self
            while ts.constraint.domainLambdas.contains(tl):
                ts.constraint := ts.constraint.subst(tl, tl1)
                ts := ts.previous.nn

    open def mergeConstraintWith(that: TyperState)(using Context): {self} =
        """ Integrate the constraints from `that` into this TyperState.

            @pre If `this` and `that` are committable, `that` must not contain any type variable which
                 does not exist in `this` (in other words, all its type variables must
                 be owned by a common parent of `this` and `that`).
        """
        if self `eq` that: return self
        that.ensureNotConflicting(constraint)
        comparingCtx = ctx.withTyperState(self)
        inContext(comparingCtx):
            comparing: typeComparer =>
                other = that.constraint

                # Integrate the type lambdas from `other`
                res =
                    other.domainLambdas.forall: tl =>
                        constraint.contains(tl) or other.isRemovable(tl) or:
                            tvars =
                                tl.paramRefs.map(other.typeVarOfParam(_)).collect:
                                    case (tv: TypeVar): tv

                            if self.isCommittable:
                                tvars.foreach: tvar =>
                                    if not tvar.isPermanentlyInstantiated and not isOwnedAnywhere(self, tvar): includeVar(tvar)
                            typeComparer.addToConstraint(tl, tvars)
                    and constraint.uninstVars.forall: tv =>
                        # Integrate the additional constraints on type variables from `other`
                        # and merge hardness markers

                        if other.isHard(tv): constraint := constraint.withHard(tv)
                        p = tv.origin
                        otherLos = other.lower(p)
                        otherHis = other.upper(p)
                        otherEntry = other.entry(p)
                        ((otherLos `eq` constraint.lower(p)) or otherLos.forall(_ <:< p)) and ((otherHis `eq` constraint.upper(p)) or otherHis.forall(p <:< _)) and:
                            (otherEntry `eq` constraint.entry(p)) or otherEntry.matchWith:
                                case NoType: True
                                case (tp: TypeBounds): tp.contains(tv)
                                case tp: tv =:= tp

                assert(res or ctx.reporter.errorsReported, i"cannot merge {constraint} with {other}.")
        for tl in constraint.domainLambdas:
            if constraint.isRemovable(tl): constraint := constraint.remove(tl)
        self
    end mergeConstraintWith

    private def includeVar(tvar: TypeVar)(using Context): Unit =
        """ Take ownership of `tvar`.

            @pre `tvar` is not owned by a committable TyperState. This ensures
                 each tvar can only be instantiated by one TyperState.
        """
        oldState = tvar.owningState.nn.get
        if oldState != None and oldState.isCommittable:
            raise:
                BadTyperStateAssertion:
                    i"{self} attempted to take ownership of {tvar} which is already owned by committable {oldState}"
        tvar.owningState := new WeakReference(self)
        ownedVars += tvar

    private def isOwnedAnywhere(ts: TyperState, tvar: TypeVar): Boolean =
        ts.ownedVars.contains(tvar) or:
            match ts.previous:
            case None: False
            case tp: isOwnedAnywhere(tp, tvar)

    open def gc()(using Context): Unit =
        """ Make type variable instances permanent by assigning to `inst` field if
            type variable instantiation cannot be retracted anymore. Then, remove
            no-longer needed constraint entries.
        """
        if not ownedVars.isEmpty:
            Stats.record("typerState.gc")
            toCollect = new mutable.ListBuffer[TypeLambda]
            for tvar in ownedVars:
                tvarState = tvar.owningState.nn.get
                assert(
                    tvarState `eq` self,
                    s"Inconsistent state in {self}: it owns {tvar} whose owningState is {tvarState}"
                )
                assert(
                    not tvar.isPermanentlyInstantiated,
                    s"Inconsistent state in {self}: it owns {tvar} which is already instantiated"
                )
                inst = constraint.instType(tvar)
                if inst.exists:
                    tvar.setPermanentInst(inst)
                    tl = tvar.origin.binder
                    if constraint.isRemovable(tl): toCollect += tl
            for tl in toCollect: constraint := constraint.remove(tl)

    override open def toString: String =
        def ids(state: TyperState): List[String] =
            s"{state.id}{if (state.isCommittable): "" else: "X"}" :: state.previous.matchWith:
                case None: Nil
                case sp: ids(sp)

        s"TS[{ids(self).mkString(", ")}]"

    open def stateChainStr: String = s"{self}{match previous: case None: "" case p: p.stateChainStr}"
