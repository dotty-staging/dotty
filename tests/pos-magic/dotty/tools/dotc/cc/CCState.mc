# package dotty.tools
# package dotc
# package cc
from .Capability import Capabilities
from .CaptureOps import ccState, isCaptureCheckingOrSetup, marksExistentialScope
from .core import *
from .CaptureSet import VarState
from .collection import mutable
from .reporting import Message
from .Contexts import Context
from .Types import MethodType
from .Symbols import Symbol, ClassSymbol
from .util import SimpleIdentitySet, EqHashMap
from .Capabilities import Capability

open class CCState:
    """ Capture checking state, which is known to other capture checking components"""
    from .CCState import *

    # ------ Error diagnostics -----------------------------

    open val approxWarnings: mutable.ListBuffer[Message] = mutable.ListBuffer.empty
    """ Warnings relating to upper approximations of capture sets with
        existentially bound variables.
    """

    # ------ BiTypeMap adjustment -----------------------

    private var myMapVars := True

    open def mapVars(using Context) = myMapVars
    """ When mapping a capture set variable with a BiTypeMap, should we create a BiMapped set
        so that future elements can also be mapped, and elements added to the BiMapped
        are back-propagated? Or should we return the capture set as is? Turned off when
        creating capture set variables for the first time, since we then do not want to
        change the binder to the original type without capture sets when back propagating.
        Error cases where this shows: pos-customargs/captures/lists.scala, method m2c, and
        pos-customargs/captures/infer-exists.scala,
    """

    inline def withNoVarsMapped[T](op: => T)(using Context): T =
        """ Don't map capset variables with BiTypeMaps during this `op`"""
        saved = mapVars
        myMapVars := False
        try: op
        finally: myMapVars := saved

    # Recursion brake for tryInclude and accountsFor

    private var triedCapabilities: SimpleIdentitySet[Capability] := SimpleIdentitySet.empty
    # ------ Iteration count of capture checking run

    private var iterCount := 0
    open def iterationId = iterCount

    open def nextIteration[T](op: => T): T =
        iterCount += 1
        try: op
        finally: iterCount -= 1

    open def start(): Unit =
        iterCount := 1
        fieldsWithExplicitTypes.clear()

    private var mySepCheck := False

    open def isSepCheck = mySepCheck
    """ Are we currently running separation checks?"""

    open def inSepCheck(op: => Unit): Unit =
        saved = mySepCheck
        mySepCheck := True
        try: op
        finally: mySepCheck := saved

    # ------ Global counters -----------------------

    var varId := 0
    """ Next CaptureSet.Var id"""

    var rootId := 0
    """ Next root id"""

    # ------ VarState singleton objects ------------
    # See CaptureSet.VarState creation methods for documentation

    object Separate extends VarState.Separating
    object HardSeparate extends VarState.Separating
    object Unrecorded extends VarState.Unrecorded
    object ClosedUnrecorded extends VarState.ClosedUnrecorded

    # ----- Mirrors for local vars -------------------------

    open val varMirrors = util.EqHashMap[Symbol, Symbol]()
    """ A cache for mirrors of local mutable vars"""

    # ------ Context info accessed from companion object when isCaptureCheckingOrSetup is true

    private var openExistentialScopes: List[MethodType] := Nil
    private var globalCapIsRoot: Boolean := False
    private var collapseLocalCaps: Boolean := False
    private var discardUses: Boolean := False

    var ignoreClassifiers := False
    """ A switch allowing to ignore classifiers in subsumption checks for
        asInstanceOf applications created by pattern-matches.
    """

    # ------- Caches for symbols --------------------------------------------------

    #[ A cache for CaptureOps.useSet ]#
    private[cc] open val useSetCache: EqHashMap[Symbol, CaptureSet] = EqHashMap()

    open val localCapClassifiersAndFieldsCache: EqHashMap[Symbol, (List[ClassSymbol], List[Symbol])] =
        EqHashMap()
    """ A cache that stores for each class the classifiers of all LocalCap instances
        in the types of its fields and the fields that contribute such LocalCap instances.
    """

    open val fieldsWithExplicitTypes: EqHashMap[ClassSymbol, List[Symbol]] = EqHashMap()
    """ A map from class symbols in the current compilation unit to those of their fields
        that have an explicit type given. Used in `captureSetImpliedByFields`
        to avoid forcing fields with inferred types prematurely. The test file
        where this matters is i24335.scala. The precise failure scenario which
        this avoids is described in #24335.
    """

object CCState:
    inline def inNewExistentialScope[T](mt: MethodType)(op: => T)(using Context): T =
        """ If we are currently in capture checking or setup, and `mt` is a method
            type that is not a prefix of a curried method, perform `op` assuming
            a fresh enclosing existential scope `mt`, otherwise perform `op` directly.
        """
        if isCaptureCheckingOrSetup:
            ccs = ccState
            saved = ccs.openExistentialScopes
            if mt.marksExistentialScope: ccs.openExistentialScopes := mt :: ccs.openExistentialScopes
            try: op
            finally: ccs.openExistentialScopes := saved
        else: op

    def openExistentialScopes(using Context): List[MethodType] = ccState.openExistentialScopes
    """ The currently opened existential scopes"""

    inline def withGlobalCapAsRoot[T](op: => T)(using Context): T =
        """ Run `op` under the assumption that `caps.any` can subsume all other capabilties
            except Result capabilities. Every use of this method should be scrutinized
            for whether it introduces an unsoundness hole.
        """
        if isCaptureCheckingOrSetup:
            ccs = ccState
            saved = ccs.globalCapIsRoot
            ccs.globalCapIsRoot := True
            try: op
            finally: ccs.globalCapIsRoot := saved
        else: op

    def globalCapIsRoot(using Context): Boolean = ccState.globalCapIsRoot
    """ Is `caps.any` a root capability that is allowed to subsume other capabilities?"""

    inline def withCollapsedLocalCaps[T](op: => T)(using Context): T =
        """ Run `op` under the assumption that all LocalCap instances are equal
            to each other and to GlobalAny.
            Needed to make override checking work for types containing LocalCaps.
            Asserted in override checking, tested in maxSubsumes.
            Is this sound? Test case is neg-custom-args/captures/leaked-curried.scala.
        """
        if isCaptureCheckingOrSetup:
            ccs = ccState
            saved = ccs.collapseLocalCaps
            ccs.collapseLocalCaps := True
            try: op
            finally: ccs.collapseLocalCaps := saved
        else: op

    def collapseLocalCaps(using Context): Boolean = ccState.collapseLocalCaps
    """ Should all LocalCap instances be treated as equal to GlobalAny?"""

    inline def withDiscardedUses[T](op: => T)(using Context): T =
        """ Run `op` but suppress all recording of uses in `markFree`"""
        if isCaptureCheckingOrSetup:
            ccs = ccState
            saved = ccs.discardUses
            ccs.discardUses := True
            try: op
            finally: ccs.discardUses := saved
        else: op

    def discardUses(using Context): Boolean = ccState.discardUses
    """ Should uses not be recorded in markFree?"""

    inline def ifNotTried(c: Capability)(inline op: Boolean)(using Context): Boolean =
        """ Perform `op` unless operation has been tried on `c` before.
            This is needed to prevent infinite recursions in methods like
            tryInclude and accountsFor. The relation from capability to capability
            in its underling set can have cycles, for instance when capability objects
            are mutually dependent. We need to avoid going through such cycles more than once.
        """
        ccs = ccState
        tried = ccs.triedCapabilities
        not tried.contains(c) and:
            ccs.triedCapabilities := tried + c
            try: op
            finally: ccs.triedCapabilities := tried
end CCState
