# package dotty.tools
# package dotc
# package cc
from .Capability import Capabilities
from .CaptureOps import ContainsImpl, ContainsParam, ExceptCapability, FunctionOrMethod, IllegalCaptureRef, OnlyCapability, PathSelectionProto, ReadOnlyCapability, boxDeeply, boxed, boxedCaptureSet, captureSet, capturesImpliedByFields, capturing, ccState, classifier, classifiersOfLocalCapsInInfo, consumeGetterNamed, containsGlobalAny, creationCapset, deepCaptureSet, depFun, derivedCapturingType, derivedFunctionOrMethod, derivesFromCapSet, derivesFromCapability, derivesFromStateful, dropAllRetains, forceBoxStatus, hasBoxedCapset, hasCapInResult, hasTrackedParts, impliedLambdaCaptures, isBoxed, isCapsetParam, isClassifiedCapabilityClass, isConsume, isExemptFromExplicitChecks, isTopClassifier, isTrackableRef, isTrackedParamAccessor, mapClassCaptures, mapLocalMutable, marksExistentialScope, matchesExplicitRefsInBaseClass, needsResultRefinement, pureBaseClass, qualString, refinedOverride, refiningGetterNamed, retainedElementsRaw, retainedSet, stripCapturing, toCapability, unboxed, useSet, varMirror
from .core import *
from .Phases import *
from .DenotTransformers import *
from .SymDenotations import *
from .Contexts import *
from .Names import *
from .Flags import *
from .Symbols import *
from .Decorators import *
from .Types import *
from .StdNames import *
from .Denotations import *
from .config.Printers import capt, recheckr, noPrinter
from .config import Config, Feature
from .ast import tpd, untpd, Trees
from .Trees import *
from .typer.Inferencing import ForceDegree
from .typer.Inferencing import isFullyDefined
from .typer.RefChecks import checkAllOverrides, checkSelfAgainstParents, OverridingPairsChecker
from .typer.Checking import checkBounds, checkAppliedTypesIn
from .typer.ErrorReporting import err
from .typer.ProtoTypes import LhsProto, WildcardSelectionProto, SelectionProto
from .util import SimpleIdentitySet, EqHashMap, EqHashSet, SrcPos, Property
from .util.chaining import tap
from .transform import Recheck, PreRecheck, CapturedVars
from .Recheck import *
from scala.collection import mutable
from .CaptureSet import withCaptureSetsExplained, IncludeFailure, MutAdaptFailure, VarState
from .CCState import *
from .StdNames import nme
from .NameKinds import DefaultGetterName, WildcardParamName, UniqueNameKind
from .NameOps import isReplWrapperName, isSelectorName, selectorIndex
from .reporting import *
from .reporting.messages import CannotBeIncluded, OverrideError
from .reporting.Message import Note
from .Annotations import Annotation
from .Constants import Constant
from .Capabilities import *
from .Mutability import *
from .util.common import alwaysTrue
from scala.annotation import constructorOnly
from .dotty.tools.dotc.cc.CaptureSet import VarInTypeTree

object CheckCaptures:
    """ The capture checker"""
    from .ast.tpd import *
    val name: String = "cc"
    val description: String = "capture checking"

    val NoWiden: Property.Key[Unit] = Property.Key()
    """ An attachment to prevent widening of arguments to tracked parameters"""

    enum EnvKind:
        derive CanEqual
        case Regular  # normal case
        case NestedInOwner  # environment is a temporary one nested in the owner's environment,
        # and does not have a different actual owner symbol
        # (this happens when doing box adaptation).
        case Boxed  # environment is inside a box (in which case references are not counted)

    open class Env(open val owner: Symbol, open val kind: EnvKind, open val captured: CaptureSet, open val outer0: Env | Null)(using @constructorOnly ictx: Context):
        """ A class describing environments.
            @param owner         the current owner
            @param kind          the environment's kind
            @param captured      the capture set containing all references to tracked free variables outside of boxes
            @param outer0        the next enclosing environment
        """
        assert(definesEnv(owner))
        match captured:
        case (captured: CaptureSet.Var):
            assert(
                captured.owner == owner,
                i"owner discrepancy env owner = {owner} but its captureset {captured} has owner {captured.owner}"
            )
        case _: ()
        open def outer = outer0.nn
        open def isRoot(using Context) = owner.`is`(Package)

        open def outersIterator(using Context): Iterator[Env] =
            new:
                private var cur := self[Env]
                def hasNext = not cur.isRoot

                def next(): Env =
                    res = cur
                    cur := cur.outer
                    res

    def definesEnv(sym: Symbol)(using Context): Boolean = sym.isOneOf(MethodOrLazy) or sym.isClass

    class SubstParamsMap(`from`: BindingType, to: List[Type])(using Context) extends ApproximatingTypeMap:
        """ Similar normal substParams, but this is an approximating type map that
            maps parameters in contravariant capture sets to the empty set.
        """
        def apply(tp: Type): Type =
            match tp:
            case (tp: ParamRef): if tp.binder == `from`: to(tp.paramNum) else: tp
            case (tp: NamedType): if tp.prefix `eq` NoPrefix: tp else: tp.derivedSelect(apply(tp.prefix))
            case (_: ThisType): tp
            case _: mapOver(tp)

        override def toString = "SubstParamsMap"

    def checkWellformedRetains(parent: Tree, ann: Tree)(using Context): Unit =
        """ Check that a @retains annotation only mentions references that can be tracked.
            Also reject a postfix `^` on a capture-set variable (`CS^`, where `CS` is a
            capture-set parameter or member): `^` adds the root capability `caps.any`,
            which is most likely unintended -- `CS` already stands for a capture set.
            See issue #24088. This check is performed at Typer.
        """
        if ann.symbol.maybeOwner == defn.RetainsCapAnnot and parent.tpe.derivesFromCapSet and parent.tpe.dealias.typeSymbol != defn.Caps_CapSet:
            report.error(
                em"Postfix `^` is not allowed on the capture-set variable {parent.tpe};\n            |it adds the root capability `caps.any`. Write `{parent.tpe}` or `{{{parent.tpe}}}` to refer to its capture set.",
                parent.srcPos
            )

        def check(elem: Type): Unit =
            match elem:
            case (ref: TypeRef):
                refSym = ref.symbol
                if refSym.isType and not refSym.info.derivesFromCapSet:
                    report.error(em"{elem} is not a legal element of a capture set", ann.srcPos)
            case (ref: CoreCapability):
                if not ref.isTrackableRef and not ref.isLocalMutable:
                    report.error(em"{elem} cannot be tracked since it is not a parameter or local value", ann.srcPos)
            case ReadOnlyCapability(ref): check(ref)
            case OnlyCapability(ref, cls):
                if not cls.isClassifiedCapabilityClass and not cls.isTopClassifier:
                    report.error(
                        em"{ref.showRef}.only[{cls.name}] is not well-formed since {cls} is not a classifier class.\n                |A classifier class is a class extending `caps.Capability` and directly extending `caps.Classifier`.",
                        ann.srcPos
                    )
                check(ref)
            case ExceptCapability(ref, cls):
                if not cls.isClassifiedCapabilityClass and not cls.isTopClassifier:
                    # `ref` can itself carry an `.only` qualifier; show it as a capability
                    # if possible instead of in its raw annotated form.
                    refStr =
                        try: ref.toCapability.showAsCapability
                        except IllegalCaptureRef: ref.showRef

                    report.error(
                        em"{refStr}.except[{cls.name}] is not well-formed since {cls} is not a classifier class.\n                |A classifier class is a class extending `caps.Capability` and directly extending `caps.Classifier`.",
                        ann.srcPos
                    )
                check(ref)
            case elem: report.error(em"{elem} is not a legal element of a capture set", ann.srcPos)

        ann.retainedSet.retainedElementsRaw.foreach(check)

    private def disallowBadRootsIn(tp: Type, upto: Symbol, what: => String, have: => String, addendum: => String, pos: SrcPos)(using Context) =
        """ Disallow bad roots anywhere in type `tp``.
            @param  upto  controls up to which owner local LocalCap capabilities should be disallowed.
                          See disallowBadRoots for details.
        """
        check =
            new TypeTraverser:
                private val seen = new EqHashSet[TypeRef]
                # We keep track of open existential scopes here so that we can set these scopes
                # in ccState when printing a part of the offending type.
                var openExistentialScopes: List[MethodType] := Nil

                def traverse(t: Type) =
                    match t.dealiasKeepAnnots:
                    case (t: TypeRef):
                        if not seen.contains(t):
                            seen += t
                            traverseChildren(t)
                            # Check the lower bound of path dependent types.
                            # See issue #19330.
                            isMember = t.prefix `ne` NoPrefix
                            match t.info:
                            case TypeBounds(lo, _) if isMember: traverse(lo)
                            case _: ()
                    case AnnotatedType(_, ann) if ann.symbol == defn.UncheckedCapturesAnnot: ()
                    case CapturingType(parent, refs):
                        if variance >= 0:
                            openScopes = openExistentialScopes
                            refs.disallowBadRoots(upto): () =>
                                def part =
                                    if t `eq` tp: ""
                                    else:
                                        # Show in context of all enclosing traversed existential scopes.
                                        def showInOpenedResultBinders(mts: List[MethodType]): String =
                                            match mts:
                                            case Nil: i"the part {t} of "
                                            case mt :: mts1: inNewExistentialScope(mt)(showInOpenedResultBinders(mts1))

                                        showInOpenedResultBinders(openScopes.reverse)

                                report.error(
                                    em"{what} cannot {have} {tp} since\n                      |{part}that type captures the root capability `any`.{addendum}",
                                    pos
                                )
                        traverse(parent)
                    case defn.RefinedFunctionOf(mt): traverse(mt)
                    case (t: MethodType) if t.marksExistentialScope:
                        atVariance(-variance)(t.paramInfos.foreach(traverse))
                        saved = openExistentialScopes
                        openExistentialScopes := t :: openExistentialScopes
                        try: traverse(t.resType)
                        finally: openExistentialScopes := saved
                    case t: traverseChildren(t)

        check.traverse(tp)

    private def contributesLocalCapToClass(sym: Symbol)(using Context): Boolean =
        sym.isField and not sym.isOneOf(DeferredOrTermParamOrAccessor)
        and not sym.hasAnnotation(defn.UntrackedCapturesAnnot)

    trait CheckerAPI:
        def completeDef(tree: ValOrDefDef, sym: Symbol, completer: LazyType)(using Context): Unit
        """ Complete symbol info of a val or a def"""

        extension [T <: Tree](tree: T):
            def setNuType(tpe: Type): Unit
            """ Set new type of the tree if none was installed yet."""

            def nuType(using Context): Type
            """ The new type of the tree, or if none was installed, the original type"""

            def hasNuType: Boolean
            """ Was a new type installed for this tree?"""

            def needsSepCheck: Boolean
            """ Is this tree passed to a parameter or assigned to a value with a type
                that contains `any` in no-flip covariant position, which will necessite
                a separation check?
            """

            def formalType: Type
            """ If a tree is an argument for which needsSepCheck is true,
                the type of the formal parameter corresponding to the argument.
            """

            def markedFree: CaptureSet
            """ The "use set", i.e. the capture set marked as free at this node."""
    end CheckerAPI

open class CheckCaptures extends Recheck, SymTransformer:
    private val thisPhase: {self} = self
    from .ast.tpd import *
    from .CheckCaptures import *
    override open def phaseName: String = CheckCaptures.name
    override open def description: String = CheckCaptures.description
    override open def isRunnable(using Context) = super.isRunnable and Feature.ccEnabledSomewhere

    override open def needsRecompute(tp: NamedType, lastDenotation: SingleDenotation)(using Context): Boolean =
        """ We normally need a recompute if the prefix is a SingletonType and the
            last denotation is not a SymDenotation. The SingletonType requirement is
            so that we don't widen TermRefs with non-path prefixes to their underlying
            type when recomputing their denotations with asSeenFrom. Such widened types
            would become illegal members of capture sets.

            The SymDenotation requirement is so that we don't recompute termRefs of Symbols
            which should be handled by SymTransformers alone. However, if the underlying type
            of the prefix is a capturing type, we do need to recompute since in that case
            the prefix might carry a parameter refinement created in Setup, and we need to
            take these refinements into account.
        """
        match tp.prefix:
        case (prefix: TermRef):
            not lastDenotation.isInstanceOf[SymDenotation] or not prefix.info.captureSet.isAlwaysEmpty
        case (prefix: SingletonType): not lastDenotation.isInstanceOf[SymDenotation]
        case _: False

    open def newRechecker()(using Context) = CaptureChecker(ctx)
    override #[protected]# open def run(using Context): Unit = if Feature.ccEnabled: super.run
    open val ccState1 = new CCState  # Dotty problem: Rename to ccState ==> Crash in ExplicitOuter

    open class CaptureChecker(ictx: Context) extends Rechecker(ictx), CheckerAPI:
        # println(i"checking ${ictx.source}"(using ictx))

        private val rootEnv: Env =
            """ The current environment"""
            inContext(ictx)(Env(defn.RootClass, EnvKind.Regular, CaptureSet.empty, None))

        private var curEnv := rootEnv

        private var openClosures: List[(Symbol, Type)] := Nil
        """ Currently checked closures and their expected types, used for error reporting"""

        private val todoAtPostCheck = new mutable.ListBuffer[() => Unit]
        """ A list of actions to perform at postCheck. The reason to defer these actions
            is that it is sometimes better for type inference to not constrain too early
            with a checkConformsExpr.
        """

        private val sepCheckFormals = util.EqHashMap[Tree, Type]()
        """ Maps trees that need a separation check because they are arguments to
            polymorphic parameters. The trees are mapped to the formal parameter type.
        """

        private val useInfos = mutable.ArrayBuffer[(Tree, CaptureSet, Env)]()
        """ The references used at identifier or application trees, including the
            environment at the reference point.
        """

        private val usedSet = util.EqHashMap[Tree, CaptureSet]()

        private val completed = mutable.Set.empty[Symbol]
        """ The set of symbols that were rechecked via a completer"""

        private var needAnotherRun := False

        open def resetIteration()(using Context): Unit =
            needAnotherRun := False
            resetNuTypes()
            todoAtPostCheck.clear()
            completed.clear()

        extension [T <: Tree](tree: T):
            open def needsSepCheck: Boolean = sepCheckFormals.contains(tree)
            open def formalType: Type = sepCheckFormals.getOrElse(tree, NoType)
            open def markedFree: CaptureSet = usedSet.getOrElse(tree, CaptureSet.empty)

        private def interpolate(tp: Type, sym: Symbol, startingVariance: Int = 1)(using Context): Unit =
            """ Instantiate capture set variables appearing contra-variantly to their
                upper approximation.
            """
            object variances extends TypeTraverser:
                variance := startingVariance
                val varianceOfVar = EqHashMap[CaptureSet.Var, Int]()

                override def traverse(t: Type) =
                    match t:
                    case CapturingType(parent, refs) as t:
                        match refs:
                        case (refs: CaptureSet.Var) if not refs.isConst:
                            varianceOfVar(refs) :=
                                match varianceOfVar.get(refs):
                                case Some(v0): if v0 == 0: 0 else: (v0 + variance) / 2
                                case `None`: variance
                        case _: ()
                        traverse(parent)
                    case defn.RefinedFunctionOf(rinfo) as t: traverse(rinfo)
                    case _: traverseChildren(t)

            interpolator =
                new TypeTraverser:
                    override def traverse(t: Type) =
                        match t:
                        case CapturingType(parent, refs) as t:
                            match refs:
                            case (refs: CaptureSet.Var) if not refs.isConst:
                                if variances.varianceOfVar(refs) < 0: refs.solve()
                                else: refs.markSolved(provisional = not sym.isMutableVar)
                            case _: ()
                            traverse(parent)
                        case defn.RefinedFunctionOf(rinfo) as t: traverse(rinfo)
                        case _: traverseChildren(t)

            variances.traverse(tp)
            interpolator.traverse(tp)
        end interpolate

        #[  Also set any previously unset owners of toplevel LocalCap instances to improve
         *  error diagnostics in separation checking.
        ]#
        private def anchorCaps(sym: Symbol)(using Context) =
            new TypeTraverser:
                override def traverse(t: Type) =
                    if variance > 0:
                        match t:
                        case CapturingType(parent, refs) as t:
                            match refs:
                            case (refs: CaptureSet.VarInTypeTree) if refs.owner == sym: refs.normalizeLocalCaps()
                            case _: ()
                            for ref in refs.elems:
                                match ref:
                                case (ref: LocalCap) if not ref.hiddenSet.givenOwner.exists: ref.hiddenSet.givenOwner := sym
                                case _: ()
                            traverse(parent)
                        case defn.RefinedFunctionOf(rinfo) as t: traverse(rinfo)
                        case _: traverseChildren(t)

        private def interpolateIfInferred(tpt: Tree, sym: Symbol)(using Context): Unit =
            """ If `tpt` is an inferred type, interpolate capture set variables appearing contra-
                variantly in it. Also, drop skolem refinements and anchor LocalCap instances.
                Note: module vals don't have inferred types but still hold capture set variables.
                These capture set variables are interpolated after the associated module class
                has been rechecked.
            """
            if tpt.isInstanceOf[InferredTypeTree]:
                interpolate(tpt.nuType, sym).showing(i"solved vars for {sym} in {tpt.nuType}", capt)
                stripped = dropSkolemRefinements(tpt.nuType)
                if stripped `ne` tpt.nuType:
                    capt.println(i"dropped skolem refinements for {sym}: {tpt.nuType} --> {stripped}")
                    tpt.updNuType(stripped)
                anchorCaps(sym).traverse(tpt.nuType)
                for msg in ccState.approxWarnings: report.warning(msg, tpt.srcPos)
                ccState.approxWarnings.clear()

        private def dropSkolemRefinements(using Context) =
            """ Drop all capture refinements (added by addCaptureRefinements) of `tp` whose
                refined info contains a capability with a skolem prefix unless the skolem's
                owner properly contains the current symbol's definition.
                Such refinements arise when a capture set variable in an inferred
                capture refinement is instantiated through a member selection on a non-path
                prefix. For instance, in

                    val a = classOf[A]

                the inferred type `Class[A]` is expanded to `Class[A{val x: Object^'s}]`, and
                checking `classOf[A]: Class[A]` against it maps the `A.this`-prefixed root
                capability of `A.x` to `<skolem>.any`, which then becomes the solution of `'s`.
                The skolem is only meaningful inside the comparison that created it and cannot
                be related to anything outside. The refinement adds no information over the
                parent, so we drop it. See issue #26780.
            """
            new TypeMap:
                private def hasSkolemPrefix(tp: Type): Boolean =
                    match tp:
                    case (tp: TermRef):
                        tp.symbol.isSkolem and not ctx.owner.isProperlyContainedIn(tp.symbol.owner)
                        or hasSkolemPrefix(tp.prefix)
                    case _: False

                def isSkolemRooted(c: Capability): Boolean =
                    match c.core:
                    case (c: LocalCap): hasSkolemPrefix(c.prefix)
                    case (c: TermRef): hasSkolemPrefix(c)
                    case _: False

                def apply(t: Type): Type =
                    match t:
                    case RefinedType(parent, _, CapturingType(_, refs: VarInTypeTree)) as t if refs.isRefining and refs.elems.exists(isSkolemRooted):
                        apply(parent)
                    case CapturingType(parent, refs) as t: self.derivedCapturingType(t, apply(parent), refs)
                    case _: mapOver(t)

        open def assertSub(cs1: CaptureSet, cs2: CaptureSet)(using Context) =
            """ Assert subcapturing `cs1 <: cs2` (available for debugging, otherwise unused)"""
            assert(cs1.subCaptures(cs2), i"{cs1} is not a subset of {cs2}")

        open class WhyCapability(elem: Capability) extends Note:
            """ A note that explains why a reference to a static owner is a capability"""
            private def descr(elem: CoreCapability, cls: Symbol)(using Context): String =
                def wrap(why: String) = i"\n\nNote that `{elem.showAsCapability}` is a capability {why}."
                if cls.isStaticOwner and not cls.derivesFromCapability:
                    val `uses` = cls.useSet
                    if not `uses`.elems.isEmpty: wrap(i"because it uses {`uses`}")
                    else:
                        fields = cls.asClass.capturesImpliedByFields(elem).fields
                        if fields.nonEmpty:
                            fieldsStr = fields.map(fld => i"{fld.name}: {fld.info}").mkString(",")
                            fieldsPrefix = if fields.length == 1: "a field" else: "fields"
                            wrap(s"because it contains {fieldsPrefix} {fieldsStr}")
                        else: ""
                else: ""

            open def render(using Context) =
                match elem.core:
                case (ref: TermRef): descr(ref, ref.symbol.moduleClass)
                case (ref: ThisType): descr(ref, ref.cls)
                case _: ""

        open def checkOK(res: TypeComparer.CompareResult, added: Capability | CaptureSet, target: CaptureSet, targetOwner: Symbol, provenance: => String, pos: SrcPos)(using Context): Unit =
            """ If `res` is not CompareResult.OK, report an error"""
            match res:
            case TypeComparer.CompareResult.Fail(notes):
                val (includeFailures, otherNotes) = notes.partition(_.isInstanceOf[IncludeFailure])

                realTarget =
                    match includeFailures:
                    case (fail: IncludeFailure) :: _ if not fail.cs.isInstanceOf[CaptureSet.EmptyOfBoxed]: fail.cs
                    case _: target

                whyNotes =
                    match added:
                    case (added: Capability): WhyCapability(added) :: Nil
                    case (added: CaptureSet): added.elems.toList.map(WhyCapability(_))

                def msg =
                    CannotBeIncluded(added, target, realTarget, otherNotes ++ whyNotes, targetOwner, provenance)

                match target:
                case (target: CaptureSet.Var) if realTarget.isProvisionallySolved:
                    report.warning(msg.prepend(i"Another capture checking run needs to be scheduled because\n"), pos)
                    needAnotherRun := True
                    match added:
                    case (added: Capability): target.elems += added
                    case (added: CaptureSet): target.elems ++= added.elems
                case _: report.error(msg, pos)
            case _: ()

        open def checkElem(elem: Capability, cs: CaptureSet, pos: SrcPos, owner: Symbol = NoSymbol, provenance: => String = "")(using Context) =
            """ Check subcapturing `{elem} <: cs`, report error on failure"""
            checkOK(
                TypeComparer.compareResult(elem.singletonCaptureSet.subCaptures(cs)),
                elem,
                cs,
                owner,
                provenance,
                pos
            )

        open def checkSubset(cs1: CaptureSet, cs2: CaptureSet, pos: SrcPos, owner: Symbol = NoSymbol, provenance: => String = "")(using Context) =
            """ Check subcapturing `cs1 <: cs2`, report error on failure"""
            cs1description = cs1.description
            checkOK(TypeComparer.compareResult(cs1.subCaptures(cs2)), cs1, cs2, owner, provenance, pos)

        # ---- Record Uses with MarkFree ----------------------------------------------------

        open def nextEnvToCharge(env: Env)(using Context): Env | Null =
            """ The next environment enclosing `env` that needs to be charged
                with free references.
            """
            if env.owner.isConstructor: env.outer.outer0 else: env.outer0

        private def provenance(env: Env)(using Context): String =
            """ A description where this environment comes from"""
            var owner := env.owner
            if owner.isConstructor and owner.owner.isPackageObject: owner := owner.owner
            if owner.isAnonymousFunction:
                expected = openClosures.find(_._1 == owner).map(_._2).getOrElse(owner.info.toFunctionType())
                i"\nof an enclosing function literal with expected type {expected}"
            else if owner.isPackageObject: i"\nof the enclosing top-level definitions in {owner.owner}"
            else: i"\nof the enclosing {owner.showLocated}"

        open def markFree(sym: Symbol, tree: Tree)(using Context): Unit =
            """ Include `sym` in the capture sets of all enclosing environments nested in the
                the environment in which `sym` is defined.
            """
            markFree(sym, sym.termRef, tree)

        open def markFree(sym: Symbol, ref: Capability, tree: Tree)(using Context): Unit =
            if sym.exists: markFree(ref, tree)

        open def markFree(ref: Capability, tree: Tree)(using Context): Unit =
            if ref.isTracked: markFree(ref.singletonCaptureSet, tree)

        open def markFree(cs: CaptureSet, tree: Tree, addUseInfo: Boolean = True)(using Context): Unit =
            """ Make sure the (projected) `cs` is a subset of the capture sets of all enclosing
                environments. At each stage, only include references from `cs` that are outside
                the environment's owner
            """
            # A captured reference with the symbol `sym` is visible from the environment
            # if `sym` is not defined inside the owner of the environment.
            inline def isVisibleFromEnv(sym: Symbol, env: Env) =
                sym.exists and:
                    effectiveOwner = if env.owner.isConstructor: env.owner.owner else: env.owner
                    if env.kind == EnvKind.NestedInOwner: not sym.isProperlyContainedIn(effectiveOwner)
                    else: not sym.isContainedIn(effectiveOwner)

            def checkReadOnlyMethod(included: CaptureSet, meth: Symbol): Unit =
                included.checkAddedElems: elem =>
                    if elem.isExclusive():
                        report.error(
                            em"Read-only {meth} accesses exclusive capability `{elem.showAsCapability}`;\n                    |{meth} should be declared an update method to allow this.",
                            tree.srcPos
                        )

            def recur(cs: CaptureSet, env: Env, lastEnv: Env | Null): Unit =
                if env.kind != EnvKind.Boxed and not cs.isAlwaysEmpty:
                    # Only captured references that are visible from the environment
                    # should be included.
                    included = cs.filter(c => isVisibleFromEnv(c.pathOwner, env))
                    checkSubset(included, env.captured, tree.srcPos, env.owner, provenance(env))
                    capt.println(i"Include call or box capture {included} from {cs} in {env.owner} --> {env.captured}")
                    if not env.isRoot:
                        nextEnv = nextEnvToCharge(env)
                        if nextEnv != None and not nextEnv.isRoot:
                            if nextEnv.owner != env.owner and env.owner.isReadOnlyMember and env.owner.owner.derivesFrom(defn.Caps_Stateful):
                                checkReadOnlyMethod(included, env.owner)
                            recur(included, nextEnv, env)

            if not cs.isAlwaysEmpty and not CCState.discardUses:
                recur(cs, curEnv, None)
                if addUseInfo: useInfos += (tree, cs, curEnv)
        end markFree

        open def includeCallCaptures(sym: Symbol, resType: Type, tree: Tree)(using Context): Unit =
            """ Include references captured by the called method in the current environment stack"""
            match resType:
            case (_: MethodOrPoly): ()  # wait until method is fully applied
            case _:
                def isRetained(ref: Capability): Boolean =
                    match ref.pathRoot:
                    case (root: ThisType): ctx.owner.isContainedIn(root.cls)
                    case _: True

                if sym.exists and curEnv.kind != EnvKind.Boxed:
                    var locals := sym.useSet
                    if sym.isConstructor: locals := sym.owner.asClass.mapClassCaptures(resType, locals)
                    markFree(locals.filter(isRetained), tree)

        open def markFreeTypeArgs(fn: Tree, sym: Symbol, args: List[Tree])(using Context): Unit =
            """ Type arguments come either from a TypeApply node or from an AppliedType
                which represents a trait parent in a template.
                 - Disallow GlobalCaps and ResultCaps in such arguments.
                 - Charge the deep capture sets of arguments to capset parameters.
                @param  fn   the type application, of type TypeApply or TypeTree
                @param  sym  the constructor symbol (could be a method or a val or a class)
                @param  args the type arguments
            """
            def isExempt = sym.isTypeTestOrCast or defn.capsErasedValueMethods.contains(sym)
            if not isExempt:
                paramNames =
                    atPhase(thisPhase.prev):
                        match fn.tpe.widenDealias:
                        case (tl: TypeLambda): tl.paramNames
                        case (ref: AppliedType) if ref.typeSymbol.isClass: ref.typeSymbol.typeParams.map(_.name)
                        case t: args.map(_ => EmptyTypeName)

                for case (arg: TypeTree, pname) in args.lazyZip(paramNames):
                    def where = if sym.exists: i" in an argument of {sym}" else: ""

                    def addendum =
                        if arg.isInferred:
                            i"\nThis is often caused by a local capability{where}\nleaking as part of its result."
                        else: ""

                    def errTree = if not arg.isInferred and arg.span.exists: arg else: fn
                    disallowBadRootsIn(
                        arg.nuType,
                        NoSymbol,
                        i"Type variable {pname} of {sym}",
                        "be instantiated to",
                        addendum,
                        errTree.srcPos
                    )
                    param = fn.symbol.paramNamed(pname)
                    if param.isCapsetParam: markFree(arg.nuType.deepCaptureSet, errTree)
        end markFreeTypeArgs

        # ---- Rechecking operations for different kinds of trees----------------------

        open def mapResultRoots(tp: Type, tree: Tree)(using Context): Type =
            """ If `tp` (possibly after widening singletons) is an ExprType
                of a parameterless method, map ResultCap instances in it to LocalCap instances
            """
            match tp.widenSingleton:
            case (tp: ExprType) if tree.symbol.`is`(Method): resultToAny(tp, Origin.ResultInstance(_, tp, tree))
            case _: tp

        override open def recheckIdent(tree: Ident, pt: Type)(using Context): Type =
            """ Rechecking idents involves:
                 - adding call captures for idents referring to methods
                 - marking as free the identifier with any selections or .rd
                   modifiers implied by the expected type
            """
            sym = tree.symbol
            if sym.isOneOf(MethodOrLazy):
                # If ident refers to a parameterless method or lazy val, charge its cv to the environment.
                # Lazy vals are like parameterless methods: accessing them may trigger initialization
                # that uses captured references.
                includeCallCaptures(sym, sym.info, tree)
            # if it's a method in some enclosing scope the call captures already cover the use set
            # skipWeakOwner: Also exempt symbols in package objects of the source when referenced
            # from classes in the same source.
            if sym.exists and not sym.`is`(Package) and not (sym.`is`(Method) and ctx.owner.isContainedIn(sym.owner.skipWeakOwner)):
                # Mark symbol as used
                #  - as a path if it is a member of some tracked object
                #  - by itself if it is not a method
                match tree.tpe.stripped:
                case TermRef(prefix: (TermRef | ThisType), _) if prefix.isTracked:
                    markPathFree(prefix, PathSelectionProto(sym, pt, tree), tree)
                case _: if not sym.`is`(Method): markPathFree(sym.termRef, pt, tree)
            if sym.isMutableVar and sym.owner.isTerm and pt != LhsProto:
                # When we have `var x: A^{c} = ...` where `x` is a local variable then
                # when dereferencing `x` we also need to charge `c`.
                # For fields it's not a problem since `c` would already have been
                # charged for the prefix `p` in `p.x`.
                markFree(sym.info.captureSet, tree)
            mapResultRoots(super.recheckIdent(tree, pt), tree)

        override open def recheckThis(tree: This, pt: Type)(using Context): Type =
            markPathFree(tree.tpe.asInstanceOf[ThisType], pt, tree)
            super.recheckThis(tree, pt)

        private def markPathFree(ref: TermRef | ThisType, pt: Type, tree: Tree)(using Context): Unit =
            """ Add all selections and also any `.rd modifier implied by the expected
                type `pt` to `ref`. Expand the marked tree accordingly to take account of
                the added path. Example:
                If we have `x` and the expected type says we select that with `.a.b`
                where `b` is a read-only method, we charge `x.a.rd` for tree `x.a.b`
                instead of just charging `x`.
            """
            match pt:
            case (pt: PathSelectionProto) if ref.isTracked and not pt.selector.isOneOf(MethodOrLazyOrMutable):
                # if `ref` is not tracked then the selection could not give anything new
                # class SerializationProxy in stdlib-cc/../LazyListIterable.scala has an example where this matters.
                sel = ref.select(pt.selector).asInstanceOf[TermRef]
                markPathFree(sel, pt.pt, pt.tree)
            case _: markFree(ref.mapLocalMutable.adjustReadOnly(pt), tree)

        override open def selectionProto(tree: Select, pt: Type)(using Context): Type =
            """ The expected type for the qualifier of a selection. If the selection
                could be part of a capability path or is a a read-only method, we return
                a PathSelectionProto.
            """
            if tree.symbol.`is`(Package): super.selectionProto(tree, pt)
            else: PathSelectionProto(tree.symbol, pt, tree)

        override open def recheckSelect(tree: Select, pt: Type)(using Context): Type =
            """ Before rechecking a select, map case class selectors `c._i` to the
                corresponding parameter accessors.
            """
            var normTree := tree
            cls = tree.symbol.maybeOwner
            if cls.`is`(CaseClass) and tree.symbol.name.isSelectorName:
                match tree.symbol.name.selectorIndex:
                case Some(idx) if idx >= 0 and idx < cls.caseAccessors.length:
                    normTree := tree.qualifier.select(cls.caseAccessors(idx)).withSpan(tree.span)
                case _: ()
            super.recheckSelect(normTree, pt)

        override open def recheckSelection(tree: Select, qualType: Type, name: Name, pt: Type)(using Context) =
            """ A specialized implementation of the selection rule.

                E |- f: T{ m: R^Cr }^{f}
                ------------------------
                E |- f.m: R^C

                The implementation picks as `C` one of `{f}` or `Cr`, depending on the
                outcome of a `mightSubcapture` test. It picks `{f}` if it might subcapture Cr
                and picks Cr otherwise.
            """
            def disambiguate(denot: Denotation): Denotation =
                match denot:
                case MultiDenotation(denot1, denot2):
                    # This case can arise when we try to merge multiple types that have different
                    # capture sets on some part. For instance an asSeenFrom might produce
                    # a bi-mapped capture set arising from a substition. Applying the same substitution
                    # to the same type twice will nevertheless produce different capture sets which can
                    # lead to a failure in disambiguation since neither alternative is better than the
                    # other in a frozen constraint. An example test case is disambiguate-select.scala.
                    # We address the problem by disambiguating while ignoring all capture sets as a fallback.
                    withMode(Mode.IgnoreCaptures)(disambiguate(denot1).meet(disambiguate(denot2), qualType))
                case _: denot

            # Don't allow update methods to be called unless the qualifier captures
            # an exclusive reference.
            if tree.symbol.isUpdateMethod:
                checkUpdate(qualType, tree.srcPos)(i"Cannot call update {tree.symbol} of {qualType.showRef}")
            origSelType = recheckSelection(tree, qualType, name, disambiguate)
            selType = mapResultRoots(origSelType, tree)
            selWiden = selType.widen

            def capturesResult =
                match origSelType.widenSingleton:
                case ExprType(resType): resType.captureSet.containsResultCapability
                case _: False

            # Don't apply the rule
            #   - on the LHS of assignments, or
            #   - if the qualifier or selection type is boxed, or
            #   - the selection is either a trackable capture reference or a pure type, or
            #   - if the selection is of a parameterless method capturing a ResultCap
            if noWiden(selType, pt) or tree.hasAttachment(NoWiden) or qualType.hasBoxedCapset or selType.hasBoxedCapset or selWiden.hasBoxedCapset or selType.isTrackableRef or selWiden.captureSet.isAlwaysEmpty or capturesResult:
                selType
            else:
                qualCs = qualType.captureSetInContext
                selCs = selType.captureSet
                capt.println:
                    i"pick one of {qualType}, {selType.widen}, {qualCs}, {selCs} {selWiden.captureSet} in {tree}"
                if qualCs.mightSubcapture(selCs) and not pt.stripCapturing.isInstanceOf[SingletonType]:
                    selWiden.stripCapturing.capturing(qualCs).showing(
                        i"alternate type for select {tree}: {selType} --> {result}, {qualCs} / {selCs}",
                        capt
                    )
                else: selType
        #.showing(i"recheck sel $tree, $qualType = $result")

        open def applyAssumePure(tree: Apply, pt: Type)(using Context): Type =
            """ Recheck `caps.unsafe.unsafeAssumePure(...)`"""
            val arg :: Nil = (tree.args: @unchecked)
            argType0 = recheck(arg, pt.stripCapturing.capturing(LocalCap(Origin.UnsafeAssumePure)))
            argType = if argType0.captureSet.isAlwaysEmpty: argType0 else: argType0.widen.stripCapturing
            capt.println(i"rechecking unsafeAssumePure of {arg} with {pt}: {argType}")
            super.recheckFinish(argType, tree, pt)

        override open def recheckApply(tree: Apply, pt: Type)(using Context): Type =
            """ Recheck applications, with special handling of unsafeAssumePure,
                unsafeDiscardUses, and freeze.
                More work is done in `recheckApplication`, `recheckArg` and `instantiate` below.
            """
            meth = tree.fun.symbol
            if meth == defn.Caps_unsafeAssumePure: applyAssumePure(tree, pt)
            else if meth == defn.Caps_unsafeDiscardUses:
                val arg :: Nil = (tree.args: @unchecked)
                withDiscardedUses(recheck(arg, pt))
            else if meth == defn.Caps_freeze: freeze(super.recheckApply(tree, pt), tree.srcPos)
            else:
                res = super.recheckApply(tree, pt)
                includeCallCaptures(meth, res, tree)
                res

        #[protected]# override open def recheckArg(arg: Tree, formal: Type, pref: ParamRef, app: Apply)(using Context): Type =
            """ Recheck argument against an instantiated version of `formal` where toplevel `any`
                occurrences are replaced by LocalCap instances.
            """
            meth = app.fun.symbol
            if meth.isPrimaryConstructor and meth.owner.asClass.refiningGetterNamed(pref.paramName).`is`(Tracked):
                arg.putAttachment(NoWiden, ())
            instantiatedFormal = globalCapToLocal(formal, Origin.Formal(pref, app))

            argType =
                recheck(arg, instantiatedFormal).showing(
                    i"recheck arg {arg} vs {instantiatedFormal} = {result}",
                    capt
                )

            if formal.hasAnnotation(defn.ConsumeAnnot):
                # The @consume annotation is added to `formal` when creating methods types.
                # See [[MethodTypeCompanion.adaptParamInfo]].
                # We need to charge the deep capture set because to inform SepCheck which set
                # is consumed.
                capt.println(i"charging deep capture set of {arg}: {argType} = {argType.deepCaptureSet}")
                markFree(argType.deepCaptureSet, arg)
            if formal.containsGlobalAny: sepCheckFormals(arg) := instantiatedFormal
            argType

        #[protected]# override open def recheckApplication(tree: Apply, qualType: Type, funType: MethodType, argTypes: List[Type])(using Context): Type =
            " Map existential captures in result to a new local `any` and implement the\n following rule:\n\n E |- q: Tq^Cq\n E |- q.f: Ta^Ca ->Cf Tr^Cr\n E |- a: Ta\n ---------------------\n E |- f(a): Tr^C\n\n Any unboxing of function `f` would be charged to the environment of the function\n so they have to appear in Cq. Since any capabilities of the result of the\n application must already be present in the application, an upper\n approximation of the result capture set is Cq \\union Ca, where `Ca`\n is the capture set of the argument.\n If the approximation might subcapture the declared result Cr, we pick it for C\n otherwise we pick Cr."
            instArgs =
                # Improve the argument types with which the method type is instantiated.
                # If the rechecked argument type is an unboxed capturing type but the previous
                # argument type is a singleton type, use the previous argument type instead.
                # This makes sure path dependent types in the function result are still well-formed.
                # An example is i25613.scala. See i16114.scala for an example why we have to
                # exclude boxed capturing types because this might lose uses stemming from unboxing
                # a function result.
                if argTypes.hasSameLengthAs(tree.args):
                    argTypes1 =
                        argTypes.zipWithConserve(tree.args):
                            case (CapturingType(_, _) as nuType, arg: Tree) if arg.tpe.isStable and arg.tpe.isTrackableRef and not nuType.hasBoxedCapset:  # stable --> there might be path dependent types with arg as prefix  # isTrackableRef --> we can get back original capture set by adaptation  # !isBoxed --> no risk of losing uses when unboxing in result
                                arg.tpe
                            case (nuType, _): nuType

                    if argTypes1 `ne` argTypes: capt.println(i"improve {argTypes} to {argTypes1} in {tree}")
                    argTypes1
                else: argTypes

            resultType = super.recheckApplication(tree, qualType, funType, instArgs)
            appType = resultToAny(resultType, Origin.ResultInstance(_, funType, tree))
            qualCaptures = qualType.captureSet
            argCaptures = argTypes.map(_.captureSet)
            match appType:
            # No longer needed since we now ensure monotonicity of closure types
            # && !resultType.captureSet.elems.exists(_.derivesFromCapTrait(defn.Caps_Unscoped))
            case CapturingType(appType1, refs) as appType if qualType.exists and not qualType.hasBoxedCapset and not resultType.hasBoxedCapset and not tree.fun.symbol.isConstructor and not resultType.captureSet.containsResultCapability and qualCaptures.mightSubcapture(refs) and argCaptures.forall(_.mightSubcapture(refs)):
                callCaptures = argCaptures.foldLeft(qualCaptures)(_ ++ _)
                appType.derivedCapturingType(appType1, callCaptures).showing(
                    i"narrow {tree}: {appType}, refs = {refs}, qual-cs = {qualType.captureSet} = {result}",
                    capt
                )
            case appType: appType

        private def isDistinct(xs: List[Type]): Boolean =
            match xs:
            case x :: xs1: xs1.isEmpty or not xs1.contains(x) and isDistinct(xs1)
            case Nil: True

        override open def instantiate(mt: MethodType, argTypes: List[Type], sym: Symbol)(using Context): Type =
            """ Handle an application of method `sym` with type `mt` to arguments of types `argTypes`.
                This means
                 - Instantiate result type with actual arguments
                 - if `sym` is a constructor, refine its type with `refineConstructorInstance`
            """
            ownType = if not mt.isResultDependent: mt.resType else: SubstParamsMap(mt, argTypes)(mt.resType)
            def instCls = ownType.finalResultType.classSymbol.asClass
            if sym.needsResultRefinement: refineConstructorInstance(ownType, mt, argTypes, instCls)
            else if sym.isSecondaryConstructor:
                # Refine primary constructor instance with a list of arguments of matching
                # length that is constructed as follows:
                #   - If the argument is for a primary constructor parameter named `x`
                #     and there is a secondary constructor parameter carrying an
                #     annotation `@caps.internal.paramAlias("x")`, pick the actual argument
                #     in `argTypes` that corresponds to this secondary constructor parameter.
                #     We assume there can be at most one such secondary constructor parameter.
                #   - Otherwise the argument is NoType.
                match instCls.primaryConstructor.info.stripPoly:
                case (primaryMt: MethodType):
                    var aliasMap := Map.empty[Name, Type]
                    for (param, argType) in sym.paramSymss.flatten.filter(_.isTerm).lazyZip(argTypes):
                        for ann in param.annotations.filter(_.matches(defn.ParamAliasAnnot)):
                            for name in ann.argumentConstantString(0): aliasMap := aliasMap.updated(name.toTermName, argType)
                    aliasedArgs = instCls.paramGetters.map(param => aliasMap.getOrElse(param.name, NoType))
                    refineConstructorInstance(ownType, primaryMt, aliasedArgs, instCls)
                case _: ownType
            else: ownType

        private def refineConstructorInstance(resType: Type, mt: MethodType, argTypes: List[Type], cls: ClassSymbol)(using Context): Type =
            """ Refine the type returned from a constructor as follows:
                 - remember types of arguments corresponding to tracked parameters in refinements.
                 - add capture set of instantiated class and capture set of constructor to capture set of result type.
                Note: This scheme does not distinguish whether a capture is made by the constructor
                only or by a method in the class. Both captures go into the result type. We
                could be more precise by distinguishing the two capture sets.
            """
            def addParamArgRefinements(core: Type, initCs: CaptureSet): (Type, CaptureSet) =
                """ First half of result pair:
                    Refine the type of a constructor call `new C(t_1, ..., t_n)`
                    to C{val x_1: T_1, ..., x_m: T_m}
                    where x_1, ..., x_m are the tracked parameters of C and
                    T_1, ..., T_m are the types of the corresponding arguments.

                    Second half: union of initial capture set, all capture sets of arguments
                    to tracked parameters, and the capture set implied by the fields of the class.
                """
                var refined: Type := core
                implied = cls.creationCapset(core)
                var allCaptures: CaptureSet := initCs ++ implied
                for (getterName, argType) in mt.paramNames.lazyZip(argTypes):
                    getter = cls.refiningGetterNamed(getterName)
                    if not getter.`is`(Private) and getter.hasTrackedParts:
                        if argType.exists:
                            if not getter.`is`(Tracked): refined := refined.refinedOverride(getterName, argType.unboxed)
                            # We can assume unboxed since the use set contributed by field selection is also the capture set
                            # So unboxing will not add anything to the use sets.
                            # This trick is also the principal reason why we can't make refineConstructorInstance
                            # an operation to work on the declared constructor types. We would miss the necessary unboxed that way.
                            # contribute to the class capture set ???
                            if getter.hasAnnotation(defn.ConsumeAnnot): () else: allCaptures ++= argType.captureSet  # We make sure in checkClassDef, point (6), that consume parameters don't
                        else: allCaptures ++= cls.mapClassCaptures(core, getter.info.captureSet)
                    else:
                        # consume parameers are not refining, since we do not want to keep the
                        # argument reference in the class instance type. But we still need to
                        # account for them in the capture set. Therefore we add the non-terminal
                        # parts of the capset of their infos to the class instance capset. Terminal
                        # parts are already accounted for in capturesImpliedByFields since
                        # contributesLocalCapsToClass is true for consume parameters.
                        consumeGetter = cls.consumeGetterNamed(getterName)
                        if consumeGetter.exists:
                            allCaptures ++= cls.mapClassCaptures(core, consumeGetter.info.captureSet.filter(not _.isTerminalCapability))
                (refined, allCaptures)

            def augmentConstructorType(core: Type, initCs: CaptureSet): Type =
                """ Augment result type of constructor with refinements and captures.
                    @param  core   The result type of the constructor
                    @param  initCs The initial capture set to add, not yet counting capture sets from arguments
                """
                match core:
                case (core: MethodType):
                    # more parameters to follow; augment result type
                    core.derivedLambdaType(resType = augmentConstructorType(core.resType, initCs))
                case CapturingType(parent, refs):
                    # can happen for curried constructors if instantiate of a previous step
                    # added capture set to result.
                    augmentConstructorType(parent, initCs ++ refs)
                case _:
                    val (refined, cs) = addParamArgRefinements(core, initCs)
                    refined.capturing(cs)

            augmentConstructorType(resType, cls.mapClassCaptures(resType, cls.useSet)).showing(
                i"constr type {mt} with {argTypes}%, % in {cls} = {result}",
                capt
            )
        end refineConstructorInstance

        override open def recheckTypeApply(tree: TypeApply, pt: Type)(using Context): Type =
            """ Recheck type applications:
                 - Map existential captures in result to new local `any`s
                 - include captures of called methods in environment
                 - don't allow `any` to appear covariantly in type arguments
                 - special handling of `contains[A, B]` calls
            """
            meth =
                match tree.fun:
                case Select(qual, nme.apply) as fun: qual.symbol.orElse(fun.symbol)
                case fun: fun.symbol

            def methDescr = if meth.exists: i"{meth}'s type " else: ""
            markFreeTypeArgs(tree.fun, meth, tree.args)
            funType = super.recheckTypeApply(tree, pt)
            res = resultToAny(funType, Origin.ResultInstance(_, funType, tree))
            includeCallCaptures(tree.symbol, res, tree)
            checkContains(tree)
            res

        override open def recheckTypeArg(arg: Tree, formal: Type, binder: PolyType)(using Context): Type =
            """ Check that capture set of type argument subcaptures capture set of bounds.
                We don't check if
                 - the bound is exactly any since that is capture polymorphic top, or
                 - the bound is FromJavaObject (the `Object` bound of Java type parameters),
                   which is the capture polymorphic top for Java interop, or
                 - the bound is singleton, since that's not a "real" bound, or
                 - the bound capture set has terminal capabilities, since we don't
                   want to upper-bound capsets by GlobalAny, or
                 - the bound refers to parameters in the same clause, since we can't
                   properly check F-bounded occurrences.
            """
            argType = super.recheckTypeArg(arg, formal, binder)
            argRefs = argType.captureSet
            hiBound = formal.bounds.hi
            boundRefs = hiBound.captureSet
            # Is `hiBound` exactly `Any`, or `FromJavaObject` (Java's `Object` bound)?
            # These are capture polymorphic top types, so they do not constrain arguments.
            isPolymorphicTop = hiBound.isExactlyAny or hiBound.isFromJavaObject

            canCheck =
                not isPolymorphicTop and not hiBound.isRef(defn.SingletonClass) and not:
                    boundRefs.elems.exists:
                        case (ref: TypeParamRef): ref.binder == binder  # F-bounded
                        case ref: ref.isTerminalCapability  # GlobalCaps cannot constrain arguments

            if canCheck:
                capt.println(i"constrain {arg}: {argType} with {hiBound}: {boundRefs}")
                checkSubset(
                    argRefs,
                    boundRefs,
                    arg.srcPos,
                    provenance = i"\nof the type parameter bound {formal.bounds.hi}"
                )
            argType

        open def checkContains(tree: TypeApply)(using Context): Unit =
            """ Faced with a tree of form `caps.contansImpl[CS, r.type]`, check that `R` is a tracked
                capability and assert that `{r} <: CS`.
            """
            match tree:
            case ContainsImpl(csArg, refArg):
                cs = csArg.nuType.captureSet
                ref = refArg.nuType
                capt.println(i"check contains {cs} , {ref}")
                match ref.stripCapturing:
                case (ref: Capability) if ref.isTracked: checkElem(ref, cs, tree.srcPos)
                case _: report.error(em"{refArg} is not a tracked capability", refArg.srcPos)
            case _: ()

        override open def recheckAssign(tree: Assign)(using Context): Type =
            lhsType = recheck(tree.lhs, LhsProto)
            recheck(tree.rhs, lhsType.widen)
            match lhsType:
            case TermRef(qualType, _) as lhsType if not lhsType.symbol.hasAnnotation(defn.UntrackedCapturesAnnot):
                checkUpdate(qualType, tree.srcPos)(i"Cannot assign to field {lhsType.name} of {qualType.showRef}")
            case _: ()
            defn.UnitType

        override open def recheckClosure(tree: Closure, pt: Type, forceDependent: Boolean)(using Context): Type =
            """ Recheck Closure node: add the captured vars of the anonymoys function
                to the result type. See also `recheckClosureBlock` which rechecks the
                block containing the anonymous function and the Closure node.
            """
            cs = tree.meth.symbol.useSet
            capt.println(i"typing closure {tree} with cvs {cs}")
            super.recheckClosure(tree, pt, forceDependent).capturing(cs).showing(
                i"rechecked closure {tree} / {pt} = {result}",
                capt
            )

        override open def recheckClosureBlock(mdef: DefDef, expr: Closure, pt: Type)(using Context): Type =
            """ Recheck a lambda of the form
                ```
                    { def $anonfun(...) = ...; closure($anonfun, ...)}
                ```
            """
            anonfun = mdef.symbol

            def hasCapsetVars(tp: Type) =
                """ Does `tp` contain capturing types with unsolved capture set variables?"""
                def isVarCapturing(tp: Type) =
                    match tp:
                    case CapturingType(_, refs): not refs.isConst
                    case _: False

                tp.existsPart(isVarCapturing, stopAt = StopAt.Package)

            def adoptCaptures(tp1: Type, tp2: Type)(using Context): Unit =
                """ Use the capture sets of `tp2` in matching capture set variables in `tp1`.
                    This is done by copying the elements from `tp2` sets to `tp1` sets
                    and marking the `tp1` sets as solved.
                """
                match (tp1.dealias, tp2.dealias):
                case (CapturingType(parent1, refs1), CapturingType(parent2, refs2)):
                    if not refs1.isConst and refs2.isConst and refs1.elems.forall(refs2.elems.contains):
                        refs1.asVar.elems := refs2.elems
                        refs1.asVar.markSolved(provisional = False)
                    adoptCaptures(parent1, parent2)
                case (CapturingType(parent1, refs1), tp2):
                    if not refs1.isConst and refs1.elems.isEmpty: refs1.asVar.markIgnored()
                    adoptCaptures(parent1, tp2)
                case (tp1, CapturingType(parent2, _)): adoptCaptures(tp1, parent2)
                case (FunctionOrMethod(args1, res1), FunctionOrMethod(args2, res2)):
                    args1.lazyZip(args2).foreach(adoptCaptures)
                    adoptCaptures(res1, res2)
                case (AppliedType(fn1, args1), AppliedType(fn2, args2)):
                    adoptCaptures(fn1, fn2)
                    args1.lazyZip(args2).foreach(adoptCaptures)
                case (RefinedType(parent1, _, rinfo1), RefinedType(parent2, _, rinfo2)):
                    adoptCaptures(parent1, parent2)
                    adoptCaptures(rinfo1, rinfo2)
                case _: ()

            def updateResult(tp: Type) = mdef.tpt.updNuType(tp)

            def matchParamsAndResult(paramss: List[ParamClause], pt: Type): Unit =
                """ Propagate what we know of parameters and results into the closure.
                    This improves error messages and avoids shortcomings of inference
                    which cannot infer new quantifiers (i24901.scala is an example).
                """
                match paramss:
                case params :: paramss1:
                    match pt.dealias:
                    case CapturingType(parent, _): matchParamsAndResult(paramss, parent)
                    case defn.PolyFunctionOf(poly: PolyType):
                        assert(params.hasSameLengthAs(poly.paramInfos))
                        resType = poly.instantiate(params.map(_.symbol.typeRef))
                        if paramss1.isEmpty:
                            # Polymorphic function without term parameters: `[T] => R`
                            if resType.isValueType and not hasCapsetVars(resType): updateResult(resType)
                        else: matchParamsAndResult(paramss1, resType)
                    case FunctionOrMethod(argTypes, resType):
                        assert(params.hasSameLengthAs(argTypes), i"{mdef} vs {pt}, {params}")
                        inContext(ctx.withOwner(anonfun)):
                            # Propagate argument types to parameter types with inferred types
                            for case (argType, param: ValDef) in argTypes.lazyZip(params):
                                match param.tpt:
                                case (paramTpt: InferredTypeTree):
                                    localArgType = globalCapToLocal(argType, Origin.Parameter(param.symbol))
                                    adoptCaptures(param.symbol.info, localArgType)
                                case _: ()
                            # Propagate fully defined result types
                            if resType.isValueType and not hasCapsetVars(resType):
                                # Try to update the declared result type of the closure `mdef.tpt` with the expected
                                # result type, in order to propagate constraints into the closure.
                                # Note: We could use adoptCaptures instead, but this seems to give somewhat worse
                                # error messages.
                                match pt:
                                case RefinedType(_, _, mt: MethodType):
                                    if not mt.isResultDependent:
                                        # If mt is result dependent we could compensate this by
                                        # internalizing `resType.substParams(mt, params.tpes)`.
                                        # But this tends to give worse error messages, so we refrain
                                        # from doing that and don't update the local result type instead.
                                        updateResult(Internalize(mt)(resType))
                                case _: updateResult(resType)
                    case SAMType(mt1, _): matchParamsAndResult(paramss, mt1.derivedLambdaType(resType = WildcardType))
                    # We get failures in stdlib's JavaCollectionWrappers.scala when we
                    # match result types against results of SAM methods. Not clear where
                    # they come from. We work around this by not passing down the result
                    # type of a SAM method.
                    case _: ()
                case Nil: ()

            openClosures := (anonfun, pt) :: openClosures
            # openClosures is needed for errors but currently makes no difference
            # TODO follow up on this
            try:
                capt.println(i"recheck closure block {mdef}: {anonfun.infoOrCompleter}")
                if not anonfun.isCompleted:
                    # anonfun is already completed if its parameter and result types do not change in cc.
                    matchParamsAndResult(mdef.paramss, pt)
                    anonfun.ensureCompleted()  # this will recheck def
                else: recheckDef(mdef, anonfun)
                recheckClosure(expr, pt, forceDependent = True)
            finally: openClosures := openClosures.tail
        end recheckClosureBlock

        private def canConstrainClosureBody(refs: CaptureSet)(using Context): Boolean =
            refs.isConst and refs != CaptureSet.Fluid and not refs.isProvisionallySolved

        private def constrainClosureCaptures(sym: Symbol, localSet: CaptureSet)(using Context): Unit =
            """ If `sym` is an anonymous function with an expected capturing type
                that is precise enough to use during rechecking of a closure body,
                constrain the use set of the function body to conform to the capture set of
                the expected type.

                We ignore imprecise expected captures, notably `Fluid` and provisional sets.
                We also ignore capsets in by-name wrappers: their captures describe evaluating the
                by-name argument, whereas a closure value produced by that evaluation is
                checked separately against the by-name result type.
            """
            match openClosures:
            case (`sym`, CapturingType(parent, refs)) :: _ if canConstrainClosureBody(refs):
                match parent.dealias:
                case defn.ByNameFunction(_): ()
                case FunctionOrMethod(_, _) | SAMType(_, _):
                    if not localSet.subCaptures(refs):
                        capt.println(i"failure to constrain closure set {localSet} against {refs}")
                case _: ()
            case _: ()

        override open def avoidLocals(tp: Type, symsToAvoid: => List[Symbol])(using Context): Type =
            """ Add var mirrors to the list of block-local symbols to avoid"""
            locals = symsToAvoid

            varMirrors =
                locals.collect:
                    case local if local.termRef.isLocalMutable: local.varMirror

            super.avoidLocals(tp, varMirrors ++ locals)

        override open def seqLiteralElemProto(tree: SeqLiteral, pt: Type, declared: Type)(using Context) =
            """ Elements of a SeqLiteral instantiate a Seq or Array parameter, so they
                should be boxed.
            """
            super.seqLiteralElemProto(tree, pt, declared).boxed

        override open def recheckValDef(tree: ValDef, sym: Symbol)(using Context): Type =
            """ Recheck val and var definitions:
                 - disallow `any` in the type of mutable vars.
                 - for externally visible definitions: check that their inferred type
                   does not refine what was known before capture checking.
                 - Interpolate contravariant capture set variables in result type.
                 - for lazy vals: create a nested environment to track captures (similar to methods)
            """
            savedEnv = curEnv
            runInConstructor = not sym.isOneOf(Param | ParamAccessor | Lazy | NonMember)
            try:
                if sym.`is`(Mutable):
                    if not sym.hasAnnotation(defn.UncheckedCapturesAnnot):
                        addendum =
                            match setup.capturedBy.get(sym):
                            case Some(encl):
                                enclStr =
                                    if encl.isAnonymousFunction:
                                        location =
                                            match setup.anonFunCallee.get(encl):
                                            case Some(meth) if meth.exists: i" argument in a call to {meth}"
                                            case _: ""

                                        s"an anonymous function{location}"
                                    else: encl.show

                                i"\n\nNote that {sym} does not count as local since it is captured by {enclStr}"
                            case _: ""

                        disallowBadRootsIn(tree.tpt.nuType, NoSymbol, i"Mutable {sym}", "have type", addendum, sym.srcPos)
                    if ccConfig.strictMutability and sym.owner.isClass and not sym.owner.derivesFrom(defn.Caps_Stateful) and not sym.hasAnnotation(defn.UntrackedCapturesAnnot):
                        report.error(
                            em"Mutable {sym} is defined in a class that does not extend `Stateful` or `Mutable`.\n                  |The variable needs to be annotated with `untrackedCaptures` to allow this.",
                            tree.namePos
                        )
                # Lazy vals need their own environment to track captures from their RHS,
                # similar to how methods work
                if sym.`is`(Lazy):
                    localSet = sym.useSet
                    if localSet `ne` CaptureSet.empty: curEnv := Env(sym, EnvKind.Regular, localSet, curEnv)
                else if runInConstructor: pushConstructorEnv()
                checkInferredResult(super.recheckValDef(tree, sym), tree)
            finally:
                if not sym.`is`(Param):
                    # Parameters with inferred types belong to anonymous methods. We need to wait
                    # for more info from the context, so we cannot interpolate. Note that we cannot
                    # expect to have all necessary info available at the point where the anonymous
                    # function is compiled since we do not propagate expected types into blocks.
                    interpolateIfInferred(tree.tpt, sym)
                def declaredCaptures = tree.tpt.nuType.captureSet
                curEnv := savedEnv
                if runInConstructor and savedEnv.owner.isClass:
                    # External capabilities in field types are counted as capabilities of the class
                    # This is different from captureSetImpliedByFields since the latter produces
                    # LocalCaps from inside the class.
                    markFree(declaredCaptures, tree, addUseInfo = False)
                if sym.owner.derivesFrom(defn.Caps_Classifier):
                    todoAtPostCheck += (() => checkFieldOfClassifiedClass(sym, declaredCaptures, sym.owner.asClass, tree.namePos))

        override open def recheckDefDef(tree: DefDef, sym: Symbol)(using Context): Type =
            """ Recheck method definitions:
                 - check body in a nested environment that tracks uses, in  a nested level,
                   and in a nested context that knows abaout Contains parameters so that we
                   can assume they are true.
                 - for externally visible definitions: check that their inferred type
                   does not refine what was known before capture checking.
                 - Interpolate contravariant capture set variables in result type unless
                   def is anonymous.
            """
            if Synthetics.isExcluded(sym): sym.info
            else:
                saved = curEnv
                localSet = sym.useSet
                if sym.isAnonymousFunction and not localSet.isConst: constrainClosureCaptures(sym, localSet)
                if localSet `ne` CaptureSet.empty: curEnv := Env(sym, EnvKind.Regular, localSet, curEnv)

                # ctx with AssumedContains entries for each Contains parameter
                bodyCtx =
                    var ac := CaptureSet.assumedContains
                    for paramSyms in sym.paramSymss:
                        for case ContainsParam(cs, ref) in paramSyms:
                            ac := ac.updated(cs, ac.getOrElse(cs, SimpleIdentitySet.empty) + ref)
                    if ac.isEmpty: ctx else: ctx.withProperty(CaptureSet.AssumedContains, Some(ac))

                try: checkInferredResult(super.recheckDefDef(tree, sym)(using bodyCtx), tree)
                finally:
                    if not sym.isAnonymousFunction:
                        # Anonymous functions propagate their type to the enclosing environment
                        # so it is not in general sound to interpolate their types.
                        interpolateIfInferred(tree.tpt, sym)
                    else if sym.info.hasCapInResult:
                        # If the info has an `any` in its result, this would be propagated
                        # into the function type tp ensure monotonicity. We should do this
                        # only if the _body_ of the lambda has an `any` in its type, not
                        # if the `any` just came from the expected type. So if there is an `any`
                        # in the expected type we sharpen the declared type to be the body's type.
                        # Why not sharpen unconditionally? This would also overwrite `fresh`
                        # with the body's type, and thereby make it impossible to define lambdas
                        # that return fresh results.
                        tree.tpt.updNuType(tree.rhs.nuType)
                    curEnv := saved

        open def checkInferredResult(tp: Type, tree: ValOrDefDef)(using Context): Type =
            """ Two tests for member definitions with inferred types:

                 1. If val or def definition with inferred (result) type is visible
                    in other compilation units, check that the actual inferred type
                    conforms to the expected type where all inferred capture sets are dropped.
                    This ensures that if files compile separately, they will also compile
                    in a joint compilation.
                 2. If a val has an inferred type with a terminal capability in its capture set,
                    check that this capability is subsumed by the capset that was inferred
                    for the class from its other fields via `captureSetImpliedByFields`.
                    That capset is defined to take into account all fields but is computed
                    only from fields with explicitly given types in order to avoid cycles.
                    See comment on Setup.fieldsWithExplicitTypes. So we have to make sure
                    that fields with inferred types would not change that capset.
                    REPL wrapper objects are exempt since they are invisible to the user
                    and should not impose explicit type requirements on REPL definitions.
            """
            sym = tree.symbol

            def fail(tree: Tree, expected: Type, notes: List[Note]): Unit =
                def maybeResult = if sym.`is`(Method): " result" else: ""
                report.error(
                    em"{sym} needs an explicit{maybeResult} type because the inferred type does not conform to\n              |the type that is externally visible in other compilation units.\n              |\n              | Inferred type          : {tree.tpe}\n              | Externally visible type: {expected}",
                    tree.srcPos
                )

            def addendum(expected: Type) =
                Note:
                    def result = if tree.isInstanceOf[ValDef]: "" else: " result"
                    i"\n          |\n          |Note that the expected type {expected}\n          |is the previously inferred{result} type of {sym}\n          |which is also the type seen in separately compiled sources.\n          |The new inferred type {tp}\n          |must conform to this type."

            def covers(classCapset: CaptureSet, fieldClassifiers: List[ClassSymbol]): Boolean =
                fieldClassifiers.forall: cls =>
                    classCapset.elems.exists:
                        case (localCap: LocalCap): cls.isSubClass(localCap.hiddenSet.classifier)
                        case _: False

            match tree.tpt:
            case (tpt: InferredTypeTree):
                # Test point (1) of doc comment above
                if not sym.isExemptFromExplicitChecks and not sym.needsResultRefinement:  # Symbols that can't be seen outside the compilation unit can have inferred types  # If we refine the result type anyway, the inferred type does not matter  # Symbols that can't be seen outside the compilation unit can have inferred types
                    expected = tpt.tpe.dropAllRetains
                    # The check that inferred <: expected is done after recheck so that it
                    # does not interfere with normal rechecking by constraining capture set variables.
                    todoAtPostCheck += (() => withGlobalCapAsRoot(testAdapted(tp, expected, tree.rhs, addendum(expected) :: Nil)(fail)))

                # Test point (2) of doc comment above
                def isToplevelDefsInEmptyPackage(cls: Symbol) =
                    cls.isPackageObject and cls.enclosingPackageClass.isEmptyPackage

                if sym.owner.isClass and not isToplevelDefsInEmptyPackage(sym.owner) and not sym.owner.name.isReplWrapperName and contributesLocalCapToClass(sym) and not CaptureSet.isAssumedPure(sym):  # REPL wrappers are invisible to the user
                    todoAtPostCheck += local:
                        () =>
                            cls = sym.owner.asClass
                            fieldClassifiers = sym.classifiersOfLocalCapsInInfo
                            classCapset = cls.creationCapset()
                            if not covers(classCapset, fieldClassifiers):
                                report.error(
                                    em"{sym} needs an explicit type because it captures a root capability in its type {tree.tpt.nuType}.\n                      |Fields capturing a root capability need to be given an explicit type unless the capability is already\n                      |subsumed by the computed capability of the enclosing class.",
                                    tpt.srcPos
                                )
            case _: ()
            tp

        open def checkFieldOfClassifiedClass(fld: Symbol, cs: CaptureSet, cls: ClassSymbol, pos: SrcPos)(using Context): Unit =
            """ Check that field `fld` with type `cs` only captures capabilities that conform to
                the classifier of `cls`.
            """
            if not fld.name.`is`(WildcardParamName):
                for ref in cs.elems:
                    #println(i"checking $fld: $ref, ${ref.transClassifiers}, ${cs.transClassifiers} / ${cs.isConst}")
                    def fail(classified: String) =
                        captures = if ref.isTerminalCapability: "" else: i" captures {ref.showAsCapability} which"
                        report.error(
                            em"{fld}'s type {fld.info}{captures} is {classified},\n                  |but it is a field of {cls} which is classied as {cls.classifier.typeRef}.\n                  |Field classifiers have to conform to the classifier of the containing class.",
                            pos
                        )

                    match ref.transClassifiers:
                    case Classifiers.Unclassified: fail("unclassified")
                    case Classifiers.ClassifiedAs(cs):
                        for c in cs: if not c.derivesFrom(cls.classifier): fail(i"classified as {c.typeRef}")
                    case _: ()

        open def checkFieldCaptures(cls: ClassSymbol)(using Context): Unit =
            """ Check: If `cls` is externally visible and has fields with `any` types, it must
                extend Capability.
            """
            capFields = cls.capturesImpliedByFields(cls.appliedRef).fields
            if not cls.isExemptFromExplicitChecks and not cls.derivesFromCapability and capFields.nonEmpty:
                fields =
                    if capFields.length == 1: i"a field `{capFields.head.name}` with `any` in its type"
                    else: i"fields `{capFields.map(_.name).mkString("`, `")}` with `any` in their types"

                if cls.isPackageObject:
                    report.error(
                        em"{fields} need to be put in an object that extends Capability",
                        capFields.head.srcPos
                    )
                else: report.error(em"{cls} needs to extend Capability since it has {fields}.", cls.srcPos)

        override open def skipRecheck(sym: Symbol)(using Context): Boolean =
            """ The normal rechecking if `sym` was already completed before"""
            completed.contains(sym)

        open def completeDef(tree: ValOrDefDef, sym: Symbol, completer: LazyType)(using Context): Unit =
            """ Check a ValDef or DefDef as an action performed in a completer. Since
                these checks can appear out of order, we need to first create the correct
                environment for checking the definition.
            """
            saved = curEnv
            try:
                # Setup environment to reflect the new owner.
                val envForOwner: Map[Symbol, Env] = curEnv.outersIterator.map(e => (e.owner, e)).toMap

                def restoreEnvFor(sym: Symbol): Env =
                    if definesEnv(sym):
                        localSet = sym.useSet
                        if localSet `eq` CaptureSet.empty: rootEnv
                        else:
                            match envForOwner.get(sym):
                            case Some(e): e
                            case `None`: Env(sym, EnvKind.Regular, localSet, restoreEnvFor(sym.owner))
                    else: restoreEnvFor(sym.owner)

                curEnv := restoreEnvFor(sym.owner)
                capt.println(i"Complete {sym} in {curEnv.outersIterator.toList.map(_.owner)}")
                try: recheckDef(tree, sym)
                finally: completed += sym
            finally: curEnv := saved

        override open def recheckTypeDef(tree: TypeDef, sym: Symbol)(using Context): Type =
            try: super.recheckTypeDef(tree, sym)
            finally: completed += sym

        override open def recheckClassDef(tree: TypeDef, impl: Template, cls: ClassSymbol)(using Context): Type =
            """ Recheck classDef by enforcing the following class-specific capture set relations:
                 1. The capture set of a class includes the capture sets of its parents.
                 2. The capture set of the self type of a class includes the capture set of the class.
                 3. The capture set of the self type of a class includes the capture set of every class
                    parameter, unless the parameter is marked @constructorOnly or @untrackedCaptures.
                 4. If the class extends a pure base class, the capture set of the self type must be empty.
                 5. Check that trait parents represented as applied types don't have `any` in their
                    type arguments. Charge deep capture sets of type arguments to non-reserved typevars
                    to the environment. Other generic parents are represented as TypeApplys, where the
                    same check is already done in the TypeApply.
                 6. Check that capture sets of fields are compatibe with declared extensions of
                    the class.
            """
            localSet = cls.useSet
            # (1) Capture set of a class includes the capture sets of its parents
            for parent in impl.parents:
                #[ (1) ]# checkSubset(
                    parent.tpe.classSymbol.useSet,
                    localSet,
                    parent.srcPos,
                    provenance = i"\nof the references allowed to be captured by {cls}"
                )
            saved = curEnv
            curEnv := Env(cls, EnvKind.Regular, localSet, curEnv)
            try:
                # (2) Capture set of self type includes capture set of class
                thisSet = cls.classInfo.selfType.captureSet.withDescription(i"of the self type of {cls}")
                withGlobalCapAsRoot(#[ OK? We need this here since self types use GlobalAny instead of a LocalCap ]# checkSubset(localSet, thisSet, tree.srcPos))
                # (3) Capture set of self type includes capture sets of tracked parameters
                for param in cls.paramGetters:
                    if param.isTrackedParamAccessor:
                        withGlobalCapAsRoot(#[ OK? We need this here since self types use GlobalAny instead of a LocalCap ]# checkSubset(param.termRef.captureSet, thisSet, param.srcPos))
                # (3b) Capture set of self type covers creation capture set (including fresh)
                withGlobalCapAsRoot(checkSubset(cls.creationCapset(), thisSet, tree.srcPos))
                # (4) If class extends Pure, capture set of self type is empty
                for pureBase in cls.pureBaseClass:  # (4)
                    def selfTypeTree =
                        impl.body.collect:
                            case TypeDef(tpnme.SELF, rhs): rhs
                        .headOption.getOrElse(tree).orElse(tree)
                    # Use class tree if self type tree is missing ...
                    # ... or empty.

                    checkSubset(
                        thisSet,
                        CaptureSet.empty.withDescription(i"of pure base class {pureBase}"),
                        selfTypeTree.srcPos
                    )
                # (5) Check AppliedType parents
                for case (tpt: TypeTree) in impl.parents:
                    match tpt.tpe:
                    case AppliedType(fn, args): markFreeTypeArgs(tpt, fn.typeSymbol, args.map(TypeTree(_)))
                    case _: ()
                checkFieldCaptures(cls)
                super.recheckClassDef(tree, impl, cls)
            finally:
                if cls.`is`(ModuleClass): interpolate(cls.sourceModule.info, cls.sourceModule)
                else: capt.println(i"Use set of {cls} = {cls.useSet}, self type: {cls.classInfo.selfType}")
                completed += cls
                curEnv := saved
        end recheckClassDef

        override open def recheckTyped(tree: Typed)(using Context): Type =
            """ If type is of the form `T @requiresCapability(x)`,
                mark `x` as free in the current environment. This is used to require the
                correct `CanThrow` capability when encountering a `throw`.
            """
            match tree.tpt.tpe:
            case AnnotatedType(_, annot) if annot.symbol == defn.RequiresCapabilityAnnot:
                match annot.tree:
                case Apply(_, cap :: Nil): markFree(cap.symbol, tree)
                case _: ()
            case _: ()
            super.recheckTyped(tree)

        override open def recheckTry(tree: Try, pt: Type)(using Context): Type =
            """ Under the sealed policy and with saferExceptions, disallow `any` in the
                result type of a try
            """
            tryOwner =
                match Setup.firstCanThrowEvidence(tree.expr):
                case Some(vd): vd.symbol.owner
                case `None`: ctx.owner

            bodyType = inContext(ctx.withOwner(tryOwner))(recheck(tree.expr, pt))
            tp = recheckTryRest(bodyType, tree.cases, tree.finalizer, pt)
            if Feature.enabled(Feature.saferExceptions):
                disallowBadRootsIn(
                    tp,
                    ctx.owner,
                    "The result of `try`",
                    "have type",
                    "\nThis is often caused by a locally generated exception capability leaking as part of its result.",
                    tree.srcPos
                )
            tp

        #[ Currently not needed, since capture checking takes place after ElimByName.
         * Keep around in case we need to get back to it
        def recheckByNameArg(tree: Tree, pt: Type)(using Context): Type =
          val closureDef(mdef) = tree: @unchecked
          val arg = mdef.rhs
          val localSet = CaptureSet.Var()
          curEnv = Env(mdef.symbol, localSet, isBoxed = false, curEnv)
          val result =
            try
              inContext(ctx.withOwner(mdef.symbol)) {
                recheckStart(arg, pt).capturing(localSet)
              }
            finally curEnv = curEnv.outer
          recheckFinish(result, arg, pt)
        ]#

        open def pushConstructorEnv()(using Context): Unit =
            """ If environment is owned by a class, run in a new environment owned by
                its primary constructor instead.
            """
            if curEnv.owner.isClass:
                constr = curEnv.owner.primaryConstructor
                if constr.exists: curEnv := Env(constr, EnvKind.Regular, constr.useSet, curEnv)

        override open def recheckStat(stat: Tree)(using Context): Unit =
            saved = curEnv
            if not stat.isInstanceOf[MemberDef]: pushConstructorEnv()
            try: recheck(stat)
            finally: curEnv := saved

        override open def recheck(tree: Tree, pt: Type = WildcardType)(using Context): Type =
            """ The main recheck method does some box adapation for all nodes:
                 - If expected type `pt` is boxed and the tree is a lambda or a reference,
                   don't propagate free variables.
                 - If the expected type is not boxed but the result type is boxed,
                   simulate an unboxing by adding all references in the boxed capture set
                   of the result type to the current environment.
            """
            saved = curEnv
            match tree:
            case (_: RefTree) | closureDef(_) if pt.isBoxed:
                curEnv := Env(curEnv.owner, EnvKind.Boxed, CaptureSet.Var(curEnv.owner), curEnv)
            case _: ()

            res =
                printOnAssertionError(i"error while rechecking {tree} against {pt}"):
                    try:
                        if capt `eq` noPrinter: super.recheck(tree, pt)
                        else:
                            trace.force(i"rechecking {tree} with pt = {pt}", recheckr, show = True)(super.recheck(tree, pt))
                    finally: curEnv := saved

            if tree.isTerm and not pt.isBoxed and pt != LhsProto: markFree(res.boxedCaptureSet, tree)
            res
        end recheck

        # ------------------ Adaptation -------------------------------------
        #
        # Adaptations before checking conformance of actual vs expected:
        #
        #   - Convert function to dependent function if expected type is a dependent function type
        #     (c.f. alignDependentFunction).
        #   - Relax expected capture set containing `this.type`s by adding references only
        #     accessible through those types (c.f. addOuterRefs, also #14930 for a discussion).
        #   - Adapt box status and environment capture sets by simulating box/unbox operations.

        private inline val debugSuccesses = False
        type BoxErrors = mutable.ListBuffer[Message] | Null

        private def addApproxAddenda(using Context): TypeAccumulator[List[Note]] =
            """ Addendas for error messages that show where we have under-approximated by
                mapping of a capability in contravariant position to the empty set because
                the original result type of the map was not itself a capability.
            """
            new TypeAccumulator:
                def apply(notes: List[Note], t: Type) =
                    match t:
                    case CapturingType(t, CaptureSet.EmptyWithProvenance(ref, mapped)):
                        #[ val (origCore, kind) = original match
                          case tp @ AnnotatedType(parent, ann) if ann.hasSymbol(defn.ReachCapabilityAnnot) =>
                            (parent, " deep")
                          case _ =>
                            (original, "")]#
                        Note(i"\n                   |\n                   |Note that a capability {ref} in a capture set appearing in contravariant position\n                   |was mapped to {mapped} which is not a capability. Therefore, it was under-approximated to the empty set.") :: notes
                    case _: foldOver(notes, t)

        override open def checkConformsExpr(actual: Type, expected: Type, tree: Tree, notes: List[Note])(using Context): Type =
            """ Massage `actual` and `expected` types before checking conformance.
                Massaging is done by the methods following this one:
                 - align dependent function types and add outer references in the expected type
                 - adapt boxing in the actual type
                If the resulting types are not compatible, try again with an actual type
                where local capture roots are instantiated to root variables.
            """
            saved = ccState.ignoreClassifiers
            printOnAssertionError(i"error while checking {tree}: {actual} against {expected}"):
                try:
                    match tree:
                    case (tree: TypeApply) if tree.symbol == defn.Any_typeCast: ccState.ignoreClassifiers := True
                    case _: ()
                    testAdapted(actual, expected, tree, notes)(err.typeMismatch)
                finally: ccState.ignoreClassifiers := saved

        @annotation.tailrec private def findImpureUpperBound(tp: Type)(using Context): Type =
            match tp:
            case (_: SingletonType): findImpureUpperBound(tp.widen)
            case (tp: TypeRef) if tp.symbol.isAbstractOrParamType:
                match tp.info:
                case TypeBounds(_, hi) if hi.isBoxed: hi
                case TypeBounds(_, hi): findImpureUpperBound(hi)
                case _: NoType
            case _: NoType

        inline def testAdapted(actual: Type, expected: Type, tree: Tree, notes: List[Note])(fail: (Tree, Type, List[Note]) => Unit)(using Context): Type =
            var expected1 := alignDependentFunction(expected, actual.stripCapturing)
            falseDeps = expected1 `ne` expected

            actual1 =
                if expected.stripCapturing.isInstanceOf[SelectionProto]:
                    # If the expected type is a `SelectionProto`, we should be careful about cases when
                    # the actual type is a type parameter (for instance, `X <: box IO^`).
                    # If `X` were not widen to reveal the boxed type, both sides are unboxed and thus
                    # no box adaptation happens. But it is unsound: selecting a member from `X` implicitly
                    # unboxes the value.
                    #
                    # Therefore, when the expected type is a selection proto, we conservatively widen
                    # the actual type to strip type parameters.
                    hi = findImpureUpperBound(actual)
                    if not hi.exists: actual else: hi
                else: actual

            actualBoxed = adapt(actual1, expected1, tree)
            #println(i"check conforms $actualBoxed <<< $expected1")

            if actualBoxed `eq` actual:
                # Only `addOuterRefs` when there is no box adaptation
                expected1 := addOuterRefs(expected1, actual, tree.srcPos)

            def nestedLambdas(mdef: DefDef): List[Symbol] =
                mdef.symbol :: mdef.rhs.matchWith:
                    case closureDef(mdef1): nestedLambdas(mdef1)
                    case _: Nil

            def existentialWiden(notes: List[Note]): Type =
                """ Try to convert ResultCaps that are classified as Unscoped
                    back to local caps, if they were generated as parts of the types
                    of closures. I.e. a closure such as

                        () => Ref()

                    is initially given type `() -> Ref^{fresh}`. This means it could not
                    be passed to a method `withFile` declared as `withFile[T](op: File^ => T)`.
                    By adapting its type to `() => Ref^` we make it fit. Test cases are in
                    ref-with-file.scala and lambda-fresh.scala.
                """
                match tree:
                case closureDef(mdef):
                    mappable =
                        [rc
                        for case IncludeFailure(cs, rc: ResultCap, _) in notes
                        if local:
                            rc.classifier.derivesFrom(defn.Caps_Unscoped)
                            and nestedLambdas(mdef).contains(rc.primaryResultCap.origin.ccOwner.enclosingMethod)
                        ]

                    if mappable.isEmpty: NoType
                    else:
                        core = RetractResult(SimpleIdentitySet(*mappable))(actual)
                        core.capturing(core.impliedLambdaCaptures).showing(
                            i"try existential widen {actual} to {result}",
                            capt
                        )
                case _: NoType

            def tryType(actualBoxed: Type)(alt: List[Note] => Type): Type =
                match TypeComparer.compareResult(isCompatible(actualBoxed, expected1)):
                case TypeComparer.CompareResult.Fail(cmpNotes): alt(cmpNotes)
                case _:
                    if debugSuccesses:
                        match tree:
                        case Ident(_):
                            println:
                                i"SUCCESS {tree} for {actual} <:< {expected}:\n{TypeComparer.explained(_.isSubType(actualBoxed, expected1))}"
                        case _: ()
                    actualBoxed

            def tryAltType(altActual: Type)(alt: => Type): Type =
                if altActual.exists and (altActual `ne` actual):
                    altActualBoxed = adapt(altActual, expected1, tree)
                    tryType(altActualBoxed)(_ => alt)
                else: alt

            # When the actual type is a named type, and the previous attempt failed, try to widen the named type
            # and try another time. This is useful for cases like:
            #
            #    def id[X <: box IO^{a}](x: X): IO^{a} = x
            #
            # When typechecking the body, we need to show that `(x: X)` can be typed at `IO^{a}`.
            # In the first attempt, since `X` is simply a parameter reference, we treat it as non-boxed and perform
            # no box adptation. But its upper bound is in fact boxed, and adaptation is needed for typechecking the body.
            # In those cases, we widen such types and try box adaptation another time.
            tryType(actualBoxed): cmpNotes =>
                tryAltType(findImpureUpperBound(actual)):
                    tryAltType(existentialWiden(cmpNotes)):
                        capt.println(i"conforms failed for {tree}: {actual} vs {expected}")
                        if falseDeps: expected1 := unalignFunction(expected1)
                        toAdd0 = notes ++ cmpNotes
                        toAdd1 = addApproxAddenda(toAdd0, expected1)
                        failTree = if definedSym(tree).exists: tree else: tree.withType(actualBoxed)
                        fail(failTree, expected1, toAdd1)
                        actual

        private def alignDependentFunction(expected: Type, actual: Type)(using Context): Type =
            """ Turn `expected` into a dependent function when `actual` is dependent."""
            def recur(expected: Type): Type =
                match expected.dealias:
                case CapturingType(eparent, refs) as expected: expected.derivedCapturingType(recur(eparent), refs)
                case defn.FunctionOf(args, resultType, isContextual) as expected if defn.isNonRefinedFunction(expected):
                    match actual:
                    case defn.RefinedFunctionOf(rinfo: MethodType):
                        depFun(args, resultType, isContextual, rinfo.paramNames)
                    case _: expected
                case defn.RefinedFunctionOf(einfo: MethodType) as expected if einfo.allParamNamesSynthetic:
                    match actual:
                    case defn.RefinedFunctionOf(ainfo: MethodType) if not ainfo.allParamNamesSynthetic and ainfo.paramNames.hasSameLengthAs(einfo.paramNames):
                        einfo.derivedLambdaType(paramNames = ainfo.paramNames).toFunctionType(alwaysDependent = True)
                    case _: expected
                case _: expected

            recur(expected)

        private def unalignFunction(tp: Type)(using Context): Type =
            match tp:
            case CapturingType(parent, refs) as tp: tp.derivedCapturingType(unalignFunction(parent), refs)
            case defn.RefinedFunctionOf(mt): mt.toFunctionType(alwaysDependent = False)
            case _: tp

        private def addOuterRefs(expected: Type, actual: Type, pos: SrcPos)(using Context): Type =
            """ For the expected type, implement the rule outlined in #14390:
                 - when checking an expression `a: Ta^Ca` against an expected type `Te^Ce`,
                 - where the capture set `Ce` contains Cls.this,
                 - and where all method definitions enclosing `a` inside class `Cls`
                   have only pure parameters,
                 - add to `Ce` all references to variables or this-references in `Ca`
                   that are outside `Cls`. These are all accessed through `Cls.this`,
                   so we can assume they are already accounted for by `Ce` and adding
                   them explicitly to `Ce` changes nothing.
                 - To make up for this, we also add these variables to the capture set of `Cls`,
                   so that all instances of `Cls` will capture these outer references.
                So in a sense we use `{Cls.this}` as a placeholder for certain outer captures.
                that we needed to be subsumed by `Cls.this`.
            """
            def isPure(info: Type): Boolean =
                match info:
                case (info: PolyType): isPure(info.resType)
                case (info: MethodType): info.paramInfos.forall(_.captureSet.isAlwaysEmpty) and isPure(info.resType)
                case _: True

            def isPureContext(owner: Symbol, limit: Symbol): Boolean =
                if owner == limit: True
                else if not owner.exists: False
                else: isPure(owner.info) and isPureContext(owner.owner, limit)

            # Augment expected capture set `erefs` by all references in actual capture
            # set `arefs` that are outside some `C.this.type` reference in `erefs` for an enclosing
            # class `C`. If an added reference is not a ThisType itself, add it to the capture set
            # (i.e. use set) of the `C`. This makes sure that any outer reference implicitly subsumed
            # by `C.this` becomes a capability of every instance of `C`.
            def augment(erefs: CaptureSet, arefs: CaptureSet): CaptureSet =
                (erefs /: erefs.elems): (erefs, eref) =>
                    match eref:
                    case (eref: ThisType) if isPureContext(ctx.owner, eref.cls):
                        outerRefs = arefs.filter(aref => eref.cls.isProperlyContainedIn(aref.pathOwner))
                        # Include implicitly added outer references in the capture set of the class of `eref`.
                        # we don't need to add outer ThisTypes as these are anyway added as path
                        # prefixes at the use site. And this exemption is required since capture sets
                        # of non-local classes are always empty, so we can't add an outer this to them.
                        for outerRef in outerRefs.elems:
                            if not erefs.elems.contains(outerRef) and not outerRef.pathRoot.isInstanceOf[ThisType]:
                                checkElem(
                                    outerRef,
                                    eref.cls.useSet,
                                    pos,
                                    provenance = i" of the enclosing class {eref.cls}.\n                         |The reference was included since we tried to establish that {arefs} <: {erefs}"
                                )
                        erefs ++ outerRefs
                    case _: erefs

            match expected:
            case CapturingType(ecore, erefs):
                erefs1 = augment(erefs, actual.captureSet)
                if erefs1 `ne` erefs: capt.println(i"augmented {expected} from {actual.captureSet} --> {erefs1}")
                expected.derivedCapturingType(ecore, erefs1)
            case _: expected
        end addOuterRefs

        private def debugShowEnvs()(using Context): Unit =
            """ A debugging method for showing the envrionments during capture checking."""
            def showEnv(env: Env): String = i"Env({env.owner}, {env.kind}, {env.captured})"
            sb = StringBuilder()

            @annotation.tailrec def walk(env: Env): Unit =
                if not env.isRoot:
                    sb ++= showEnv(env)
                    sb ++= "\n"
                    walk(env.outer)

            sb ++= "===== Current Envs ======\n"
            walk(curEnv)
            sb ++= "===== End          ======\n"
            println(sb.result())

        open def adaptBoxed(actual: Type, expected: Type, tree: Tree, covariant: Boolean, alwaysConst: Boolean)(using Context): Type =
            """ Adapt `actual` type to `expected` type by inserting boxing and unboxing conversions

                @param alwaysConst  always make capture set variables constant after adaptation
            """
            def recur(actual: Type, expected: Type, covariant: Boolean): Type =
                def adaptShape(actualShape: Type, boxed: Boolean): (Type, CaptureSet) =
                    """ Adapt the inner shape type: get the adapted shape type, and the capture set leaked during adaptation
                        @param boxed   if true we adapt to a boxed expected type
                    """
                    match actualShape:
                    case FunctionOrMethod(aargs, ares):
                        saved = curEnv
                        curEnv :=
                            Env(
                                curEnv.owner,
                                if boxed: EnvKind.Boxed else: EnvKind.NestedInOwner,
                                CaptureSet.Var(curEnv.owner),
                                if boxed: None else: curEnv
                            )
                        try:
                            val (eargs, eres) =
                                match expected.dealias.stripCapturing:
                                case FunctionOrMethod(eargs, eres): (eargs, eres)
                                case _: (aargs.map(_ => WildcardType), WildcardType)
                            aargs1 = aargs.zipWithConserve(eargs)(recur(_, _, not covariant))
                            ares1 = recur(ares, eres, covariant)

                            resTp =  # optimize to avoid redundant matches
                                if (aargs1 `eq` aargs) and (ares1 `eq` ares): actualShape
                                else: actualShape.derivedFunctionOrMethod(aargs1, ares1)

                            match curEnv.captured:
                            case (cs: CaptureSet.Var): cs.markSolved(provisional = True)
                            case _: ()
                            (resTp, curEnv.captured)
                        finally: curEnv := saved
                    case _: (actualShape, CaptureSet())
                end adaptShape

                #val adaptStr = i"adapting $actual ${if covariant then "~~>" else "<~~"} $expected"
                #println(adaptStr)

                # Get wildcards out of the way
                match expected:
                case (_: WildcardType): return actual
                case _: ()
                match actual:
                case FlexibleType(hi) as actual: return actual.derivedFlexibleType(recur(hi, expected, covariant))
                case (actual: (AppliedType | MatchType)):
                    # Adapt a reducible match type according to its reduct, since the reduct
                    # can be boxed. E.g. `Fst[(box C^{c}, Int)]` reduces to `box C^{c}`.
                    reduced = actual.tryNormalize
                    if reduced.exists:
                        adapted = recur(reduced, expected, covariant)
                        return if adapted `eq` reduced: actual else: adapted
                case AndType(CapturingType(parent1, refs1) as tp1, CapturingType(parent2, refs2) as tp2) if tp1.isBoxed == tp2.isBoxed:
                    # Pull out capture sets of intersections, so that they can be unboxed.
                    # E.g. `box () ->{x} Unit & box () ->{y} Unit` arises from instantiating `T & U`.
                    return:
                        recur(CapturingType(AndType(parent1, parent2), refs1 ** refs2, tp1.isBoxed), expected, covariant)
                case OrType(CapturingType(parent1, refs1) as tp1, CapturingType(parent2, refs2) as tp2) as actual if tp1.isBoxed == tp2.isBoxed:
                    return:
                        recur(
                            CapturingType(OrType(parent1, parent2, actual.isSoft), refs1 ++ refs2, tp1.isBoxed),
                            expected,
                            covariant
                        )
                case _: ()
                # Decompose the actual type into the inner shape type, the capture set and the box status
                actualShape = if actual.isFromJavaObject: actual else: actual.stripCapturing
                actualIsBoxed = actual.hasBoxedCapset
                # We also need to do adapation if acual has nested boxed capture sets
                # See neg-custom-args/captures/box-adapt-cov.scala for a test case where
                # there would be a spurious 3rd error if we only adapt if the toplevel capset of
                # actual is boxed.

                # A box/unbox should be inserted, if the actual box status mismatches with the expectation
                needsAdaptation = actualIsBoxed != expected.isBoxed
                # Whether to insert a box or an unbox?
                insertBox = needsAdaptation and covariant != actualIsBoxed
                # Adapt the inner shape type: get the adapted shape type, and the capture set leaked during adaptation
                val (adaptedShape, leaked) = adaptShape(actualShape, insertBox)

                # Capture set of the term after adaptation
                captures =
                    cs = actual.captureSet
                    if covariant: cs ++ leaked
                    else:
                        if not leaked.subCaptures(cs):
                            report.error(
                                em"{expected} cannot be box-converted to {actual.capturing(leaked)}\n                    |since the additional capture set {leaked} resulting from box conversion is not allowed in {actual}",
                                tree.srcPos
                            )
                        cs

                def adaptedType(resultBoxed: Boolean) =
                    if (adaptedShape `eq` actualShape) and leaked.isAlwaysEmpty and actualIsBoxed == resultBoxed: actual
                    else:
                        adaptedShape.capturing(if alwaysConst: CaptureSet(captures.elems) else: captures).forceBoxStatus:
                            resultBoxed

                if needsAdaptation and not insertBox:  # we are unboxing
                    criticalSet =
                        #[ the set with which we unbox ]# if covariant:
                            if expected.expectsReadOnly and actual.derivesFromStateful: captures.readOnly else: captures
                        else: expected.captureSet
                    # contravarant: we unbox with captures of epected type

                    #debugShowEnvs()
                    markFree(criticalSet, tree)
                # Compute the adapted type.
                # The result is boxed if actual is boxed and we don't need to adapt,
                # or if actual is unboxed and we do need to adapt.
                resultIsBoxed = actualIsBoxed != needsAdaptation
                if (adaptedShape `eq` actualShape) and leaked.isAlwaysEmpty and actualIsBoxed == resultIsBoxed:
                    actual
                else:
                    adaptedShape.capturing(if alwaysConst: CaptureSet(captures.elems) else: captures).forceBoxStatus:
                        resultIsBoxed
            end recur

            recur(actual, expected, covariant)
        end adaptBoxed

        private def improveCaptures(widened: Type, prefix: Type)(using Context): Type =
            """ If actual is a tracked Capability `a` and widened is a capturing type T^C,
                improve `T^C` to `T^{a}`, following the VAR rule of CC.
                TODO: We probably should do this also for other top-level occurrences of captures
                E.g.
                  class Foo { def a: C^{io}; val def: C^{async} }
                  val foo: Foo^{io, async}
                Then
                  foo: Foo { def a: C^{foo}; def b: C^{foo} }^{foo}
            """
            match prefix:
            case (ref: Capability) if ref.isTracked:
                match widened:
                case CapturingType(p, refs) as widened if ref.singletonCaptureSet.mightSubcapture(refs) and not widened.isBoxed:
                    widened.derivedCapturingType(p, ref.singletonCaptureSet).showing(
                        i"improve {widened} to {result}",
                        capt
                    )
                case _: widened
            case _: widened

        private def noWiden(actual: Type, expected: Type)(using Context): Boolean =
            """ An actual singleton type should not be widened if the expected type is a
                LhsProto, or a singleton type, or a path selection with a stable value
            """
            actual.isSingleton and expected.matchWith:
                case (expected: PathSelectionProto): not expected.selector.isOneOf(UnstableValueFlags)
                case _: expected.stripCapturing.isSingleton or expected == LhsProto

        open def adapt(actual: Type, expected: Type, tree: Tree)(using Context): Type =
            """ Adapt `actual` type to `expected` type. This involves:
                 - narrow toplevel captures of `x`'s underlying type to `{x}` according to CC's VAR rule
                 - narrow nested captures of `x`'s underlying type to `{x*}`
                 - do box adaptation
            """
            if noWiden(actual, expected) or tree.removeAttachment(NoWiden).isDefined:
                match expected:
                case CapturingType(_, _) as expected if expected.isBoxed:
                    # actual is a singleton type and expected is of the form box x.type^cs.
                    # Convert actual to the same form.
                    actual.boxDeeply.showing(i"adapt single {actual} / {result} vs {expected}", capt)
                case _: actual
            else:
                # Compute the widened type. Drop `@consume` annotations from the type,
                # since they obscure the capturing type.
                widened = actual.widen.dealiasKeepAnnots.dropAnnot(defn.ConsumeAnnot)
                improvedVAR = improveCaptures(widened, actual)
                adaptedReadOnly = adaptReadOnly(improvedVAR, actual, expected, tree)
                adapted = adaptBoxed(adaptedReadOnly, expected, tree, covariant = True, alwaysConst = False)
                if adapted `eq` improvedVAR: actual  # no read-only-adaptation, no reaches added, no box-adaptation  # might as well use actual instead of improved widened
                else: adapted.showing(i"adapt {actual} vs {expected} = {adapted}", capt)
        end adapt

        # ---- Unit-level rechecking -------------------------------------------

        open def checkOverrides =
            """ Check overrides again, taking capture sets into account.
                TODO: Can we avoid doing overrides checks twice?
                We need to do them here since only at this phase CaptureTypes are relevant
                But maybe we can then elide the check during the RefChecks phase under captureChecking?
            """
            new TreeTraverser:
                open class OverridingPairsCheckerCC(clazz: ClassSymbol, _self_ : Type, tree: Tree)(using Context) extends OverridingPairsChecker(clazz, _self_):
                    override open def needsCheck(overriding: Symbol, overridden: Symbol)(using Context): Boolean =
                        """ Omit the check if one of {overriding,overridden} was nnot capture checked"""
                        not setup.isPreCC(overriding) and not setup.isPreCC(overridden)

                    override open def adaptOverridePair(member: Symbol, memberTp: Type, otherTp: Type)(using Context): Option[(Type, Type)] =
                        """ Perform box adaptation for override checking"""
                        if member.isType:
                            match memberTp:
                            case TypeAlias(_):
                                match otherTp:
                                case (otherTp: RealTypeBounds):
                                    if otherTp.hi.isBoxed or otherTp.lo.isBoxed: Some((memberTp, otherTp.unboxed))
                                    else:
                                        match otherTp.hi:
                                        case CapturingType(parent: TypeRef, refs) as hi if parent.symbol == defn.Caps_CapSet and refs.isUniversal:
                                            Some:
                                                (memberTp, otherTp.derivedTypeBounds(otherTp.lo, hi.derivedCapturingType(parent, LocalCap(Origin.OverriddenType(member)).singletonCaptureSet)))
                                        case _: `None`
                                case _: `None`
                            case _: `None`
                        else:
                            match memberTp:
                            case ExprType(memberRes) as memberTp:
                                match adaptOverridePair(member, memberRes, otherTp):
                                case Some((mres, otp)): Some((memberTp.derivedExprType(mres), otp))
                                case `None`: `None`
                            case _:
                                match otherTp:
                                case ExprType(otherRes) as otherTp:
                                    match adaptOverridePair(member, memberTp, otherRes):
                                    case Some((mtp, ores)): Some((mtp, otherTp.derivedExprType(ores)))
                                    case `None`: `None`
                                case _:
                                    expected1 =
                                        alignDependentFunction(addOuterRefs(otherTp, memberTp, tree.srcPos), memberTp.stripCapturing)

                                    actual1 =
                                        saved = curEnv
                                        try:
                                            curEnv := Env(clazz, EnvKind.NestedInOwner, clazz.useSet, outer0 = curEnv)
                                            adapted = adaptBoxed(memberTp, expected1, tree, covariant = True, alwaysConst = True)
                                            match memberTp:
                                            case (_: MethodType):
                                                # We remove the capture set resulted from box adaptation for method types,
                                                # since class methods are always treated as pure, and their captured variables
                                                # are charged to the capture set of the class (which is already done during
                                                # box adaptation).
                                                adapted.stripCapturing
                                            case _: adapted
                                        finally: curEnv := saved

                                    if (actual1 `eq` memberTp) and (expected1 `eq` otherTp): `None` else: Some((actual1, expected1))
                    end adaptOverridePair

                    override open def checkInheritedTraitParameters: Boolean = False

                    override open def additionalChecks(member: Symbol, other: Symbol)(using Context): Unit =
                        """ Check that overrides don't override a normal parameter or method with a
                            consume parameter or method
                        """
                        def checkConsume(mbr: Symbol, oth: Symbol) =
                            if mbr.isConsume and not oth.isConsume:
                                msg =
                                    if mbr.`is`(Param):
                                        i"has a consume parameter {mbr.name} but the corresponding parameter in the overridden definition is not marked consume"
                                    else: i"is a consume method, but the overridden definition is not marked consume"

                                report.error(
                                    OverrideError(msg, _self_, member, other, _self_.memberInfo(member), _self_.memberInfo(other)),
                                    if member.owner == clazz: member.srcPos else: clazz.srcPos
                                )

                        checkConsume(member, other)
                        for (params1, params2) in member.rawParamss.lazyZip(other.rawParamss):
                            for (param1, param2) in params1.lazyZip(params2): checkConsume(param1, param2)
                end OverridingPairsCheckerCC

                def traverse(t: Tree)(using Context) =
                    match t:
                    case (t: Template):
                        withCollapsedLocalCaps(checkAllOverrides(ctx.owner.asClass, OverridingPairsCheckerCC(_, _, t)))
                    case _: ()
                    traverseChildren(t)
        end checkOverrides

        private val setup: SetupAPI = thisPhase.prev.asInstanceOf[Setup]

        override open def checkUnit(unit: CompilationUnit)(using Context): Unit =
            capt.println(i"cc check {unit.source}")
            ccState.start()
            setup.setupUnit(unit.tpdTree, self)
            if ctx.settings.YccPrintSetup.value:
                echoHeader = "[[syntax tree at end of cc setup]]"
                treeString = show(unit.tpdTree)
                report.echo(s"{echoHeader}\n{treeString}\n")
            withCaptureSetsExplained:
                def iterate(): Unit =
                    super.checkUnit(unit)
                    if not ctx.reporter.errorsReported and (needAnotherRun or ccConfig.alwaysRepeatRun and ccState.iterationId == 1):
                        resetIteration()
                        ccState.nextIteration:
                            setup.setupUnit(unit.tpdTree, self)
                            capt.println(s"**** capture checking run {ccState.iterationId} started on {ctx.source}")
                            iterate()

                iterate()
                checkOverrides.traverse(unit.tpdTree)
                postCheck(unit.tpdTree)
                checkSelfTypes(unit.tpdTree)
                postCheckWF(unit.tpdTree)
                if ctx.settings.YccDebug.value: show(unit.tpdTree)  # this does not print tree, but makes its variables visible for dependency printing
        end checkUnit

        # ----- Checks to do after the rechecking traversal --------------------------

        open def checkSelfTypes(unit: tpd.Tree)(using Context): Unit =
            """ Check that self types of subclasses conform to self types of super classes.
                (See comment below how this is achieved). The check assumes that classes
                without an explicit self type have the universal capture set `{caps.any}` on the
                self type. If a class without explicit self type is not `effectivelySealed`
                it is checked that the inferred self type is universal, in order to assure
                that joint and separate compilation give the same result.
            """
            parentTrees = mutable.Map.empty[Symbol, List[Tree]]
            unit.foreachSubTree:
                case TypeDef(_, impl: Template) as cdef: parentTrees(cdef.symbol) := impl.parents
                case _: ()
            # Perform self type checking. The problem here is that `checkParents` compares a
            # self type of a subclass with the result of an asSeenFrom of the self type of the
            # superclass. That's no good. We need to constrain the original superclass self type
            # capture set, not the set mapped by asSeenFrom.
            #
            # Instead, we proceed from parent classes to child classes. For every class
            # we first check its parents, and then interpolate the self type to an
            # upper approximation that satisfies all constraints on its capture set.
            # That means all capture sets of parent self types are constants, so mapping
            # them with asSeenFrom is OK.
            while parentTrees.nonEmpty:
                roots =
                    parentTrees.keysIterator.filter: cls =>
                        not parentTrees(cls).exists(ptree => parentTrees.contains(ptree.tpe.classSymbol))

                assert(roots.nonEmpty)
                for case (root: ClassSymbol) in roots:
                    inContext(ctx.fresh.setOwner(root)):
                        checkSelfAgainstParents(root, root.baseClasses)
                        if not root.`is`(Module):
                            selfType = root.asClass.classInfo.selfType
                            interpolate(selfType, root, startingVariance = -1)
                            match selfType:
                            case CapturingType(_, refs: CaptureSet.Var) if not root.isEffectivelySealed and not refs.isUniversal and not root.matchesExplicitRefsInBaseClass(refs):
                                # Forbid inferred self types unless they are already implied by an explicit
                                # self type in a parent.
                                report.error(
                                    em"{root} needs an explicitly declared self type since its\n                        |inferred self type {selfType}\n                        |is not visible in other compilation units that define subclasses.",
                                    root.srcPos
                                )
                            case _: ()
                            capt.println(i"checked {root} with {selfType}")
                    parentTrees -= root
        end checkSelfTypes

        private def checkTypeParam(tree: Tree, paramName: TypeName, meth: Symbol)(using Context): Unit =
            """ Check ill-formed capture sets in a type parameter. We used to be able to
                push parameter refs into a capture set in type parameters that this type
                parameter can't see. We used to heal this by replacing illegal refs by their
                underlying capture sets. But now these should no longer be necessary, so
                instead of errors we use assertions.
            """
            checker =
                new TypeTraverser:
                    private var allowed: SimpleIdentitySet[TermParamRef] := SimpleIdentitySet.empty

                    private def checkCaptureSet(cs: CaptureSet): Unit =
                        for elem in cs.elems:
                            match elem:
                            case (ref: TermParamRef): assert(allowed.contains(ref))
                            case _: ()

                    def traverse(tp: Type) =
                        match tp:
                        case CapturingType(parent, refs):
                            checkCaptureSet(refs)
                            traverse(parent)
                        case defn.RefinedFunctionOf(rinfo: MethodType): traverse(rinfo)
                        case (tp: TermLambda):
                            saved = allowed
                            try:
                                tp.paramRefs.foreach(allowed += _)
                                traverseChildren(tp)
                            finally: allowed := saved
                        case _: traverseChildren(tp)

            if tree.isInstanceOf[InferredTypeTree]: checker.traverse(tree.nuType)
        end checkTypeParam

        open def checkEscapingUses()(using Context) =
            """ Check that no uses refer to Capset or terminal capabilities of parameters of enclosing
                methods or classes.
            """
            for (tree, _ as `uses`, env) in useInfos:
                seen = util.EqHashSet[Capability]()

                # The owner of the innermost environment of kind Boxed
                def boxedOwner(env: Env): Symbol =
                    if env.kind == EnvKind.Boxed: env.owner
                    else:
                        nextEnv = nextEnvToCharge(env)
                        if nextEnv != None and not nextEnv.isRoot: boxedOwner(nextEnv) else: NoSymbol

                def badUseUnlessBoxed(c: Capability, owner: Symbol) =
                    if not boxedOwner(env).isContainedIn(owner):
                        def mitigation =
                            match c:
                            case (c: TypeRef): ""
                            case (c: LocalCap): i"\nYou could try to abstract the capability in a capset variable."
                            case _: i"\nYou could try to abstract the capabilities referred to by {c} in a capset variable."

                        what =
                            match c:
                            case (_: TypeRef): i"Capture set parameter {c}"
                            case (c: LocalCap):
                                def where =
                                    match c.origin:
                                    case Origin.InDecl(sym, _): c.origin.explanation
                                    case _: i" created in {c.ccOwnerStr}{c.origin.explanation}"

                                i"Local {c}{where}"

                        report.error(em"{what} leaks into capture scope{owner.qualString("of")}.{mitigation}", tree.srcPos)

                def check(cs: CaptureSet): Unit = cs.elems.foreach(checkElem)

                def checkElem(c: Capability): Unit =
                    if not seen.contains(c):
                        seen += c
                        match c:
                        case (c: TypeRef):
                            match c.paramPathRoot:
                            case (croot: NamedType) if not c.symbol.isCapsetParam: badUseUnlessBoxed(c, croot.symbol.owner)
                            case _: ()
                        case (c: DerivedCapability): checkElem(c.underlying)
                        case (c: LocalCap):
                            match c.origin:
                            case Origin.Parameter(param) if not param.isCapsetParam: badUseUnlessBoxed(c, param.owner)
                            case Origin.InDecl(sym, _) if not sym.isCapsetParam and (sym.`is`(Param) or sym.`is`(ParamAccessor) and env.owner.isContainedIn(sym.owner)):
                                # Also covers class parameter fields, but only for uses inside the
                                # class itself. This replaces the reach-capability era check that
                                # `x*` of a field `x` may not leak into the class's capture scope.
                                # Local vals are excluded, their roots may be used within their
                                # scope (i26347).
                                badUseUnlessBoxed(c, sym.owner)
                            case _: check(c.hiddenSet)
                        case _: ()

                check(`uses`)

        open def checkStatefulInheritance(cls: ClassSymbol, parents: List[Tree])(using Context): Unit =
            """ Check all parent class constructors of classes extending Stateful
                either also extend Stateful or are read-only.

                A parent class constructor is _read-only_ if the following conditions are met
                 1. The class does not retain any exclusive capabilities from its environment.
                 2. The constructor does not take arguments that retain exclusive capabilities.
                 3. The class does not does not have fields that retain exclusive universal capabilities.
            """
            if cls.derivesFrom(defn.Caps_Stateful):
                for parent in parents:
                    if not parent.tpe.derivesFromStateful:
                        pcls = parent.nuType.classSymbol

                        parentIsExclusive =
                            if parent.isType:
                                pcls.useSet.isExclusive() or pcls.asClass.capturesImpliedByFields(parent.nuType).refs.isExclusive()
                            else: parent.nuType.captureSet.isExclusive()

                        if parentIsExclusive and pcls != defn.Caps_ExclusiveCapability:
                            parentExclusivity =
                                if pcls.derivesFromCapability: "is an exclusive capability" else: "retains exclusive capabilities"

                            report.error(
                                em"illegal inheritance: {cls} which extends `Stateful` is not allowed to also extend {pcls}\n                    |since {pcls} {parentExclusivity} but does not extend `Stateful`.",
                                parent.srcPos
                            )

        open def postCheck(unit: tpd.Tree)(using Context): Unit =
            """ Checks to run after the rechecking pass:
                 - Check that no uses refer to Capset or terminal capabilities of parameters of enclosing
                   methods or classes.
                 - Run the separation checker under language.experimental.separationChecking
                 - Check that classes extending Stateful do not extend other classes that do
                   not extend Stateful yet retain exclusive capabilities
                 - Check that arguments of TypeApplys and AppliedTypes conform to their bounds.
               Run these tests only if preceding checks are error-free.
            """
            checker =
                new TreeTraverser:
                    def traverse(tree: Tree)(using Context): Unit =
                        lctx =
                            match tree:
                            case (_: DefTree) | (_: TypeDef) if tree.symbol.exists: ctx.withOwner(tree.symbol)
                            case _: ctx

                        trace(i"post check {tree}"):
                            traverseChildren(tree)(using lctx)
                            check(tree)

                    def check(tree: Tree)(using Context) =
                        match tree:
                        case TypeApply(fun, args):
                            match fun.nuType.widen:
                            case (tl: PolyType):
                                normArgs =
                                    args.lazyZip(tl.paramInfos).map: (arg, bounds) =>
                                        arg.withType(arg.nuType.forceBoxStatus(bounds.hi.isBoxed | bounds.lo.isBoxed))

                                # TODO Do bounds still contain GlobalAny?
                                withCollapsedLocalCaps(#[ OK? We need this since bounds use GlobalAny instead of LocalCap ]# checkBounds(normArgs, tl))
                                if ccConfig.postCheckCapturesets:
                                    args.lazyZip(tl.paramNames).foreach(checkTypeParam(_, _, fun.symbol))
                            case _: ()
                        case TypeDef(_, impl: Template):
                            cls = tree.symbol.asClass
                            checkStatefulInheritance(cls, impl.parents)
                        case _: ()
            end checker

            checker.traverse(unit)(using ctx.withOwner(defn.RootClass))
            if not ctx.reporter.errorsReported:
                checkEscapingUses()
                if Feature.sepChecksEnabled:
                    for (tree, cs, env) in useInfos: usedSet(tree) := tree.markedFree ++ cs
                    ccState.inSepCheck(SepCheck(self).traverse(unit))
            if not ctx.reporter.errorsReported:
                # We dont report errors here if previous errors were reported, because other
                # errors often result in bad applied types, but flagging these bad types gives
                # often worse error messages than the original errors.
                checkAppliedTypes =
                    new TreeTraverser:
                        def traverse(t: Tree)(using Context) =
                            match t:
                            case (tree: InferredTypeTree): ()
                            case (tree: New): ()
                            case (tree: TypeTree): withCollapsedLocalCaps(checkAppliedTypesIn(tree.withType(tree.nuType)))
                            case _: traverseChildren(t)

                checkAppliedTypes.traverse(unit)
        end postCheck

        open def postCheckWF(unit: tpd.Tree)(using Context): Unit =
            """ Perform the following kinds of checks:
                 - Check all explicitly written capturing types for well-formedness using `checkWellFormedPost`.
                 - Check that publicly visible inferred types correspond to the type
                   they have without capture checking.
            """
            for chk in todoAtPostCheck: chk()
            setup.postCheck()
    end CaptureChecker
end CheckCaptures
