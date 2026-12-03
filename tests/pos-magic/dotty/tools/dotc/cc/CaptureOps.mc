# package dotty.tools
# package dotc
# package cc
from .Capability import Capabilities
from .core import *
from .Types import *
from .Symbols import *
from .Contexts import *
from .Annotations import *
from .Flags import *
from .Names import Name, TermName
from .ast import tpd, untpd
from .Decorators import *
from .NameOps import *
from .config.Printers import capt
from .util.Property import Key
from .tpd import *
from .Annotations import Annotation
from .CaptureSet import VarState
from .Capabilities import *
from .Mutability import isStatefulType
from .StdNames import nme, tpnme
from .config import Feature
from .NameKinds import TryOwnerName, DefaultGetterName
from .TypeOps import AsSeenFromMap
from .typer.ProtoTypes import WildcardSelectionProto
from scala.collection import mutable

def isCaptureChecking(using Context): Boolean =
    """ Are we at checkCaptures phase?"""
    ctx.phaseId == Phases.checkCapturesPhaseId

def isCaptureCheckingOrSetup(using Context): Boolean =
    """ Are we in the CheckCaptures or Setup phase?"""
    ccId = Phases.checkCapturesPhaseId
    ctxId = ctx.phaseId
    ctxId == ccId or ctxId == ccId - 1 and ccState.iterationId > 0

# Note: just checking phase id is not enough since Setup would
# also be the phase after pattern matcher.

def depFun(args: List[Type], resultType: Type, isContextual: Boolean, paramNames: List[TermName] = Nil)(using Context): Type =
    """ A dependent function type with given arguments and result type
        TODO Move somewhere else where we treat all function type related ops together.
    """
    make = MethodType.companion(isContextual = isContextual)

    mt =
        if paramNames.length == args.length: make(paramNames, args, resultType) else: make(args, resultType)

    mt.toFunctionType(alwaysDependent = True)

open class IllegalCaptureRef(tpe: Type)(using Context) extends Exception(tpe.show)
""" An exception thrown if a @retains argument is not syntactically a Capability"""

def ccState(using Context): CCState =
    """ The currently valid CCState"""
    Phases.checkCapturesPhase.asInstanceOf[CheckCaptures].ccState1

extension (tree: Tree):
    def retainedSet(using Context): Type =
        """ The type representing the capture set of @retains, @retainsCap or @retainsByName
            annotation tree (represented as an Apply node).
        """
        match tree:
        case Apply(TypeApply(_, refs :: Nil), _): refs.tpe
        case _: if tree.symbol.maybeOwner == defn.RetainsCapAnnot: defn.Caps_any.termRef else: NoType

    def adaptCapSet(to: Type)(using Context): Tree =
        """ If `to` is a capture set type, and self is not, convert self to CapSet^self"""
        match tree:
        case NamedArg(name, tpt): cpy.NamedArg(tree)(name, tpt.adaptCapSet(to))
        case _:
            if tree.tpe.isCaptureRefs and to.bounds.hi.derivesFromCapSet:
                TypeTree(AnnotatedType(defn.Caps_CapSet.typeRef, RetainingAnnotation(defn.RetainsAnnot, tree.tpe))).withSpan:
                    tree.span
            else: tree

extension (tp: Type):
    def toCapability(using Context): Capability =
        match tp:
        case ReadOnlyCapability(tp1): tp1.toCapability.readOnly
        case OnlyCapability(tp1, cls): tp1.toCapability.restrict(cls)
        case ExceptCapability(tp1, cls): tp1.toCapability.exclude(cls)
        case (ref: TermRef) if ref.isCapsAnyRef: GlobalAny
        case (ref: TermRef) if ref.isCapsFreshRef: GlobalFresh
        case (ref: Capability) if ref.isTrackableRef: ref
        case (ref: TermRef) if ref.isLocalMutable: ref.mapLocalMutable
        case _:
            # if this was compiled from cc syntax, problem should have been reported at Typer
            raise IllegalCaptureRef(tp)

    def retainedElementsRaw(using Context): List[Type] =
        """ A list of raw elements of a retained set.
            This will not crash even if it contains a non-wellformed Capability.
        """
        match tp:
        case OrType(tp1, tp2): tp1.retainedElementsRaw ++ tp2.retainedElementsRaw
        case AnnotatedType(tp1, ann: RetainingAnnotation) if tp1.derivesFromCapSet:
            ann.retainedType.retainedElementsRaw
        case tp:
            match tp.dealiasKeepAnnots:
            case (tp: TypeRef) if tp.symbol == defn.Caps_CapSet:
                # This can happen in cases where we try to type an eta expansion `$x => f($x)`
                # from a polymorphic target type using capture sets. In that case the parameter type
                # of $x is not treated as inferred and is approximated to CapSet. An example is
                # capset-problem.scala. We handle these cases by appromxating to the empty set.
                Nil
            case _:
                # Nothing is a special type to represent the empty set
                if tp.isNothingType: Nil else: tp :: Nil  # should be checked by wellformedness

    def retainedElements(using Context): List[Capability] =
        """ A list of capabilities of a retained set."""
        retainedElementsRaw.flatMap: elem =>
            match elem:
            case CapturingType(parent, refs) if parent.derivesFromCapSet: refs.elems.toList
            case ExceptCapability(_, cls) if cls.isTopClassifier: Nil  # empty projection
            case _: elem.toCapability :: Nil

    def isTrackableRef(using Context): Boolean =
        """ Is this type a Capability that can be tracked?
            This is true for
              - all ThisTypes and all TermParamRefs,
              - stable TermRefs with NoPrefix or ThisTypes as prefixes,
              - TypeRefs with CapSet bounds
        """
        match tp:
        case (_: (ThisType | TermParamRef)): True
        case (tp: TermRef):  # might happen during construction of lambdas with annotations on parameters
            not tp.underlying.exists
            or ((tp.prefix `eq` NoPrefix) or tp.symbol.isField and tp.prefix.isPrefixOfTrackableRef) and not tp.symbol.isOneOf(UnstableValueFlags)
        case (tp: TypeRef): tp.symbol.isType and tp.derivesFromCapSet
        case (tp: TypeParamRef): not tp.underlying.exists or tp.derivesFromCapSet  # might happen during construction of lambdas
        case _: False

    private def isPrefixOfTrackableRef(using Context): Boolean = isTrackableRef or tp.refersToPackage

    def captureSet(using Context): CaptureSet =
        """ The capture set of a type. This is:
             - For object capabilities: The singleton capture set consisting of
               just the reference, provided the underlying capture set of their info is not empty.
             - For other capabilities: The capture set of their info
             - For all other types: The result of CaptureSet.ofType
        """
        match tp:
        case (tp: CoreCapability) if tp.isTrackableRef:
            cs = tp.captureSetOfInfo
            if cs.isAlwaysEmpty: cs else: tp.singletonCaptureSet
        case (tp: ObjectCapability): tp.captureSetOfInfo
        case _: CaptureSet.ofType(tp, followResult = False)

    def computeDeepCaptureSet(includeTypevars: Boolean, includeBoxed: Boolean = True)(using Context): CaptureSet =
        """ Compute a captureset by traversing parts of this type. This is by default the union of all
            covariant capture sets embedded in the widened type, as computed by
            `CaptureSet.ofTypeDeeply`.
            @param includeTypevars  if true, return a new LocalCap for every type parameter
                                    or abstract type with an Any upper bound. Types with
                                    defined upper bound are always mapped to the dcs of their bound
            @param includeBoxed     if true, include capture sets found in boxed parts of this type
        """
        tp.captureSet ++ CaptureSet.ofTypeDeeply(tp.widen.stripOneCapturing, includeTypevars, includeBoxed)

    def deepCaptureSet(using Context): CaptureSet =
        """ The deep capture set of a type. This is by default the union of all
            covariant capture sets embedded in the widened type, as computed by
            `CaptureSet.ofTypeDeeply`.
        """
        computeDeepCaptureSet(includeTypevars = False)

    def spanCaptureSet(using Context): CaptureSet =
        """ The span capture set of a type. This is analogous to deepCaptureSet but ignoring
            capture sets in boxed parts.
        """
        computeDeepCaptureSet(includeTypevars = False, includeBoxed = False)

    def capturing(ref: Capability)(using Context): Type =
        """ A type capturing `ref`"""
        if tp.captureSet.accountsFor(ref): tp else: CapturingType(tp, ref.singletonCaptureSet)

    def capturing(cs: CaptureSet)(using Context): Type =
        """ A type capturing the capture set `cs`. If this type is already a capturing type
            the two capture sets are combined.
        """
        if (cs.isAlwaysEmpty and not tp.isAny or cs.isConst and cs.subCaptures(tp.captureSet, VarState.Separate)) and not cs.keepAlways:
            tp
        else:
            match tp:
            case CapturingType(parent, cs1): parent.capturing(cs1 ++ cs)
            case _: CapturingType(tp, cs)

    def derivedCapturingType(parent: Type, refs: CaptureSet)(using Context): Type =
        """ @pre `tp` is a CapturingType"""
        match tp:
        case CapturingType(p, r) as tp:
            if (parent `eq` p) and (refs `eq` r): tp else: CapturingType(parent, refs, tp.isBoxed)

    def boxed(using Context): Type =
        """ If this is a unboxed capturing type with nonempty capture set, its boxed version.
            Or, if type is a TypeBounds of capturing types, the version where the bounds are boxed.
            The identity for all other types.
        """
        match tp.dealias:
        case CapturingType(parent, refs) as tp if not tp.isBoxed and not refs.isAlwaysEmpty:
            match tp.annot:
            case (ann: CaptureAnnotation) if not parent.derivesFromCapSet: AnnotatedType(parent, ann.boxedAnnot)
            case ann: tp
        case (tp: RealTypeBounds): tp.derivedTypeBounds(tp.lo.boxed, tp.hi.boxed)
        case _: tp

    def unboxed(using Context): Type =
        """ If this is a unboxed capturing type with nonempty capture set, its boxed version.
            Or, if type is a TypeBounds of capturing types, the version where the bounds are boxed.
            The identity for all other types.
        """
        match tp.dealias:
        case CapturingType(parent, refs) as tp if tp.isBoxed and not refs.isAlwaysEmpty:
            CapturingType(parent, refs)
        case (tp: RealTypeBounds): tp.derivedTypeBounds(tp.lo.unboxed, tp.hi.unboxed)
        case _: tp

    def boxDeeply(using Context): Type =
        """ If `tp` is an unboxed capturing type or a function returning an unboxed capturing type,
            convert it to be boxed.
        """
        def recur(tp: Type): Type =
            match tp.dealiasKeepAnnotsAndOpaques:
            case CapturingType(parent, refs) as tp: if tp.isBoxed or parent.derivesFromCapSet: tp else: tp.boxed
            case AnnotatedType(parent, ann: RetainingAnnotation) as tp if not parent.derivesFromCapSet:
                assert(ann.isStrict)
                CapturingType(parent, ann.toCaptureSet, boxed = True)
            case AnnotatedType(parent, ann) as tp: tp.derivedAnnotatedType(parent.boxDeeply, ann)
            case (tp: (Capability & SingletonType)) if tp.isTrackableRef and not tp.isAlwaysPure:
                recur(CapturingType(tp, CaptureSet(tp)))
            case AppliedType(tycon, args) as tp1 if defn.isNonRefinedFunction(tp1):
                res = args.last
                boxedRes = recur(res)
                if boxedRes `eq` res: tp else: tp1.derivedAppliedType(tycon, args.init :+ boxedRes)
            case defn.RefinedFunctionOf(rinfo: MethodType) as tp1:
                boxedRinfo = recur(rinfo)
                if boxedRinfo `eq` rinfo: tp else: boxedRinfo.toFunctionType(alwaysDependent = True)
            case (tp1: MethodOrPoly):
                res = tp1.resType
                boxedRes = recur(res)
                if boxedRes `eq` res: tp else: tp1.derivedLambdaType(resType = boxedRes)
            case _: tp

        match tp:
        case (tp: MethodOrPoly): tp  # don't box results of methods outside refinements
        case _: recur(tp)

    def isBoxed(using Context): Boolean =
        """ Is this type boxed (i.e its outmost capturing type is boxed,
            skipping any capturing types with empty capsets)?
        """
        match tp:
        case CapturingType(parent, refs) as tp:
            match tp.annot:
            case (annot: CaptureAnnotation): annot.boxed and (not refs.isAlwaysEmpty or parent.isBoxed)
            case _: False
        case (tp: TypeRef) if tp.symbol.isAbstractOrParamType: False
        case (tp: TypeProxy): tp.superType.isBoxed
        case (tp: AndType): tp.tp1.isBoxed and tp.tp2.isBoxed
        case (tp: OrType): tp.tp1.isBoxed or tp.tp2.isBoxed
        case _: False

    def boxedCaptureSet(using Context): CaptureSet =
        """ The capture set consisting of all top-level captures of `tp` that appear under a box.
            Unlike for `boxed` this also considers parents of capture types, unions and
            intersections, and type proxies other than abstract types.
        """
        def getBoxed(tp: Type, pre: Type): CaptureSet =
            match tp:
            case CapturingType(parent, refs) as tp:
                pcs = getBoxed(parent, pre)
                if not tp.isBoxed: pcs else: pcs ++ refs
            case (ref: Capability) if ref.isTracked and not pre.exists: getBoxed(ref, ref)
            case (tp: TypeRef) if tp.symbol.isAbstractOrParamType: CaptureSet.empty
            case (tp: TypeProxy): getBoxed(tp.superType, pre)
            case (tp: AndType): getBoxed(tp.tp1, pre) ** getBoxed(tp.tp2, pre)
            case (tp: OrType): getBoxed(tp.tp1, pre) ++ getBoxed(tp.tp2, pre)
            case _: CaptureSet.empty

        getBoxed(tp, NoType)

    def hasBoxedCapset(using Context): Boolean =
        """ Is the boxedCaptureSet of this type nonempty?
            Unlike for `isBoxed` that also includes types with a boxed
            capset wrapped in an unboxed capturing type.
        """
        match tp:
        case CapturingType(parent, refs) as tp:
            tp.isBoxed and not refs.isAlwaysEmpty or parent.hasBoxedCapset
        case (tp: TypeRef) if tp.symbol.isAbstractOrParamType: False
        case (tp: TypeProxy): tp.superType.hasBoxedCapset
        case (tp: AndType): tp.tp1.hasBoxedCapset and tp.tp2.hasBoxedCapset
        case (tp: OrType): tp.tp1.hasBoxedCapset or tp.tp2.hasBoxedCapset
        case _: False

    def isBoxCompatibleWith(tp2: Type)(using Context): Boolean =
        """ Is the box status of `tp` and `tp2` compatible? I.e. they are
            both boxed, or both unboxed, or one of them has an empty capture set.
        """
        isBoxed == tp2.isBoxed or tp.captureSet.isAlwaysEmpty or tp2.captureSet.isAlwaysEmpty

    def forceBoxStatus(boxed: Boolean)(using Context): Type =
        """ If this type is a capturing type, the version with boxed statues as given by `boxed`.
            If it is a TermRef of a capturing type, and the box status flips, widen to a capturing
            type that captures the TermRef.
        """
        match tp.widenDealias:
        case CapturingType(parent, refs) as tp if tp.isBoxed != boxed:
            refs1 =
                match tp:
                case (ref: Capability) if ref.isTracked or ref.isInstanceOf[DerivedCapability]:
                    ref.singletonCaptureSet
                case _: refs

            CapturingType(parent, refs1, boxed)
        case _: tp

    def stripCapturing(using Context): Type =
        """ Map capturing type to their parents. Capturing types accessible
            via dealising are also stripped.
        """
        match tp.dealiasKeepAnnots:
        case CapturingType(parent, _) as tp: parent.stripCapturing
        case AnnotatedType(parent, annot) as atd: atd.derivedAnnotatedType(parent.stripCapturing, annot)
        case _: tp

    def stripOneCapturing(using Context): Type =
        """ Strip capture set of type, leaving possible boxed nested capture sets in place."""
        match tp.dealiasKeepAnnots:
        case CapturingType(parent, _) as tp:
            if parent.isBoxed and not tp.isBoxed: parent else: parent.stripOneCapturing
        case AnnotatedType(parent, annot) as atd: atd.derivedAnnotatedType(parent.stripOneCapturing, annot)
        case _: tp

    def isAlwaysPure(using Context): Boolean =
        """ Is type known to be always pure by its class structure?
            In that case, adding a capture set to it would not make sense.
        """
        match tp.dealias:
        case (tp: (TypeRef | AppliedType)):
            sym = tp.typeSymbol
            if sym.isClass: sym.isPureClass else: not tp.superType.isAny and tp.superType.isAlwaysPure
        case (tp: TypeProxy): not tp.superType.isAny and tp.superType.isAlwaysPure
        case (tp: AndType): tp.tp1.isAlwaysPure or tp.tp2.isAlwaysPure
        case (tp: OrType): tp.tp1.isAlwaysPure and tp.tp2.isAlwaysPure
        case _: False

    def isCapsAnyRef(using Context): Boolean =
        """ Is this a reference to caps.any? Note this is _not_ the GlobalAny capability."""
        match tp:
        case (tp: TermRef): tp.name == nme.any and tp.symbol == defn.Caps_any
        case _: False

    def isCapsFreshRef(using Context): Boolean =
        """ Is this a reference to caps.any? Note this is _not_ the GlobalFresh capability."""
        match tp:
        case (tp: TermRef): tp.name == nme.fresh and tp.symbol == defn.Caps_fresh
        case _: False

    def isAliasFun(using Context): Boolean =
        """ Knowing that `tp` is a function type, is it an alias to a function other
            than `=>`?
        """
        match tp:
        case AppliedType(tycon, _): not defn.isFunctionSymbol(tycon.typeSymbol)
        case _: False

    def derivesFromCapTraitDeeply(cls: ClassSymbol)(using Context): Boolean =
        """ Tests whether all CapturingType parts of the type that are traversed for
            dcs computation satisfy at least one of two conditions:
             1. They decorate classes that extend the given capability class `cls`, or
             2. Their capture set is constant and consists only of capabilities
                the derive from `cls` in the sense of `derivesFromCapTrait`.
        """
        accumulate =
            new DeepTypeAccumulator[Boolean]:
                def capturingCase(acc: Boolean, parent: Type, refs: CaptureSet, boxed: Boolean) =
                    self(acc, parent)
                    and (parent.derivesFromCapTrait(cls) or refs.isConst and refs.elems.forall(_.derivesFromCapTrait(cls)))

                def abstractTypeCase(acc: Boolean, t: TypeRef, upperBound: Type) = self(acc, upperBound)

        accumulate(True, tp)

    def derivesFromCapTrait(cls: ClassSymbol)(using Context): Boolean =
        """ Tests whether the type derives from capability class `cls`."""
        match tp.dealiasKeepAnnots:
        case (tp: (TypeRef | AppliedType)):
            sym = tp.typeSymbol
            if sym.isClass: (if sym.isArrayUnderStrictMut: defn.Caps_Mutable else: sym).derivesFrom(cls)
            else: tp.superType.derivesFromCapTrait(cls)
        case (tp: (TypeProxy & ValueType)): tp.superType.derivesFromCapTrait(cls)
        case (tp: AndType): tp.tp1.derivesFromCapTrait(cls) or tp.tp2.derivesFromCapTrait(cls)
        case (tp: OrType): tp.tp1.derivesFromCapTrait(cls) and tp.tp2.derivesFromCapTrait(cls)
        case _: False

    def derivesFromStateful(using Context): Boolean = derivesFromCapTrait(defn.Caps_Stateful)
    def derivesFromCapability(using Context): Boolean = derivesFromCapTrait(defn.Caps_Capability)
    def derivesFromCapSet(using Context) = tp.derivesFrom(defn.Caps_CapSet)

    def isCaptureRefs(using Context): Boolean =
        """ Is this type a reference `x.type` or `this.type`, possibly annotated,
            or a union of such references? Such types are converted to `CapSet^{...}`
            when passed as arguments to type parameters bounded by `CapSet`.
        """
        match tp:
        case (tp: OrType): tp.tp1.isCaptureRefs and tp.tp2.isCaptureRefs
        case (tp: AnnotatedType): tp.parent.isCaptureRefs
        case (_: (TermRef | ThisType)): True
        case _: False

    def isArrayUnderStrictMut(using Context): Boolean = tp.classSymbol.isArrayUnderStrictMut

    def dropAllRetains(using Context): Type =  # TODO we should drop retains from inferred types before unpickling
        """ Drop @retains annotations everywhere"""
        tm =
            new TypeMap:
                def apply(t: Type) =
                    match t:
                    case AnnotatedType(parent, annot) if annot.symbol.isRetains: apply(parent)
                    case _: mapOver(t)

        tm(tp)

    private def containsGlobal(c: GlobalCap, directly: Boolean)(using Context): Boolean =
        search =
            new TypeAccumulator[Boolean]:
                def apply(x: Boolean, t: Type) =
                    if x: True
                    else if variance <= 0: False
                    else if directly and defn.isFunctionSymbol(t.typeSymbol): False
                    else:
                        match t:
                        case CapturingType.OrRetains(_, refs) if refs.elems.exists(_.core == c): True
                        case AnnotatedType(parent, ann) as t:
                            # Don't traverse annotations, which includes capture sets
                            self(x, parent)
                        case _: foldOver(x, t)

        search(False, tp)

    def containsGlobalAny(using Context): Boolean =
        """ Does this type contain no-flip covariant occurrences of `any`?"""
        containsGlobal(GlobalAny, directly = False)

    def containsGlobalFreshDirectly(using Context): Boolean =
        """ Does `tp` contain contain no-flip covariant occurrences of `fresh` directly,
            which are not in the result of some function type?
        """
        containsGlobal(GlobalFresh, directly = True)

    def refinedOverride(name: Name, rinfo: Type)(using Context): Type =
        RefinedType.precise(tp, name, rinfo)

    def derivedFunctionOrMethod(argTypes: List[Type], resType: Type)(using Context): Type =
        """ If `tp` is a function or method, a type of the same kind with the given
            argument and result types.
        """
        match tp:
        case AppliedType(tycon, args) as tp if defn.isNonRefinedFunction(tp):
            args1 = argTypes :+ resType
            if args.corresponds(args1)(_ `eq` _): tp else: tp.derivedAppliedType(tycon, args1)
        case defn.RefinedFunctionOf(rinfo) as tp:
            rinfo1 = rinfo.derivedFunctionOrMethod(argTypes, resType)
            if rinfo1 `eq` rinfo: tp
            else if rinfo1.isInstanceOf[PolyType]: tp.derivedRefinedType(refinedInfo = rinfo1)
            else: rinfo1.toFunctionType(alwaysDependent = True)
        case (tp: MethodType): tp.derivedLambdaType(paramInfos = argTypes, resType = resType)
        case (tp: PolyType):
            assert(argTypes.forall(_.isInstanceOf[TypeBounds]))
            tp.derivedLambdaType(paramInfos = argTypes.asInstanceOf[List[TypeBounds]], resType = resType)
        case _: tp

    def inheritedClassifier(using Context): ClassSymbol =
        if tp.isArrayUnderStrictMut: defn.Caps_Unscoped
        else: tp.classSymbols.map(_.classifier).foldLeft(defn.AnyClass)(leastClassifier)

    def embeddedLocalCaps(using Context): List[Capability] =
        """ The classifiers of all terminal capabilities in the span capture set of `tp`"""
        tp.spanCaptureSet.elems.filter(_.core.isInstanceOf[LocalCap]).toList

    def impliedCaptures(clsfier: Symbol, contributing: List[Symbol], readOnly: => Boolean)(using Context): CaptureSet =
        """ If classifier `clsfier` exists: A localCap instance with this classifier,
            possibly wrapped in a readOnly.
        """
        match clsfier:
        case (clsfier: ClassSymbol):
            lcap = LocalCap(Origin.NewInstance(tp, contributing))
            if not clsfier.isTopClassifier: lcap.hiddenSet.adoptClassifier(clsfier)
            (if readOnly: lcap.readOnly else: lcap).singletonCaptureSet
        case _: CaptureSet.empty

    def hasCapInResult(using Context): Boolean =
        """ Does this (methodic) type have `any` in the span capture set of its
            result type?
        """
        tp.asInstanceOf[MethodOrPoly].resType.spanCaptureSet.containsGlobalOrLocalCap

    def impliedLambdaCaptures(using Context): CaptureSet =
        """ The implied captures of a lambda that come from its result type.
            This is the set that needs to be added to a lambda type to ensure
            monotonicity of function types.
        """
        match tp:
        case (tp: PolyType): tp.resType.impliedLambdaCaptures
        case (tp: MethodicType):
            localCaps = tp.resType.embeddedLocalCaps

            impliedClr =
                localCaps.map(_.classifier).collect:
                    case (cl: ClassSymbol): cl
                .commonAncestor

            tp.impliedCaptures(impliedClr, Nil, localCaps.forall(_.isReadOnly)).showing(
                i"implied lambda captures of {tp} = {result}",
                capt
            )
        case RefinedType(_, rname, rinfo) if rname == nme.apply: rinfo.impliedLambdaCaptures
        case CapturingType(parent, _): parent.impliedLambdaCaptures
        case _: CaptureSet.empty

extension (tp: MethodOrPoly):
    def marksExistentialScope(using Context): Boolean =
        """ A method marks an existential scope unless it is the prefix of a curried method"""
        not tp.resType.isInstanceOf[MethodOrPoly]

extension (ref: TermRef | ThisType):
    def mapLocalMutable(using Context): TermRef | ThisType =
        """ Map a local mutable var to its mirror"""
        match ref:
        case (ref: TermRef) if ref.isLocalMutable: ref.symbol.varMirror.termRef
        case _: ref

extension (cls: ClassSymbol):
    def pureBaseClass(using Context): Option[Symbol] =
        cls.baseClasses.find: bc =>
            defn.pureBaseClasses.contains(bc) or bc.`is`(CaptureChecked) and bc.givenSelfType.dealiasKeepAnnots.matchWith:
                case CapturingType.OrRetains(_, refs): refs.isAlwaysEmpty
                # unless a self type is explicitly given, we can't tell
                # and err on the side of impure.
                case selfType: isCaptureChecking and selfType.exists and selfType.captureSet.isAlwaysEmpty  # At Setup we have not processed self types yet, so

    def baseClassHasExplicitNonUniversalSelfType(using Context): Boolean =
        cls.baseClasses.exists: bc =>
            bc.`is`(CaptureChecked) and bc.givenSelfType.exists and not bc.givenSelfType.captureSet.isUniversal

    def matchesExplicitRefsInBaseClass(refs: CaptureSet)(using Context): Boolean =
        cls.baseClasses.tail.exists: bc =>
            selfType = bc.givenSelfType
            bc.`is`(CaptureChecked) and selfType.exists and selfType.captureSet.elems == refs.elems

    def isClassifiedCapabilityClass(using Context): Boolean =
        cls.derivesFromCapability and cls.parentSyms.contains(defn.Caps_Classifier)

    def isTopClassifier(using Context): Boolean =
        """ `Any`, the top of the classifier tree: not a classifier class, but accepted as a
            projection argument (`only[Any]` = identity, `except[Any]` = empty).
        """
        cls == defn.AnyClass

    def classifier(using Context): ClassSymbol =
        if cls.derivesFromCapability:
            if cls.isArrayUnderStrictMut: defn.Caps_Unscoped
            else:
                cls.baseClasses.filter(_.parentSyms.contains(defn.Caps_Classifier)).foldLeft(defn.AnyClass):
                    leastClassifier
        else: defn.AnyClass

    def capturesImpliedByFields(core: Type)(using Context): (refs: CaptureSet, fields: List[Symbol]) =
        """ The additional capture set implied by the capture sets of its fields. This
            is either empty or, if some fields have a terminal capability in their span
            capture sets, it consists of a single LocalCap that subsumes all these terminal
            capabilities. Class parameters are not counted. If the type extends Separate,
            we add a LocalCap in any case -- this is because we can currently hide
            mutability in array vals if separation checking is off, an example is
            neg-customargs/captures/matrix.scala.
            @return  the implied capture set, and the list of fields contributing to it
        """
        def knownFields(cls: ClassSymbol) =  # pick fields with explicit types for classes in this compilation unit
            ccState.fieldsWithExplicitTypes.getOrElse(cls, cls.info.decls.toList)
        # pick all symbols in class scope for other classes

        def impliedClassifier(cls: Symbol): Symbol =
            """ The implied classifier of the LocalCap of the class instance, derived from
                  - the classifiers of the LocalCaps in the span capture sets of all fields
                  - the implied classifiers of the parent classes
                  - if `cls` is a stateful class, the classifier of `cls` itself
                @return The implied classidier, or NoSymbol is there is no LocalCap
                        to be generated for the instance.
            """
            match cls:
            case (cls: ClassSymbol):
                fieldClassifiers = knownFields(cls).flatMap(classifiersOfLocalCapsInInfo)

                parentClassifiers =
                    cls.parentSyms.map(impliedClassifier).collect:
                        case (cl: ClassSymbol): cl

                stateClassifiers = if cls.typeRef.isStatefulType(varsOnly = True): cls.classifier :: Nil else: Nil
                (fieldClassifiers ++ parentClassifiers ++ stateClassifiers).commonAncestor
            case _: NoSymbol

        def contributingFields(cls: Symbol): List[Symbol] =
            match cls:
            case (cls: ClassSymbol):
                var ownFields := knownFields(cls).filter(memberCaps(_).nonEmpty)
                parentFields = cls.parentSyms.flatMap(contributingFields)
                ownFields ++ parentFields
            case _: Nil

        impliedClr = impliedClassifier(cls)
        contributing = contributingFields(cls)
        def readOnly = not cls.typeRef.isStatefulType() and contributing.forall(allLocalCapsInTypeAreRO)
        impliedSet = core.impliedCaptures(impliedClr, contributing, readOnly)
        (impliedSet, contributing)

    def creationCapset(using Context)(core: Type = cls.appliedRef): CaptureSet =
        if cls.derivesFromCapability: LocalCap(Origin.NewInstance(core, Nil)).singletonCaptureSet
        else: cls.capturesImpliedByFields(core).refs

    def mapClassCaptures(core: Type, locals: CaptureSet)(using Context): CaptureSet =
        """ Map locals set with an as-seen-from relative to the prefix path of the created class
            reference `core` if that prefix is non-trivial.
        """
        if cls.isStatic or cls.owner.isTerm: locals
        else:
            match core:
            case (core: MethodType): mapClassCaptures(core.resType, locals)
            case _:
                match core.underlyingClassRef(refinementOK = True):
                case TypeRef(prefix: ThisType, _) if prefix.cls == cls: locals
                case TypeRef(prefix, _): locals.map(AsSeenFromMap(prefix, cls.owner))
                case _: locals

    def refiningGetterNamed(name: Name)(using Context): Symbol =
        cls.info.decls.lookup(name).suchThat(_.isRefiningParamAccessor).symbol

    def consumeGetterNamed(name: Name)(using Context): Symbol =
        cls.info.decls.lookup(name).suchThat(sym => sym.`is`(ParamAccessor) and sym.isConsume).symbol

extension (sym: Symbol):
    private def inScalaAnnotation(using Context): Boolean =
        sym.maybeOwner.name == tpnme.annotation and sym.owner.owner == defn.ScalaPackageClass

    def isRetains(using Context): Boolean =
        """ Is this symbol one of `retains` or `retainsCap`?
            Try to avoid cycles by not forcing definition symbols except scala package.
        """
        (sym.name == tpnme.retains or sym.name == tpnme.retainsCap) and inScalaAnnotation

    def isRetainsLike(using Context): Boolean =
        """ Is this symbol one of `retains`, `retainsCap`, or`retainsByName`?
            Try to avoid cycles by not forcing definition symbols except scala package.
        """
        (sym.name == tpnme.retains or sym.name == tpnme.retainsCap or sym.name == tpnme.retainsByName)
        and inScalaAnnotation

    def isPureClass(using Context): Boolean =
        """ A class is pure if:
             - one its base types has an explicitly declared self type with an empty capture set
             - or it is a value class
             - or it is an exception
             - or it is one of Nothing, Null, or String
            Arrays are not pure under strict mutability even though their self type is declared pure
            in Arrays.scala.
        """
        match sym:
        case (cls: ClassSymbol):
            (cls.pureBaseClass.isDefined or defn.pureSimpleClasses.contains(cls))
            and not cls.isArrayUnderStrictMut
        case _: False

    def allowsRootCapture(using Context): Boolean =
        """ Does this symbol allow results carrying the universal capability?
            Currently this is true only for function type applies (since their
            results are unboxed) and `caps.{$internal,unsafe}.erasedValue` since
            these function are magic in that they allow to conjure global capabilies from nothing.
            But it could be generalized to other functions that so that they can take capability
            classes as arguments.
        """
        defn.capsErasedValueMethods.contains(sym) or defn.isFunctionClass(sym.maybeOwner)

    def unboxesResult(using Context): Boolean =
        """ When applying `sym`, would the result type be unboxed?
            This is the case if the result type contains a top-level reference to an enclosing
            class or method type parameter and the method does not allow root capture.
            If the type parameter is instantiated to a boxed type, that type would
            have to be unboxed in the method's result.
        """
        def containsEnclTypeParam(tp: Type): Boolean =
            match tp.strippedDealias:
            case TypeRef(pre: ThisType, _) as tp: tp.symbol.`is`(Param)
            case (tp: TypeParamRef): True
            case (tp: AndOrType): containsEnclTypeParam(tp.tp1) or containsEnclTypeParam(tp.tp2)
            case (tp: RefinedType): containsEnclTypeParam(tp.parent) or containsEnclTypeParam(tp.refinedInfo)
            case _: False

        containsEnclTypeParam(sym.info.finalResultType) and not sym.allowsRootCapture and not defn.isPolymorphicAfterErasure(sym)
        and not defn.isTypeTestOrCast(sym)

    def isRefiningParamAccessor(using Context): Boolean =
        """ It's a parameter accessor for a parameter that that is not annotated
            @constructorOnly or @uncheckedCaptures and that is not a consume parameter.
        """
        sym.`is`(ParamAccessor) and:
            param = sym.owner.primaryConstructor.paramNamed(sym.name)
            not param.hasAnnotation(defn.ConstructorOnlyAnnot) and not param.hasAnnotation(defn.UntrackedCapturesAnnot)
            and not param.hasAnnotation(defn.ConsumeAnnot)

    def isTrackedParamAccessor(using Context): Boolean =
        """ It's a parameter accessor that is tracked for capture checking. Excluded are
            accessors for parameters annotated with constructorOnly or @uncheckedCaptures.
        """
        sym.`is`(ParamAccessor) and:
            param = sym.owner.primaryConstructor.paramNamed(sym.name)
            not param.hasAnnotation(defn.ConstructorOnlyAnnot)
            and not param.hasAnnotation(defn.UntrackedCapturesAnnot)

    def hasTrackedParts(using Context): Boolean = not CaptureSet.ofTypeDeeply(sym.info).isAlwaysEmpty

    def isCapsetParam(using Context): Boolean =
        """ `sym` is a capset parameter"""
        sym.`is`(TypeParam) and sym.info.derivesFromCapSet

    def isConsume(using Context): Boolean =
        """ `sym` or its info is annotated with `@consume`."""
        sym.hasAnnotation(defn.ConsumeAnnot) or sym.info.hasAnnotation(defn.ConsumeAnnot)

    def qualString(prefix: String)(using Context): String =
        if not sym.exists: "" else: i" {prefix} {sym.ownerString}"

    def ownerString(using Context): String =
        if not sym.exists: ""
        else if sym.isAnonymousFunction: i"an enclosing function"
        else if sym.name.`is`(TryOwnerName): i"an enclosing try expression"
        else: sym.show

    def isArrayUnderStrictMut(using Context): Boolean =
        sym == defn.ArrayClass and ccConfig.strictMutability

    def derivesFromCapability(using Context): Boolean =
        sym.derivesFrom(defn.Caps_Capability) or sym.isArrayUnderStrictMut

    def isDisallowedInCapset(using Context): Boolean =
        sym.isOneOf(if ccConfig.strictMutability: Method else: UnstableValueFlags)

    def isScalaDocSnippet(using Context): Boolean =
        sym.`is`(ModuleClass) and (sym.sourceModule.name == nme.Snippet) and sym.owner.`is`(Package)
        and sym.owner.name.toString.contains("snippet")

    # We make an exception for symbols in the empty package unless they are
    # compiled in safe mode or wrapped in @assumeSafe. These could theoretically
    # be accessed from other files in the empty package, but usually it would
    # be too annoying to require explicit types. @assumeSafe symbols are not exempt,
    # since for them precise recording of capabilities is essential.
    def isExemptFromExplicitChecks(using Context): Boolean =
        """ Is symbol exempt from checking that its type or uses clause must
            be given explicitly? This is the case for symbols that are not
            visible outside the compilation unit where they are defined,
            and also for two pragmatic exemptions, explained below.
        """
        sym.isLocalToCompilationUnit or sym.isScalaDocSnippet or sym.name.isReplWrapperName or sym.isConstructor and sym.owner.name.isReplWrapperName or ctx.owner.enclosingPackageClass.isEmptyPackage and not sym.ownersIterator.takeWhile(not _.`is`(Package)).exists(_.hasAnnotation(defn.AssumeSafeAnnot))
        or sym.name.`is`(DefaultGetterName)

    # Default getters are exempted since otherwise it would be
    # too annoying. This is a hole since a default getter's result type
    # might leak into a type variable.

    def useSet(using Context): CaptureSet =
        """ If `sym` is a method or a non-static inner class, a capture set
            representing the captured references of the environment associated with `sym`.
        """
        ccState.useSetCache.getOrElseUpdate(sym, match sym.getAnnotation(defn.RetainsAnnot):
            case Some(ann):
                # If we read from Tasty, the annotation is not a RetainingAnnotation but is
                # instead a regular annotation of type TreeUnpickler#DeferredSymAndTree.
                # Map it to a RetainingAnnotation now.
                try: RetainingAnnotation.fromAnnotation(ann).toCaptureSet
                except IllegalCaptureRef as ex:
                    report.error(em"Illegal capture reference: {ex.getMessage}", sym.srcPos)
                    CaptureSet.empty
            # If `sym` does not have a `uses` clause, set its capture set to the empty set,
            # unless it is local to the current compilation unit.
            # For local classes and constructors we infer their use set.
            case _:
                if sym.`is`(Package) or (sym.isClass or sym.isConstructor) and not sym.isExemptFromExplicitChecks:
                    CaptureSet.empty
                else: CaptureSet.Var(sym, nestedOK = False)
        )

    def varMirror(using Context): Symbol =
        ccState.varMirrors.getOrElseUpdate(
            sym,
            sym.copy(flags = Flags.EmptyFlags, info = defn.Caps_Var.typeRef.appliedTo(sym.info).capturing(LocalCap(sym, Origin.InDecl(sym))))
        )

    def contributesLocalCapsToClass(using Context): Boolean =
        """ Do terminal capabilities in the type of this symbol contribute to the capture set
            of the enclosing class? This is the case for concrete, non-parameter fields
            that are not marked with @uncheckedCapturs. Also included are consume parameter
            fields.
        """
        def isExempt =
            if sym.`is`(ParamAccessor): not sym.isConsume else: sym.isOneOf(DeferredOrTermParamOrAccessor)

        sym.isField and not isExempt and not sym.hasAnnotation(defn.UntrackedCapturesAnnot)

    def memberCaps(using Context): List[Capability] =
        """ The terminal capabilities that this symbol contributes to the capture set of the
            enclosing class.
        """
        if sym.contributesLocalCapsToClass: sym.info.embeddedLocalCaps else: Nil

    def classifiersOfLocalCapsInInfo(using Context): List[ClassSymbol] =
        """ The classifiers of all terminal capabilities comntributed by this symbol
            to the capture set of the enclosing class.
        """
        memberCaps.map(_.classifier).collect:
            case (cl: ClassSymbol): cl

    def allLocalCapsInTypeAreRO(using Context): Boolean =
        """ Are all terminal capabilities comntributed by this symbol to the capture set
            of the enclosing class read only?
        """
        memberCaps.forall(_.isReadOnly)

    def needsResultRefinement(using Context): Boolean =
        """ Does the result type of this method need to be treated with refineConstructorInstance?"""
        sym.isPrimaryConstructor or Synthetics.isSyntheticCopyMethod(sym)
        or Synthetics.isSyntheticCompanionMethod(sym, nme.apply)

    def widenOwner(skipModules: Boolean)(using Context): Symbol =
        if sym.`is`(Package): defn.RootClass
        else if not sym.exists or sym.isClass and not (skipModules and sym.`is`(Module)) or sym.`is`(Method, butNot = Flags.Accessor):
            sym
        else: sym.owner.widenOwner(skipModules)

extension (clss: List[ClassSymbol]):
    def commonAncestor(using Context): Symbol =
        if clss.isEmpty: NoSymbol else: clss.reduce(greatestClassifier)

open class PathSelectionProto(open val selector: Symbol, open val pt: Type, open val tree: Tree) extends typer.ProtoTypes.WildcardSelectionProto
""" A prototype that indicates selection"""

open class CleanupRetains(using Context) extends TypeMap:
    """ Drop retains annotations in the inferred type if CC is not enabled
        or transform them into retains annotations with Nothing (i.e. empty set) as
         argument if CC is enabled (we need to do that to keep by-name status).
    """
    var retainsFound: Boolean := False

    open def apply(tp: Type): Type =
        match tp:
        case AnnotatedType(parent, annot: RetainingAnnotation) as tp:
            if Feature.ccEnabled:
                retainsFound := True
                if annot.symbol == defn.RetainsCapAnnot: tp
                else: AnnotatedType(self(parent), RetainingAnnotation(annot.symbol.asClass, defn.NothingType))
            else: self(parent)
        case AnnotatedType(parent, annot) as tp if annot.symbol == defn.DeclaredAnnot: tp
        case _: mapOver(tp)

abstract class AnnotatedCapability(annotCls: Context ?=> ClassSymbol):
    """ A base class for extractors that match annotated types with a specific
        Capability annotation.
    """
    open def apply(tp: Type)(using Context): AnnotatedType =
        AnnotatedType(tp, Annotation(annotCls, util.Spans.NoSpan))

    open def unapply(tree: AnnotatedType)(using Context): Option[Type] =
        match tree:
        case AnnotatedType(parent: Type, ann) if ann.hasSymbol(annotCls): Some(parent)
        case _: `None`
end AnnotatedCapability

object ReadOnlyCapability extends AnnotatedCapability(defn.ReadOnlyCapabilityAnnot)
""" An extractor for `ref @readOnlyCapability`, which is used to express
    the read-only capability `ref.rd` as a type.
"""

object MaybeCapability extends AnnotatedCapability(defn.MaybeCapabilityAnnot)
""" An extractor for `ref @amaybeCapability`, which is used to express
    the maybe capability `ref?` as a type.
"""

abstract class ClassifiedCapability(annotCls: Context ?=> ClassSymbol):
    """ A base class for extractors that match annotated types carrying a classifier
        class as type argument of their annotation.
    """
    open def apply(tp: Type, cls: ClassSymbol)(using Context): AnnotatedType =
        AnnotatedType(tp, Annotation(annotCls.typeRef.appliedTo(cls.typeRef), Nil, util.Spans.NoSpan))

    open def unapply(tree: AnnotatedType)(using Context): Option[(Type, ClassSymbol)] =
        match tree:
        case AnnotatedType(parent: Type, ann) if ann.hasSymbol(annotCls):
            match ann.tree.tpe.argTypes.head.dealias.typeSymbol:
            case (cls: ClassSymbol): Some((parent, cls))
            case _: `None`
        case _: `None`
end ClassifiedCapability

object OnlyCapability extends ClassifiedCapability(defn.OnlyCapabilityAnnot)
""" An extractor for `ref @onlyCapability[C]`, which is used to express
    the restricted capability `ref.only[C]` as a type.
"""

object ExceptCapability extends ClassifiedCapability(defn.ExceptCapabilityAnnot)
""" An extractor for `ref @exceptCapability[C]`, which is used to express
    the excluded capability `ref.except[C]` as a type.
"""

object FunctionOrMethod:
    """ An extractor for all kinds of function types as well as method and poly types.
        It includes aliases of function types such as `=>`. TODO: Can we do without?
        @return  1st half: The argument types or type bounds if this is a type function
                 2nd half: The result type
    """
    def unapply(tp: Type)(using Context): Option[(List[Type], Type)] =
        match tp:
        case defn.FunctionOf(args, res, isContextual): Some((args, res))
        case (mt: MethodOrPoly): Some((mt.paramInfos, mt.resType))
        case defn.RefinedFunctionOf(rinfo): unapply(rinfo)
        case _: `None`

object ContainsImpl:
    """ An extractor for a contains argument"""
    def unapply(tree: TypeApply)(using Context): Option[(Tree, Tree)] =
        match tree.fun.tpe.widen:
        case (fntpe: PolyType) if tree.fun.symbol == defn.Caps_containsImpl:
            match tree.args:
            case csArg :: refArg :: Nil: Some((csArg, refArg))
            case _: `None`
        case _: `None`

object ContainsParam:
    """ An extractor for a contains parameter"""
    def unapply(sym: Symbol)(using Context): Option[(TypeRef, Capability)] =
        match sym.info.dealias:
        case AppliedType(tycon, (cs: TypeRef) :: arg2 :: Nil) if tycon.typeSymbol == defn.Caps_ContainsTrait and cs.typeSymbol.isAbstractOrParamType:  # ref.type was converted to box ref.type^{ref} by boxing
            match arg2.stripCapturing:
            case (ref: Capability): Some((cs, ref))
            case _: `None`
        case _: `None`

abstract class DeepTypeAccumulator[T](using Context) extends TypeAccumulator[T]:
    """ A class encapsulating the accumulator logic needed for `CaptureSet.ofTypeDeeply`."""
    open val seen = mutable.Set.empty[Symbol]
    #[protected]# def capturingCase(acc: T, parent: Type, refs: CaptureSet, boxed: Boolean): T
    #[protected]# def abstractTypeCase(acc: T, t: TypeRef, upperBound: Type): T

    open def apply(acc: T, t: Type) =
        if variance < 0: acc
        else:
            match t.dealias:
            case CapturingType(parent, cs) as t: capturingCase(acc, parent, cs, t.isBoxed)
            case (t: TypeRef) if t.symbol.isAbstractOrParamType and not seen.contains(t.symbol):
                seen += t.symbol
                abstractTypeCase(acc, t, t.info.bounds.hi)
            case AnnotatedType(parent, _): self(acc, parent)
            case FunctionOrMethod(args, res) as t: self(acc, res)
            case _: foldOver(acc, t)
end DeepTypeAccumulator
