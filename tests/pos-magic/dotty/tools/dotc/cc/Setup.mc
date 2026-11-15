# package dotty.tools
# package dotc
# package cc
from core import *
from Phases import *
from DenotTransformers import *
from SymDenotations import *
from Contexts import *
from Names import *
from Flags import *
from Symbols import *
from Decorators import *
from Types import *
from StdNames import *
from Annotations import Annotation
from config import Feature
from config.Printers import capt, captDebug
from ast import tpd
from tpd import *
from transform import PreRecheck, Recheck
from Recheck import *
from Synthetics import isExcluded
from util import SimpleIdentitySet
from util.chaining import *
from reporting import Message
from printing import Printer, Texts
from Texts import Text, Str
from collection import mutable
from CCState import *
from CheckCaptures import CheckerAPI
from NamerOps import methodType
from NameOps import isSelectorName
from NameKinds import CanThrowEvidenceName, TryOwnerName, DefaultGetterName
from Constants import Constant
from Capabilities import *

trait SetupAPI:
    """ Operations accessed from CheckCaptures"""
    def setupUnit(tree: Tree, checker: CheckerAPI)(using Context): Unit
    """ Setup procedure to run for each compilation unit
         @param tree       the typed tree of the unit to check
         @param checker    the capture checker which will run subsequently.
    """

    def isPreCC(sym: Symbol)(using Context): Boolean
    """ Symbol is a term member of a class that was not capture checked
        The info of these symbols is made fluid.
    """

    def postCheck()(using Context): Unit
    """ Check to do after the capture checking traversal"""

    def capturedBy: collection.Map[Symbol, Symbol]
    """ Used for error reporting:
        Maps mutable variables to the symbols that capture them (in the
        CheckCaptures sense, i.e. symbol is referred to from a different method
        than the one it is defined in).
    """

    def anonFunCallee: collection.Map[Symbol, Symbol]
    """ Used for error reporting:
        Maps anonymous functions appearing as function arguments to
        the function that is called.
    """
end SetupAPI

object Setup:
    val name: String = "setupCC"
    val description: String = "prepare compilation unit for capture checking"

    object throwsAlias:
        """ Recognizer for `res $throws exc`, returning `(res, exc)` in case of success"""
        def unapply(tp: Type)(using Context): Option[(Type, Type)] =
            match tp:
            case AppliedType(tycon, res :: exc :: Nil) if tycon.typeSymbol == defn.throwsAlias: Some((res, exc))
            case _: `None`

    def firstCanThrowEvidence(body: Tree)(using Context): Option[Tree] =
        match body:
        case Block(stats, expr):
            if stats.isEmpty: firstCanThrowEvidence(expr)
            else:
                stats.find:
                    case (vd: ValDef): vd.symbol.name.`is`(CanThrowEvidenceName)
                    case _: False
        case _: `None`

    def recordParamAliases(constr: Symbol, superCall: Apply)(using Context): Unit =
        """ Add `caps.internal.paramAlias annotation("x")` to secondary constructor
            parameters that get forwarded in the constructor's super call to a primary
            constructor parameter named "x". Example:

               class A(x: B^, y: Int):
                 def this(xx: B^) = this(xx, 0)

            Here we add `@caps.internal.paramAlias("x")` s annotation to parameter `xx`.
            The forward could also be indirect, that is the argument gets forwarded
            to a secondary constructor parameter that itself has a @paramAlias annotation.
            In that case the @paramAlias annotation is copied to the argument.
        """
        def addParamAlias(param: Symbol, name: String) =
            val ann = Annotation(defn.ParamAliasAnnot, Literal(Constant(name)), param.span)
            param.addAnnotation(ann)
            capt.println(i"added {ann} to {param} of {constr}")

        val target = superCall.fun.symbol
        for case (param, arg: Ident) in target.paramSymss.flatten.filter(_.isTerm).lazyZip(superCall.args):
            if arg.symbol.`is`(Param) and arg.symbol.owner == constr:
                if target == constr.owner.primaryConstructor: addParamAlias(arg.symbol, param.name.toString)
                else:
                    for ann in param.annotations.filter(_.matches(defn.ParamAliasAnnot)):
                        for name in ann.argumentConstantString(0): addParamAlias(arg.symbol, name)
end Setup

from Setup import *

class Setup extends PreRecheck, SymTransformer, SetupAPI:
    """ Phase that sets up everything for capture checking.

        A tree traverser that prepares a compilation unit to be capture checked.
        It does the following:
          - For every inferred type, drop any retains annotations,
            add capture sets to all its parts, add refinements to class types and function types.
            (c.f. mapInferred)
          - For explicit capturing types, expand throws aliases to the underlying (pure) function,
            and add some implied capture sets to curried functions (c.f. expandThrowsAlias, expandAbbreviations).
          - Add capture sets to self types of classes and objects, unless the self type was written explicitly.
          - Box the types of mutable variables and type arguments to methods (type arguments of types
            are boxed on access).
          - Link the external types of val and def symbols with the inferred types based on their parameter symbols.
    """
    private val thisPhase: {self} = self
    override def phaseName: String = Setup.name
    override def description: String = Setup.description
    override def isRunnable(using Context) = super.isRunnable and Feature.ccEnabledSomewhere

    private val toBeUpdated = mutable.Set.empty[Symbol]
    """ A set containing symbols whose denotation is in train of being updated
        Used to suppress transforming the denotations of these symbols.
    """

    private def newFlagsFor(symd: SymDenotation)(using Context): FlagSet =
        """ Drops `private` from the flags of `symd` provided it is
            a parameter accessor that's not `constructorOnly` or `uncheckedCaptured`
            and that contains at least one @retains in co- or in-variant position.
            The @retains might be implicit for a type deriving from `Capability`.
            `@retainsByName` counts as well.
        """
        object containsCovarRetains extends TypeAccumulator[Boolean]:
            val seen = mutable.Set.empty[Symbol]

            def apply(x: Boolean, tp: Type): Boolean =
                if x: True
                else if tp.derivesFromCapability and variance >= 0: True
                else:
                    match tp.dealiasKeepAnnots:
                    case AnnotatedType(_, ann) if ann.symbol.isRetainsLike and variance >= 0: True
                    case (t: TypeRef) if t.symbol.isAbstractOrParamType and not seen.contains(t.symbol):
                        seen += t.symbol
                        apply(x, t.info.bounds.hi)
                    case tp1: foldOver(x, tp1)

            def apply(tp: Type): Boolean = apply(False, tp)

        if symd.symbol.isRefiningParamAccessor and symd.`is`(Private) and symd.owner.`is`(CaptureChecked) and containsCovarRetains(symd.symbol.originDenotation.info):
            symd.flags &~ Private
        else: symd.flags
    end newFlagsFor

    def isPreCC(sym: Symbol)(using Context): Boolean =
        """ Symbol is a term member of a class that was not capture checked
            The info of these symbols is made fluid.
        """
        sym.isTerm and sym.maybeOwner.isClass and not sym.`is`(Module) and not sym.owner.`is`(CaptureChecked)
        and not defn.isFunctionSymbol(sym.owner)

    def transformSym(symd: SymDenotation)(using Context): SymDenotation =
        """ The symbol transformer of this phase.
             - Resets `private` flags of parameter accessors so that we can refine them
               in Setup if they have non-empty capture sets.
             - Special handling of some symbols defined for case classes.
            Enabled only until recheck is finished, and provided some compilation unit
            is CC-enabled.
        """
        if not pastRecheck and Feature.ccEnabledSomewhere:
            val sym = symd.symbol

            def mappedInfo =  # don't transform symbols that will anyway be updated
                if toBeUpdated.contains(sym): symd.info
                else:
                    val symCtx = if sym.isOneOf(TermParamOrAccessor): ctx else: ctx.withOwner(sym)

                    val oldInfo =
                        if sym.`is`(ModuleVal):
                            match sym.moduleClass.getAnnotation(defn.RetainsAnnot):
                            case Some(ann): AnnotatedType(sym.info, RetainingAnnotation.fromAnnotation(ann))
                            case `None`: sym.info
                        else: sym.info

                    toResultInReturnType(sym)(transformExplicitType(oldInfo, sym)(using symCtx))

            if Synthetics.needsTransform(symd): Synthetics.transform(symd, mappedInfo)
            else if sym.isClass and not sym.`is`(CaptureChecked):
                val newInfo = fluidify(sym.info)
                if newInfo `ne` sym.info: symd.copySymDenotation(info = newInfo) else: symd
            else if isPreCC(sym): symd.copySymDenotation(info = fluidify(sym.info))
            else if symd.owner.isTerm or symd.`is`(CaptureChecked) or symd.owner.`is`(CaptureChecked) or symd.`is`(ModuleVal) and symd.moduleClass.`is`(CaptureChecked):
                val newFlags = newFlagsFor(symd)
                val newInfo = mappedInfo
                if sym.isClass: sym.thisType.asInstanceOf[ThisType].invalidateCaches()
                if newFlags != symd.flags or (newInfo `ne` sym.info):
                    symd.copySymDenotation(initFlags = newFlags, info = newInfo)
                else: symd
            else: symd
        else: symd
    end transformSym

    def toResultInReturnType(sym: Symbol)(tp: Type)(using Context): Type =
        """ Apply toResult to the return types of def methods, so that local `any` capabilties
            are mapped to `fresh` in the return type of the resulting methodic types.
        """
        val needsConversion =
            sym.`is`(Method, butNot = Accessor) and not sym.name.`is`(DefaultGetterName)
            and not sym.name.isSelectorName

        if needsConversion:
            match tp:
            case (tp: ExprType):
                # Map the result of parameterless `def` methods.
                tp.derivedExprType(toResult(tp.resType, tp, sym))
            case (tp: MethodOrPoly):
                tp.derivedLambdaType(resType =
                    if tp.marksExistentialScope: toResult(tp.resType, tp, sym)
                    else: toResultInReturnType(sym)(tp.resType))
            case _: tp
        else: tp

    private trait SetupTypeMap extends FollowAliasesMap:
        private var isTopLevel := True
        #[protected]# def innerApply(tp: Type): Type

        def apply(tp: Type) =
            val saved = isTopLevel
            if variance < 0: isTopLevel := False
            try:
                match tp:
                case defn.RefinedFunctionOf(rinfo: MethodType): mapRefinedFunction(tp, rinfo)
                case _: innerApply(tp)
            finally: isTopLevel := saved

        def mapRefinedFunction(tp: Type, rinfo: MethodType): Type =
            val rinfo1 = apply(rinfo)
            if rinfo1 `ne` rinfo: rinfo1.toFunctionType(alwaysDependent = True) else: tp

        override def mapArg(arg: Type, tparam: ParamInfo): Type =
            super.mapArg(Recheck.mapExprType(arg), tparam)

        #[protected]# def normalizeFunctions(tp: Type, original: Type, expandAlways: Boolean = False)(using Context): Type =
            """ Map parametric functions with results that have a capture set somewhere
                to dependent functions.
            """
            match tp:
            case AppliedType(tycon, args) if defn.isNonRefinedFunction(tp) and isTopLevel:
                # Expand if we have an applied type that underwent some addition of capture sets
                val expand =
                    expandAlways or original.matchWith:
                        case AppliedType(`tycon`, args0): args0.last `ne` args.last
                        case _: False

                if expand:
                    depFun(args.init, args.last, isContextual = defn.isContextFunctionClass(tycon.classSymbol)).showing(
                        i"add function refinement {tp} ({tycon}, {args.init}, {args.last}) --> {result}",
                        capt
                    )
                else: tp
            case _: tp

        def normalizeCaptures(tp: Type)(using Context): Type =
            """ Pull out an embedded capture set from a part of `tp`"""
            match tp:
            case RefinedType(CapturingType(parent1, refs) as parent, rname, rinfo) as tp:
                CapturingType(tp.derivedRefinedType(parent1, rname, rinfo), refs, parent.isBoxed)
            case (tp: RecType):
                match tp.parent:
                case CapturingType(parent1, refs) as parent:
                    CapturingType(tp.derivedRecType(parent1), refs, parent.isBoxed)
                case _: tp  # can return `tp` here since unlike RefinedTypes, RecTypes are never created
            # by `mapInferred`. Hence if the underlying type admits capture variables
            # a variable was already added, and the first case above would apply.
            case AndType(CapturingType(parent1, refs1) as tp1, CapturingType(parent2, refs2) as tp2):
                assert(tp1.isBoxed == tp2.isBoxed)
                CapturingType(AndType(parent1, parent2), refs1 ** refs2, tp1.isBoxed)
            case OrType(CapturingType(parent1, refs1) as tp1, CapturingType(parent2, refs2) as tp2) as tp:
                assert(tp1.isBoxed == tp2.isBoxed)
                CapturingType(OrType(parent1, parent2, tp.isSoft), refs1 ++ refs2, tp1.isBoxed)
            case OrType(CapturingType(parent1, refs1) as tp1, tp2) as tp:
                CapturingType(OrType(parent1, tp2, tp.isSoft), refs1, tp1.isBoxed)
            case OrType(tp1, CapturingType(parent2, refs2) as tp2) as tp:
                CapturingType(OrType(tp1, parent2, tp.isSoft), refs2, tp2.isBoxed)
            case AppliedType(tycon, args) as tp if not defn.isFunctionClass(tp.dealias.typeSymbol) and (tp.dealias `eq` tp):
                tp.derivedAppliedType(tycon, args.mapConserve(_.boxDeeply))
            case (tp: RealTypeBounds): tp.derivedTypeBounds(tp.lo, tp.hi.boxDeeply)
            case (tp: LazyRef): normalizeCaptures(tp.ref)
            case _: tp
    end SetupTypeMap

    private def transformInferredType(tp: Type, sym: Symbol, typeArgFormal: Type = NoType, initialVariance: Int = 1)(using Context): Type =
        """ Transform the type of an InferredTypeTree by performing the following transformation
           steps everywhere in the type:
            1. Drop retains annotations
            2. Turn plain function types into dependent function types, so that
               we can refer to their parameters in capture sets. Currently this is
               only done at the toplevel, i.e. for function types that are not
               themselves argument types of other function types. Without this restriction
               pos.../lists.scala and pos/...curried-shorthands.scala fail.
               Need to figure out why.
            3. Refine other class types C by adding capture set variables to their parameter getters
               (see addCaptureRefinements), provided `refine` is true.
            4. Add capture set variables to all types that can be tracked
            5. Perform normalizeCaptures

            Polytype bounds are only cleaned using step 1, but not otherwise transformed.
            @param tp            the type to transform
            @param sym           the definition to which this type belongs
            @param typeArgFormal if `tp` is an an inferred type argument, the formal parameter info,
                                 otherwise NotType
        """
        def mapInferred(inCaptureRefinement: Boolean): TypeMap =
            class _anonymous_ extends TypeMap, SetupTypeMap:
                override def toString = "map inferred"
                variance := initialVariance
                var refiningNames: Set[Name] := Set()

                def addCaptureRefinements(tp: Type): Type =
                    """ Refine a possibly applied class type C where the class has tracked parameters
                        x_1: T_1, ..., x_n: T_n to C { val x_1: T_1^{CV_1}, ..., val x_n: T_n^{CV_n} }
                        where CV_1, ..., CV_n are fresh capture set variables.
                    """
                    match tp:
                    case (_: TypeRef) | (_: AppliedType) if not inCaptureRefinement and tp.typeParams.isEmpty:
                        match tp.typeSymbol:
                        case (cls: ClassSymbol) if not defn.isFunctionClass(cls) and cls.`is`(CaptureChecked):  # Don't add a refinement if we have already an explicit one for the same name
                            cls.paramGetters.foldLeft(tp): (core, getter) =>
                                if atPhase(thisPhase.next)(getter.hasTrackedParts) and getter.isRefiningParamAccessor and not refiningNames.contains(getter.name):
                                    val getterType = mapInferred(inCaptureRefinement = True)(tp.memberInfo(getter)).strippedDealias
                                    RefinedType.precise(core, getter.name, CapturingType(getterType, CaptureSet.VarInTypeTree(ctx.owner, isRefining = True))).showing(
                                        i"add capture refinement {tp} --> {result}",
                                        capt
                                    )
                                else: core
                        case _: tp
                    case _: tp

                def addVar(tp1: Type, orig: Type) =
                    """ Normalize `tp1` and add a capture set variable to it if necessary."""
                    decorate(
                        addCaptureRefinements(normalizeCaptures(normalizeFunctions(tp1, orig))),
                        CaptureSet.VarInTypeTree(ctx.owner, _, nestedOK = not ctx.mode.`is`(Mode.CCPreciseOwner), isRefining = inCaptureRefinement),
                        transformExplicitType(_, sym, initialVariance = variance),
                        typeArgFormal
                    )

                override def mapRefinedFunction(tp: Type, rinfo: MethodType): Type =
                    addVar(super.mapRefinedFunction(tp, rinfo), tp)

                def innerApply(tp: Type) =
                    match tp:
                    case AnnotatedType(parent, annot) if annot.symbol.isRetains or annot.symbol == defn.InferredAnnot:
                        # Drop explicit retains and @inferred annotations
                        addVar(apply(parent), tp)
                    case AnnotatedType(parent, annot) if annot.symbol == defn.DeclaredAnnot:
                        transformExplicitType(parent, sym, initialVariance = variance)
                    case RefinedType(parent, rname, rinfo) as tp:
                        val saved = refiningNames
                        refiningNames += rname

                        val parent1 =
                            try: self(parent)
                            finally: refiningNames := saved

                        addVar(tp.derivedRefinedType(parent1, rname, self(rinfo)), tp)
                    case _: addVar(mapFollowingAliases(tp), tp)

            _anonymous_()

        printOnAssertionError(i"error while mapping inferred {tp}"):
            ccState.withNoVarsMapped(mapInferred(inCaptureRefinement = False)(tp)).tap: tp1 =>
                if tp1 `ne` tp: capt.println(i"expanded inferred in {ctx.owner}: {tp}  -->  {tp1}")

    private def transformExplicitType(tp: Type, sym: Symbol, tptToCheck: Tree = EmptyTree, initialVariance: Int = 1)(using Context): Type =
        """ Transform an explicitly given type by performing the following transformation
            steps everywhere in the type:
             1. Expand throws aliases to contextual function type with CanThrow parameters
             2. Map types with retains annotations to CapturingTypes
             3. Add universal capture sets to types deriving from Capability
             4. Map `any` in function result types to existentially bound variables.
             5. Schedule deferred well-formed tests for types with retains annotations.
             6. Perform normalizeCaptures
        """
        def fail(msg: Message) = if not tptToCheck.isEmpty: report.error(msg, tptToCheck.srcPos)

        def stripImpliedCaptureSet(tp: Type): Type =
            """ If C derives from Capability and we have a C^cs in source, we leave it as is
                instead of expanding it to C^{any}^cs. We do this by stripping capability-generated
                universal capture sets from the parent of a CapturingType.
            """
            match tp:
            case CapturingType(parent, refs) as tp if refs.isInstanceOf[CaptureSet.CSImpliedByCapability] and not tp.isBoxed:
                parent
            case (tp: AliasingBounds): tp.derivedAlias(stripImpliedCaptureSet(tp.alias))
            case (tp: RealTypeBounds):
                tp.derivedTypeBounds(stripImpliedCaptureSet(tp.lo), stripImpliedCaptureSet(tp.hi))
            case _: tp

        object toCapturing extends DeepTypeMap, SetupTypeMap:
            override def toString = "transformExplicitType"
            variance := initialVariance
            private var enclMethodType: MethodType | Null := None

            private def expandThrowsAlias(res: Type, exc: Type, encl: List[MethodType]): Type =
                """ Expand $throws aliases. This is hard-coded here since $throws aliases in stdlib
                   are defined with `?=>` rather than `?->`.
                   We also have to add a capture set to the last expanded throws alias. I.e.
                         T $throws E1 $throws E2
                   expands to
                         (erased x$0: CanThrow[E1]) ?-> (erased x$1: CanThrow[E1]) ?->{x$0} T
                """
                val paramType =
                    AnnotatedType(
                        defn.CanThrowClass.typeRef.appliedTo(exc),
                        Annotation(defn.ErasedParamAnnot, defn.CanThrowClass.span)
                    )

                val resDecomposed = throwsAlias.unapply(res)
                val paramName = nme.syntheticParamName(encl.length)

                val mt =
                    ContextualMethodType(paramName :: Nil)(_ => paramType :: Nil, mt =>
                        match resDecomposed:
                        case Some((res1, exc1)): expandThrowsAlias(res1, exc1, mt :: encl)
                        case _: res
                    )

                val fntpe = defn.PolyFunctionOf(mt)
                if not encl.isEmpty:
                    val cs = CaptureSet(*encl.map(_.paramRefs.head))
                    CapturingType(fntpe, cs, boxed = False)
                else: fntpe

            def finalizeCapturing(tp: Type): Type =
                """ 1. Check that parents of capturing types are not pure.
                    2. Map GlobalFresh to ResultCap in capturing types
                """
                match tp:
                case CapturingType(parent, refs):
                    if parent.isAlwaysPure and not tptToCheck.span.isZeroExtent:
                        # If tptToCheck is zero-extent it could be copied from an overridden
                        # method's result type. In that case, there's no point issuing an
                        # error, the inherited capture set will be ignored anyway.
                        fail(em"{parent} is a pure type, it makes no sense to add a capture set to it")

                    def mapElem(c: Capability): Capability =
                        match c:
                        case GlobalFresh if enclMethodType != None: ResultCap(enclMethodType.nn)
                        case (c: DerivedCapability): c.derivedCapability(mapElem(c.underlying))
                        case c: c

                    val elems1 = refs.elems.map(mapElem)
                    val refs1 = if elems1 == refs.elems: refs else: CaptureSet(*elems1.toList)
                    tp.derivedCapturingType(parent, refs1)
                case tp: tp

            override def mapFollowingAliases(t: Type) =
                """ Follow aliases also under newly created capturing types."""
                match t:
                case CapturingType(parent, refs) as t1:
                    t1.derivedCapturingType(stripImpliedCaptureSet(mapFollowingAliases(parent)), refs)
                case t1: super.mapFollowingAliases(t1)

            def innerApply(t: Type) =
                """ Map references to capability classes C to C^{any}, or (if Mutable)
                    tp C^{any.rd}. Normalize captures and map to dependent functions.
                """
                match t:
                case CapturingType(parent, refs) as t:
                    finalizeCapturing(t.derivedCapturingType(stripImpliedCaptureSet(self(parent)), refs))
                case AnnotatedType(parent, ann: RetainingAnnotation) as t if ann.isStrict:
                    val parent1 = stripImpliedCaptureSet(self(parent))
                    if not tptToCheck.isEmpty: checkWellformedLater(parent1, ann, tptToCheck)
                    try: finalizeCapturing(CapturingType(parent1, ann.toCaptureSet))
                    except IllegalCaptureRef as ex:
                        if not tptToCheck.isEmpty:
                            report.error(em"Illegal capture reference: {ex.getMessage}", tptToCheck.srcPos)
                        parent1
                # typeArgFormal is NoType here since we are inferring inside an argument, not at the toplevel
                case AnnotatedType(parent, ann) as t:
                    if ann.symbol == defn.UncheckedCapturesAnnot: makeUnchecked(self(parent))
                    else if ann.symbol == defn.InferredAnnot:
                        transformInferredType(parent, sym, initialVariance = variance)
                    else: t.derivedAnnotatedType(self(parent), ann)
                case throwsAlias(res, exc): self(expandThrowsAlias(res, exc, Nil))
                case (mt: MethodType) if mt.marksExistentialScope:
                    variance := -variance
                    val ptypes1 = mt.paramInfos.mapConserve(self)
                    variance := -variance
                    val saved = enclMethodType
                    enclMethodType := mt
                    try: derivedLambdaType(mt)(ptypes1, self(mt.resType))
                    finally: enclMethodType := saved
                case AppliedType(tycon, args) as t if defn.isNonRefinedFunction(t) and args.last.containsGlobalFreshDirectly:
                    # Convert to dependent function so that we have a binder for `fresh` in result type.
                    # Copy all annotations and capturing sets of the original type to the new one.
                    def copyAnnots(t: Type, `from`: Type): Type =
                        match `from`:
                        case AnnotatedType(from1, ann) as `from`: `from`.derivedAnnotatedType(copyAnnots(t, from1), ann)
                        case _: t

                    apply(copyAnnots(depFun(args.init, args.last, isContextual = defn.isContextFunctionClass(tycon.classSymbol)), t.dealiasKeepAnnots)).showing(
                        i"convert dep {t} to {result}",
                        capt
                    )
                case (t: (LazyRef | TypeVar)): mapConserveSuper(t)
                case t:
                    val t1 = normalizeCaptures(mapFollowingAliases(mapOver(t)))
                    # Don't add ^ to result types of class constructors deriving from Capability
                    if t.derivesFromCapability and t.typeParams.isEmpty and not t.isSingleton and (not sym.isConstructor or (t `ne` tp.finalResultType)):
                        match t1:
                        case CapturingType(_, _) as t1: t1
                        case t1: CapturingType(t1, CaptureSet.CSImpliedByCapability(t1, sym, variance), boxed = False)
                    else: t1

        val tp1 = ccState.withNoVarsMapped(toCapturing(tp))
        if tp1 `ne` tp: capt.println(i"expanded explicit in {ctx.owner}: {tp}  -->  {tp1}")
        val tp2 = if sym.isType: stripImpliedCaptureSet(tp1) else: tp1
        if tp2.containsGlobalFreshDirectly:
            fail:
                em"`fresh` occurs outside function result in {tp2}.\n            |\n            |The `fresh` capability may only be used in the result of a function type,\n            |following a function arrow such as `=>` or `->`."
        if initialVariance < 0: tp2 else: globalCapToLocal(tp2, Origin.InDecl(sym))
    end transformExplicitType

    private def updateInfo(sym: Symbol, info: Type, owner: Symbol)(using Context) =
        """ Update info of `sym` for CheckCaptures phase only"""
        toBeUpdated += sym
        sym.updateInfo(thisPhase, info, newFlagsFor(sym), owner)
        toBeUpdated -= sym

    extension (sym: Symbol):
        def nextInfo(using Context): Type = atPhase(thisPhase.next)(sym.info)
        """ The info of `sym` at the CheckCaptures phase"""

    val capturedBy: mutable.Map[Symbol, Symbol] = mutable.Map.empty
    val anonFunCallee: mutable.Map[Symbol, Symbol] = mutable.Map.empty

    def setupTraverser(checker: CheckerAPI) =
        """ A traverser that adds knownTypes and updates symbol infos"""
        new TreeTraverserWithPreciseImportContexts:
            from checker import *

            private def transformTT(tree: TypeTree, sym: Symbol, boxed: Boolean, typeArgFormal: Type = NoType)(using Context): Unit =
                """ Transform type of tree, and remember the transformed type as the type of the tree
                    @pre !(boxed && sym.exists)
                """
                if not tree.hasNuType:
                    var transformed :=
                        if tree.isInferred or sym.`is`(ModuleVal): transformInferredType(tree.tpe, sym, typeArgFormal)
                        else: transformExplicitType(tree.tpe, sym, tptToCheck = tree)

                    if boxed: transformed := transformed.boxDeeply
                    tree.setNuType:
                        if sym.hasAnnotation(defn.UncheckedCapturesAnnot): makeUnchecked(transformed) else: transformed

            def transformResultType(tpt: TypeTree, sym: Symbol)(using Context): Unit =
                """ Transform the type of a val or var or the result type of a def"""
                # First step: Transform the type and record it as knownType of tpt.
                try: inContext(ctx.addMode(Mode.CCPreciseOwner))(transformTT(tpt, sym, boxed = False))
                except IllegalCaptureRef as ex:
                    capt.println(i"fail while transforming result type {tpt} of {sym}")
                    raise ex

                # Second step: Add descriptions for all capture set variables created in
                # step one stating that they belong to `sym`.
                val addDescription =
                    new TypeTraverser:
                        def traverse(tp: Type) =
                            match tp:
                            case CapturingType(parent, refs) as tp:
                                if not refs.isConst and refs.description.isEmpty: refs.withDescription(i"of {sym}")
                                traverse(parent)
                            case _: traverseChildren(tp)

                addDescription.traverse(tpt.nuType)
            end transformResultType

            def traverse(tree: Tree)(using Context): Unit =
                match tree:
                case (tree: Ident):
                    val sym = tree.symbol
                    if sym.isMutableVar and sym.owner.isTerm:
                        val enclMeth = ctx.owner.enclosingMethod
                        if sym.enclosingMethod != enclMeth: capturedBy(sym) := enclMeth
                case Apply(fn, args):
                    for case closureDef(mdef) in args: anonFunCallee(mdef.symbol) := fn.symbol
                    traverseChildren(tree)
                case DefDef(_, paramss, tpt: TypeTree, _) as tree:
                    val meth = tree.symbol
                    if isExcluded(meth): return
                    inContext(ctx.withOwner(meth)):
                        paramss.foreach(traverse)
                        transformResultType(tpt, meth)
                        traverse(tree.rhs)
                case ValDef(_, tpt: TypeTree, _) as tree:
                    val sym = tree.symbol
                    val defCtx = if sym.isOneOf(TermParamOrAccessor): ctx else: ctx.withOwner(sym)
                    inContext(defCtx):
                        transformResultType(tpt, sym)
                        traverse(tree.rhs)
                case TypeApply(fn, args) as tree:
                    traverse(fn)

                    val formals =
                        match fn.tpe.widen:
                        case (tl: TypeLambda): tl.paramInfos
                        case _: args.map(_ => NoType)

                    for case (arg: TypeTree, formal) in args.lazyZip(formals):
                        if defn.isTypeTestOrCast(fn.symbol):
                            arg.setNuType(globalCapToLocal(arg.tpe, Origin.TypeArg(arg.tpe)))
                        else: transformTT(arg, NoSymbol, boxed = True, typeArgFormal = formal)
                    # type arguments in type applications are boxed
                case (tree: TypeDef) if tree.symbol.isClass:
                    val sym = tree.symbol
                    inContext(ctx.withOwner(sym))
                    traverseChildren(tree)
                case TypeDef(_, rhs: TypeTree) as tree: transformTT(rhs, tree.symbol, boxed = False)
                case SeqLiteral(elems, tpt: TypeTree) as tree:
                    traverse(elems)
                    tpt.setNuType(transformInferredType(tpt.tpe, ctx.owner).boxDeeply)
                case Try(body, catches, finalizer) as tree:
                    val tryOwner =
                        match firstCanThrowEvidence(body):
                        case Some(vd):
                            newSymbol(
                                ctx.owner,
                                TryOwnerName.fresh(),
                                Method | Synthetic,
                                ExprType(defn.NothingType),
                                coord = tree.span
                            )
                        case _: ctx.owner

                    inContext(ctx.withOwner(tryOwner))(traverse(body))
                    catches.foreach(traverse)
                    traverse(finalizer)
                case (tree: New): ()
                case _: traverseChildren(tree)
                postProcess(tree)
                checkProperConsume(tree)
            end traverse

            def postProcess(tree: Tree)(using Context): Unit =
                """ Processing done on node `tree` after its children are traversed"""
                match tree:
                case (tree: TypeTree): transformTT(tree, NoSymbol, boxed = False)
                case (tree: ValOrDefDef):
                    # Make sure denotation of tree's symbol is correct
                    val sym = tree.symbol

                    # The return type of a constructor instantiated with local type and value
                    # parameters. Constructor defs have `Unit` as result type tree, that's why
                    # we can't get this type by reading the result type tree, and have to construct
                    # it explicitly.
                    def constrReturnType(info: Type, psymss: List[List[Symbol]]): Type =
                        match info:
                        case (info: MethodOrPoly):
                            constrReturnType(info.instantiate(psymss.head.map(_.namedType)), psymss.tail)
                        case _: info

                    # The local result type, which is the known type of the result type tree,
                    # with special treatment for constructors.
                    def localReturnType =
                        if sym.isConstructor: constrReturnType(sym.info, sym.paramSymss) else: tree.tpt.nuType

                    # A test whether parameter signature might change. This returns true if one of
                    # the parameters has a new type installed. The idea here is that we store a new
                    # type only if the transformed type is different from the original.
                    def paramSignatureChanges =
                        tree.matchWith:
                            case (tree: DefDef):
                                tree.paramss.nestedExists:
                                    case (param: ValDef): param.tpt.hasNuType
                                    case (param: TypeDef): param.rhs.hasNuType
                            case _: False

                    # A symbol's signature changes if some of its parameter types or its result type
                    # have a new type installed here (meaning hasRememberedType is true)
                    def signatureChanges = tree.tpt.hasNuType or paramSignatureChanges
                    def ownerChanges = ctx.owner.name.`is`(TryOwnerName)

                    def paramsToCap(psymss: List[List[Symbol]], mt: Type)(using Context): Type =
                        match mt:
                        case (mt: MethodType):
                            printOnAssertionError(i"error while mapping params {mt.paramInfos} of {sym}"):
                                mt.derivedLambdaType(
                                    paramInfos = psymss.head.lazyZip(mt.paramInfos).map(localCapToGlobal),
                                    resType = paramsToCap(psymss.tail, mt.resType)
                                )
                        case (mt: PolyType): mt.derivedLambdaType(resType = paramsToCap(psymss.tail, mt.resType))
                        case _: mt

                    # If there's a change in the signature or owner, update the info of `sym`
                    if sym.exists and (signatureChanges or ownerChanges):
                        val updatedInfo =
                            if signatureChanges:
                                val paramSymss = sym.paramSymss

                                def newInfo(using Context) =
                                    #[ will be run in this or next phase ]# if sym.`is`(Method):
                                        toResultInReturnType(sym):
                                            inContext(ctx.withOwner(sym))(paramsToCap(paramSymss, methodType(paramSymss, localReturnType)))
                                    else: tree.tpt.nuType

                                if tree.tpt.isInstanceOf[InferredTypeTree] and not sym.`is`(Param) and not sym.`is`(ParamAccessor):
                                    val prevInfo = sym.info
                                    new LazyType:
                                        def complete(denot: SymDenotation)(using Context) =
                                            assert(ctx.phase == thisPhase.next, i"{sym}")
                                            sym.info := prevInfo  # set info provisionally so we can analyze the symbol in recheck
                                            completeDef(tree, sym, self)
                                            sym.info := newInfo.showing(i"new info of {sym} = {result}", capt)
                                else if sym.`is`(Method):
                                    new LazyType:
                                        def complete(denot: SymDenotation)(using Context) =
                                            sym.info := newInfo.showing(i"new info of {sym} = {result}", capt)
                                else: newInfo
                            else: sym.info

                        val updatedOwner = if ownerChanges: ctx.owner else: sym.owner
                        updateInfo(sym, updatedInfo, updatedOwner)
                case (tree: Bind):
                    val sym = tree.symbol
                    updateInfo(sym, transformInferredType(sym.info, sym), sym.owner)
                case TypeDef(_, impl: Template) as tree:
                    val cls: ClassSymbol = tree.symbol.asClass
                    ccState.fieldsWithExplicitTypes(cls) :=
                        [vd.symbol for case ValDef(_, tpt: TypeTree, _) as vd in impl.body if not tpt.isInferred and vd.symbol.exists and not vd.symbol.`is`(NonMember)]
                    checkClassifiedInheritance(cls)
                    val ClassInfo(prefix, _, ps, decls, selfInfo) as cinfo = cls.classInfo

                    # Is self info inferred, i.e. only the name is given but not the type?
                    def selfInfoIsInferred =
                        impl.body.exists:
                            case TypeDef(tpnme.SELF, tpt: TypeTree): tpt.isInferred
                            case _: False

                    # Compute new self type
                    val selfInfo1 =
                        if (selfInfo `ne` NoType) and not cls.`is`(ModuleClass) and not selfInfoIsInferred:
                            # if selfInfo is explicitly given then use that one, except if
                            # self info applies to a module class, these still need to be inferred
                            selfInfo
                        else if cls.isPureClass:
                            # is cls is known to be pure, nothing needs to be added to self type
                            selfInfo
                        else if not cls.isEffectivelySealed and not cls.baseClassHasExplicitNonUniversalSelfType:
                            # assume {caps.any} for completely unconstrained self types of publicly extensible classes
                            CapturingType(cinfo.selfType, CaptureSet.universal)
                        else:
                            # Infer the self type for the rest, which is all classes without explicit
                            # self types (to which we also add nested module classes), provided they are
                            # neither pure, nor are publicily extensible with an unconstrained self type.
                            val cs = CaptureSet.VarInTypeTree(cls, CaptureSet.emptyRefs, nestedOK = False, isRefining = False)
                            if cls.derivesFromCapability:
                                # If cls is a capability class, we need to add a LocalCap capability to ensure
                                # we cannot treat the class as pure.
                                LocalCap(cls, cls.thisType, Origin.InDecl(cls)).singletonCaptureSet.subCaptures(cs)

                            # Add capture set variable `cs`, burying it under any refinements
                            # that might contain infos of opaque type aliases
                            def addCs(tp: Type): Type =
                                match tp:
                                case RefinedType(parent, _, _) as tp: tp.derivedRefinedType(parent = addCs(parent))
                                case _: CapturingType(tp, cs)

                            addCs(cinfo.selfType)

                    # Compute new parent types
                    val ps1 = inContext(ctx.withOwner(cls))(ps.mapConserve(transformExplicitType(_, NoSymbol)))
                    # Install new types and if it is a module class also update module object
                    if (selfInfo1 `ne` selfInfo) or (ps1 `ne` ps):
                        val newInfo = ClassInfo(prefix, cls, ps1, decls, selfInfo1)
                        updateInfo(cls, newInfo, cls.owner)
                        capt.println(i"update class info of {cls} with parents {ps} selfinfo {selfInfo} to {newInfo}")
                        cls.thisType.asInstanceOf[ThisType].invalidateCaches()
                case _: ()
            end postProcess

            def checkProperConsume(tree: Tree)(using Context): Unit =
                """ Check that @consume annotations only appear on parameters and not on
                    anonymous function parameters.
                """
                match tree:
                case (tree: MemberDef):
                    val sym = tree.symbol

                    def isMethodParam =
                        (sym.`is`(Param) or sym.`is`(ParamAccessor)) and not sym.owner.isAnonymousFunction

                    for ann in tree.symbol.annotations:
                        val annotCls = ann.symbol
                        if annotCls == defn.ConsumeAnnot:
                            if not (isMethodParam and sym.isTerm) and not (sym.`is`(Method) and sym.owner.isClass):
                                report.error(
                                    em"consume cannot be used here. Only member methods and their term parameters\n                    |can have a consume modifier.",
                                    tree.srcPos
                                )
                case _: ()
    end setupTraverser

    # --------------- Adding capture set variables ----------------------------------

    private def instanceCanBeImpure(tp: Type)(using Context): Boolean =
        """ Checks whether an abstract type or its bound could be impure. If that's the case,
            the abstract type gets a capture set variable in `decorate`.
            See also: [[needsVariable]].
        """
        tp.dealiasKeepAnnots.matchWith:
            case CapturingOrRetainsType(_, refs): not refs.isAlwaysEmpty
            case (tp: (TypeRef | AppliedType)):
                val sym = tp.typeSymbol
                if sym.isClass: not sym.isPureClass  # CapSet arguments don't get other capture set variables added
                else: not tp.derivesFromCapSet and instanceCanBeImpure(tp.superType)
            case (tp: (RefinedOrRecType | MatchType)): instanceCanBeImpure(tp.underlying)
            case (tp: AndType): instanceCanBeImpure(tp.tp1) or instanceCanBeImpure(tp.tp2)
            case (tp: OrType): instanceCanBeImpure(tp.tp1) and instanceCanBeImpure(tp.tp2)
            case _: False
        .showing(i"instance can be impure {tp} = {result}", capt)

    def needsVariable(tp: Type)(using Context): Boolean =
        """ Should a capture set variable be added on type `tp`?
            Notable exceptions are:
             - If type refers to a class which is Pure, or it is Any, it does not need a variable.
             - If type is an abstract or parameter type we decide according to `instanceCanBeImpure`
             - If type is a capturing type that has already a capture set variable or has
               the universal capture set, it does not need a variable.
        """
        tp.typeParams.isEmpty and tp.matchWith:
            case (tp: (TypeRef | AppliedType)):
                val sym = tp.typeSymbol
                if sym.isClass: not sym.isPureClass and sym != defn.AnyClass and sym != defn.MatchCaseClass
                else:
                    val tp1 = tp.dealiasKeepAnnotsAndOpaques
                    if tp1 `ne` tp: needsVariable(tp1) else: instanceCanBeImpure(tp1)
            case (tp: (RefinedOrRecType | MatchType)): needsVariable(tp.underlying)
            case (tp: AndType): needsVariable(tp.tp1) and needsVariable(tp.tp2)
            case (tp: OrType): needsVariable(tp.tp1) or needsVariable(tp.tp2)
            case CapturingOrRetainsType(parent, refs): needsVariable(parent) and refs.isConst and not refs.isUniversal  # if refs is a variable, no need to add another  # if refs is {caps.any}, an added variable would not change anything
            case AnnotatedType(parent, _): needsVariable(parent)
            case _: False

    def decorate(tp: Type, added: CaptureSet.Refs => CaptureSet, handleAlias: Type => Type, typeArgFormal: Type = NoType)(using Context): Type =
        """ Add a capture set variable or <fluid> set to `tp` if necessary.
            Dealias `tp` (but keep annotations and opaque types) if doing
            so ends up adding a capture set.
            @param tp     the type to add a capture set to
            @param added  A function producing the added capture set from a set of initial elements.
        """
        if tp.typeSymbol == defn.FromJavaObjectSymbol:
            # For capture checking, we assume Object from Java is the same as Any
            tp
        else:
            def formalIsPure =
                match typeArgFormal:
                case (bounds: TypeBounds):
                    val ub = bounds.hi
                    not ub.isAny and ub.captureSet.isAlwaysEmpty
                case _: False

            def maybeAdd(target: Type, fallback: Type) =
                if needsVariable(target) and not formalIsPure:
                    match target:
                    case CapturingType(_, CaptureSet.Fluid): target
                    case CapturingType(target1, cs1) if cs1.isConst: CapturingType(target1, added(cs1.elems))
                    case _: CapturingType(target, added(SimpleIdentitySet.empty))
                else: fallback

            val dealiased = tp.dealiasKeepAnnotsAndOpaques
            if dealiased `ne` tp:
                val transformed = handleAlias(dealiased)
                maybeAdd(transformed, if transformed `ne` dealiased: transformed else: tp)
            else: maybeAdd(tp, tp)

    private def fluidify(using Context) =
        """ A map that adds <fluid> capture sets at all contra- and invariant positions
            in a type where a capture set would be needed. This is used to make types
            that were not capture checked compatible with types that are capture checked.
            We don't need to add <fluid> in covariant positions since pure types are
            anyway compatible with capturing types.
        """
        new TypeMap:
            def apply(t: Type): Type =
                match t:
                case (cinfo: ClassInfo):
                    val selfInfo1 = inContext(ctx.withOwner(cinfo.cls))(atVariance(0)(self(cinfo.cls.givenSelfType)))
                    cinfo.derivedClassInfo(selfInfo = selfInfo1)
                case (t: MethodType): mapOver(t)
                case (t: TypeLambda): t.derivedLambdaType(resType = self(t.resType))
                case CapturingType(_, _): t
                case _:
                    val t1 =
                        match t:
                        case defn.RefinedFunctionOf(rinfo: MethodType) as t:
                            # Just refine the apply method, don't bother with the parent
                            t.derivedRefinedType(t.parent, t.refinedName, self(rinfo))
                        case _: mapOver(t)

                    if variance > 0: t1 else: decorate(t1, Function.const(CaptureSet.Fluid), self)

    private def makeUnchecked(using Context): TypeMap =
        """ Replace all universal capture sets in this type by <fluid>"""
        class _anonymous_ extends TypeMap, FollowAliasesMap:
            def apply(t: Type) =
                match t:
                case CapturingType(parent, refs) as t:
                    val parent1 = self(parent)
                    if refs.containsTerminalCapability: t.derivedCapturingType(parent1, CaptureSet.Fluid) else: t
                case _: mapFollowingAliases(t)

        _anonymous_()

    def setupUnit(tree: Tree, checker: CheckerAPI)(using Context): Unit =
        setupTraverser(checker).traverse(tree)(using ctx.withPhase(thisPhase))
    """ Run setup on a compilation unit with given `tree`.
        @param recheckDef   the function to run for completing a val or def
    """

    # ------ Checks to run at Setup ----------------------------------------

    private def checkClassifiedInheritance(cls: ClassSymbol)(using Context): Unit =
        def recur(cs: List[ClassSymbol]): Unit =
            match cs:
            case c :: cs1:
                for c1 in cs1:
                    if not c.derivesFrom(c1) and not c1.derivesFrom(c):
                        report.error(em"{cls} inherits two unrelated classifier traits: {c} and {c1}", cls.srcPos)
                recur(cs1)
            case Nil: ()

        recur(cls.baseClasses.filter(_.isClassifiedCapabilityClass).distinct)

    # ------ Checks to run after main capture checking --------------------------

    private val todoAtPostCheck = new mutable.ListBuffer[Context => Unit]
    """ A list of actions to perform at postCheck"""

    private def checkWellformed(parent: Type, ann: RetainingAnnotation, tpt: Tree)(using Context): Unit =
        """ If `tp` is a capturing type, check that all references it mentions have non-empty
            capture sets.
            Also: warn about redundant capture annotations.
            This check is performed after capture sets are computed in phase cc.
            Note: We need to perform the check on the original annotation rather than its
            capture set since the conversion to a capture set already eliminates redundant elements.
            @param parent   the parent of the capturing type
            @param ann      the original retains annotation
            @param tpt      the tree for which an error or warning should be reported
        """
        capt.println(i"checkWF post {parent} {ann.retainedType} in {tpt}")
        try:
            val retained = ann.retainedType.retainedElements.toArray
            for i in 0 `until` retained.length:
                val ref = retained(i)
                def pos = tpt.srcPos

                def check(others: CaptureSet, dom: Type | CaptureSet): Unit =
                    if others.accountsFor(ref):
                        report.warning(em"redundant capture: {dom} already accounts for {ref}", pos)

                # Capability classes don't have their implied capture set yet, so
                # they would be seen as pure
                if not ref.coreType.derivesFrom(defn.Caps_Capability) and not ref.coreType.derivesFromCapSet:
                    if ref.captureSetOfInfo.elems.isEmpty:
                        match ref:
                        case (ref: DerivedCapability) if ref.core.isTracked: ()
                        # an empty projection (`.only[C]`/`.except[C]`) of a tracked ref denotes {}
                        case _:
                            # a plain reference with an empty capture set, or a projection
                            # of an untracked core, is vacuous
                            report.error(em"{ref} cannot be tracked since its capture set is empty", pos)
                    else:
                        check(parent.captureSet, parent)

                        val others =
                            [r for j in 0 `until` retained.length if j != i for r = retained(j) if not r.isTerminalCapability]

                        val remaining = CaptureSet(*others)
                        if remaining.accountsFor(ref):
                            # Elements that `ref` subsumes but not vice versa, such as projections of `ref`,
                            # are redundant themselves. They should not make `ref` redundant together, as in
                            # `{x, x.only[C], x.except[C]}`, since dropping `ref` would keep the pieces
                            # instead of the whole.
                            val notBelow = others.filterNot(r => ref.subsumes(r) and not r.subsumes(ref))
                            val dom = if notBelow.length == others.length: remaining else: CaptureSet(*notBelow)
                            if (dom `eq` remaining) or dom.accountsFor(ref):
                                report.warning(em"redundant capture: {dom} already accounts for {ref}", pos)
        except IllegalCaptureRef as ex:
            report.error(em"Illegal capture reference: {ex.getMessage}", tpt.srcPos)
    end checkWellformed

    private def checkWellformedLater(parent: Type, ann: RetainingAnnotation, tpt: Tree)(using Context): Unit =
        """ Check well formed at post check time. We need to wait until after
            recheck because we find out only then whether capture sets are empty or
            capabilities are redundant.
        """
        if not tpt.span.isZeroExtent and enclosingInlineds.isEmpty:
            todoAtPostCheck += (ctx1 => checkWellformed(parent, ann, tpt)(using ctx1.withOwner(ctx.owner)))

    def postCheck()(using Context): Unit =
        """ Run all well formedness tests that were deferred to post check"""
        for chk in todoAtPostCheck: chk(ctx)
        todoAtPostCheck.clear()
end Setup
