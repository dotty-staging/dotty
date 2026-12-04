# package dotty.tools
# package dotc
# package transform
from .dotty.tools.dotc.ast import Trees, tpd, untpd, TreeTypeMap
from .dotty.tools.dotc.ast.Desugar import desugar
from scala.collection import mutable
from .core import *
from .core.GadtConstraint import GadtState
from .dotty.tools.dotc.typer import Checking
from .dotty.tools.dotc.inlines import Inlines
from .dotty.tools.dotc.typer import VarianceChecker
from .typer.ErrorReporting import errorTree
from .Types import *
from .Contexts import *
from .Names import *
from .Flags import *
from .DenotTransformers import *
from .Phases import *
from .SymDenotations import *
from .StdNames import *
from .Annotations import *
from .Trees import *
from .Scopes import *
from .Decorators import *
from .Symbols import *
from .NameOps import *
from .ContextFunctionResults import annotateContextResults
from .config.Printers import typr
from .config import Feature
from .util import SrcPos, Stats
from .reporting import *
from .reporting.messages import ConstructorProxyNotValue, ContextBoundCompanionNotValue, DummyCaptureParamNotValue, IllegalUnrollPlacement
from .NameKinds import WildcardParamName, TempResultName
from .typer.Applications import spread, HasSpreads
from .typer.Implicits import SearchFailureType
from .Constants import Constant
from .cc import *
from .cc.CaptureOps import CleanupRetains, FunctionOrMethod
from .dotty.tools.dotc.transform.MacroAnnotations import hasMacroAnnotation
from .dotty.tools.dotc.core.NameKinds import DefaultGetterName
from .ast import TreeInfo
from .dotty.tools.dotc.cc.CaptureOps import derivedFunctionOrMethod
from .dotty.tools.dotc.core.NameKinds import ContextBoundParamName

object PostTyper:
    val name: String = "posttyper"
    val description: String = "additional checks and cleanups after type checking"

open class PostTyper extends MacroTransform, InfoTransformer:
    """ A macro transform that runs immediately after typer and that performs the following functions:

        (1) Add super accessors (@see SuperAccessors)

        (2) Convert parameter fields that have the same name as a corresponding
            public parameter field in a superclass to a forwarder to the superclass
            field (corresponding = super class field is initialized with subclass field)
            @see forwardParamAccessors.

        (3) Add synthetic members (@see SyntheticMembers)

        (4) Check that `New` nodes can be instantiated, and that annotations are valid

        (5) Convert all trees representing types to TypeTrees.

        (6) Check the bounds of AppliedTypeTrees

        (7) Insert `.package` for selections of package object members

        (8) Replaces self references by name with `this`

        (9) Adds SourceFile annotations to all top-level classes and objects

        (10) Adds Child annotations to all sealed classes

        (11) Minimizes `call` fields of `Inlined` nodes to just point to the toplevel
             class from which code was inlined.

        The reason for making this a macro transform is that some functions (in particular
        super and protected accessors and instantiation checks) are naturally top-down and
        don't lend themselves to the bottom-up approach of a mini phase. The other two functions
        (forwarding param accessors and synthetic methods) only apply to templates and fit
        mini-phase or subfunction of a macro phase equally well. But taken by themselves
        they do not warrant their own group of miniphases before pickling.
    """
    private val thisPhase: {self} = self
    from .tpd import *
    override open def phaseName: String = PostTyper.name
    override open def description: String = PostTyper.description

    override open def checkPostCondition(tree: tpd.Tree)(using Context): Unit =
        match tree:
        case (tree: ValOrDefDef): assert(not tree.symbol.signature.isUnderDefined)
        case _: ()

    override open def changesMembers: Boolean = True  # the phase adds super accessors and synthetic members

    override open def changesParents: Boolean =
        """Serializable and AbstractFunction1 are added for companion objects of case classes in scala2-library"""
        if not initContextCalled:
            raise new Exception("Calling changesParents before initContext, should call initContext first")
        compilingScala2StdLib

    override open def transformPhase(using Context): Phase = thisPhase.next
    open def newTransformer(using Context): Transformer = new PostTyperTransformer

    override open def runOn(units: List[CompilationUnit])(using runCtx: Context): List[CompilationUnit] =
        if Feature.ccEnabledSomewhere: SafeRefs.init()(using ctx.withPhase(thisPhase))
        super.runOn(units)

    override open def run(using Context): Unit =
        unit = ctx.compilationUnit
        if Feature.safeEnabled:
            # Check safe refs before PostTyper's run since that way Inline calls have not
            # yet been replaced with InlineCallTraces.
            SafeRefs.checker.traverse(unit.tpdTree)
        super.run

    private var initContextCalled := False
    """Used to check that `changesParents` is called after `initContext`.

       This contract is easy to break and results in subtle bugs.
    """

    private var compilingScala2StdLib := False

    override open def initContext(ctx: FreshContext): Unit =
        initContextCalled := True
        compilingScala2StdLib := Feature.shouldBehaveAsScala2(using ctx)

    private val closuresNeedingExplicify = mutable.Set.empty[Symbol]
    """ The anonymous function symbols that need an explicified result type
        if their right hand side is also a closure. This is the case if
        the closure's type forms part of the type of a valdef or defdef
        that has a polymorphic closure type.
    """

    open val superAcc: SuperAccessors = new SuperAccessors(thisPhase)
    open val synthMbr: SyntheticMembers = new SyntheticMembers(thisPhase)
    open val beanProps: BeanProperties = new BeanProperties(thisPhase)

    private def newPart(tree: Tree): Option[New] =
        match methPart(tree):
        case Select(nu: New, _): Some(nu)
        case _: `None`

    # TODO fill in
    private def checkValidJavaAnnotation(annot: Tree)(using Context): Unit = ()

    open class PostTyperTransformer extends Transformer:
        private var inJavaAnnot: Boolean := False

        private val seenUnrolledMethods: util.EqHashMap[Symbol, Boolean] =
            new util.EqHashMap[Symbol, Boolean]

        private var noCheckNews: Set[New] := Set.empty

        open def isValidUnrolledMethod(method: Symbol, origin: SrcPos)(using Context): Boolean =
            seenUnrolledMethods.getOrElseUpdate(method, local:
                isCtor = method.isConstructor
                if method.name.`is`(DefaultGetterName): False  # not an error, but not an expandable unrolled method
                else if method.isLocal or not method.isEffectivelyFinal or isCtor and method.owner.`is`(Trait) or method.owner.companionClass.`is`(CaseClass) and (method.name == nme.apply or method.name == nme.fromProduct) or method.owner.`is`(CaseClass) and method.name == nme.copy:
                    report.error(IllegalUnrollPlacement(Some(method)), origin)
                    False
                else: True
            )

        open def withNoCheckNews[T](ts: List[New])(op: => T): T =
            saved = noCheckNews
            noCheckNews ++= ts
            try: op
            finally: noCheckNews := saved

        open def isCheckable(t: New): Boolean = not inJavaAnnot and not noCheckNews.contains(t)

        private def forwardParamAccessors(impl: Template)(using Context): Unit =
            """ Mark parameter accessors that are aliases of like-named parameters
                in their superclass with SuperParamAlias.
                This info is used in phase ParamForwarding
            """
            match impl.parents:
            case Apply(fn, superArgs) :: _ as superCall if superArgs.nonEmpty and fn.symbol.isPrimaryConstructor:
                match fn.tpe.widen:
                case MethodType(superParamNames):
                    for case (stat: ValDef) in impl.body:
                        sym = stat.symbol
                        if sym.isAllOf(PrivateParamAccessor, butNot = Mutable) and not sym.info.isInstanceOf[ExprType]:  # val-parameters cannot be call-by name, so no need to try to forward to them
                            idx = superArgs.indexWhere(_.symbol == sym)
                            if idx >= 0 and superParamNames(idx) == stat.name:
                                # Supercall to like-named parameter.
                                # Having it have the same name is needed to maintain correctness in presence of subclassing
                                # if you would use parent param-name `a` to implement param-field `b`
                                # overriding field `b` will actually override field `a`, that is wrong!
                                typr.println(i"super alias: {sym.showLocated}")
                                sym.setFlagFrom(thisPhase, SuperParamAlias)
                case _: ()
            case _: ()

        private def copySymbols(tree: Tree)(using Context) =
            """ Returns a copy of the given tree with all symbols fresh.

                Used to guarantee that no symbols are shared between trees in different
                annotations.
            """
            Stats.trackTime("Annotations copySymbols"):
                ttm =
                    new TreeTypeMap:
                        override def withMappedSyms(syms: List[Symbol]) = withMappedSyms(syms, mapSymbols(syms, self, True))

                ttm(tree)

        private def transformAnnotTree(annot: Tree)(using Context): Tree =
            """ Transforms the given annotation tree."""
            saved = inJavaAnnot
            inJavaAnnot := annot.symbol.`is`(JavaDefined)
            if (inJavaAnnot): checkValidJavaAnnotation(annot)
            try:
                annotCtx = if annot.hasAttachment(untpd.RetainsAnnot): ctx.addMode(Mode.InCaptureSet) else: ctx
                transform(annot)(using annotCtx)
            finally: inJavaAnnot := saved

        private def transformAnnot(annot: Annotation)(using Context): Annotation =
            tree1 =
                match annot:
                case (_: BodyAnnotation): annot.tree
                case _: copySymbols(annot.tree)

            annot.derivedAnnotation(transformAnnotTree(tree1))

        private def transformAnnotsIn(using Context) =
            """ Transforms all annotations in the given type."""
            new TypeMap:
                def apply(tp: Type) =
                    match tp:
                    case AnnotatedType(parent, annot) as tp:
                        tp.derivedAnnotatedType(mapOver(parent), transformAnnot(annot))
                    case _: mapOver(tp)

        private def processMemberDef(tree: Tree)(using Context): {tree} =
            sym = tree.symbol
            Checking.checkValidOperator(sym)
            sym.transformAnnotations(transformAnnot)
            sym.defTree := tree
            tree

        private def registerIfUnrolledParam(sym: Symbol)(using Context): Unit =
            if sym.hasAnnotation(defn.UnrollAnnot) and isValidUnrolledMethod(sym.owner, sym.sourcePos):
                cls = sym.enclosingClass
                additions = Array(cls, cls.linkedClass).filter(_ != NoSymbol)
                ctx.compilationUnit.unrolledClasses ++= additions

        private def processValOrDefDef(tree: Tree)(using Context): {tree} =
            sym = tree.symbol
            match tree:
            case (tree: ValOrDefDef) if not sym.`is`(Synthetic):
                checkInferredWellFormed(tree.tpt)
                if sym.`is`(Method):
                    if sym.isSetter: sym.keepAnnotationsCarrying(thisPhase, Set(defn.SetterMetaAnnot))
                    if sym.isOneOf(GivenOrImplicit):
                        cls = sym.info.finalResultType.classSymbol
                        if cls.isOneOf(GivenOrImplicit):
                            sym.updateAnnotationsAfter(
                                thisPhase,
                                atPhase(thisPhase)(cls.annotationsCarrying(Set(defn.CompanionMethodMetaAnnot))) ++ sym.annotations
                            )
                else if sym.`is`(Param):
                    registerIfUnrolledParam(sym)
                    sym.keepAnnotationsCarrying(thisPhase, Set(defn.ParamMetaAnnot), orNoneOf = defn.NonBeanMetaAnnots)
                else if sym.`is`(ParamAccessor):
                    sym.keepAnnotationsCarrying(
                        thisPhase,
                        Set(defn.GetterMetaAnnot, defn.FieldMetaAnnot),
                        andAlso = defn.NonBeanParamAccessorAnnots
                    )
                else:
                    sym.keepAnnotationsCarrying(
                        thisPhase,
                        Set(defn.GetterMetaAnnot, defn.FieldMetaAnnot),
                        orNoneOf = defn.NonBeanMetaAnnots
                    )
                # Allow scala.reflect.materializeClassTag to be able to compile scala/reflect/package.scala
                # This should be removed on Scala 3.x
                if sym.isScala2Macro and not ctx.settings.XignoreScala2Macros.value and sym != defn.StringContext_raw and sym != defn.StringContext_f and sym != defn.StringContext_s:
                    if not sym.owner.unforcedDecls.exists(p => not p.isScala2Macro and p.name == sym.name and p.signature == sym.signature) and sym.owner != defn.ReflectPackageClass:
                        report.error("No Scala 3 implementation found for this Scala 2 macro.", tree.srcPos)
            case _: ()
            processMemberDef(tree)

        private def checkInferredWellFormed(tree: Tree)(using Context): Unit =
            match tree:
            # don't check TypeTrees with non-zero extent;
            # these are derived from explicit types

            # don't check if errors were already reported; this avoids follow-on errors
            # for inferred types if explicit types are already ill-formed
            case (tree: TypeTree) if tree.span.isZeroExtent and not ctx.reporter.errorsReported:
                Checking.checkAppliedTypesIn(tree)
            case _: ()

        private def transformSelect(tree: Select, targs: List[Tree])(using Context): Tree =
            qual = tree.qualifier
            match qual.symbol.moduleClass.denot:
            case (pkg: PackageClassDenotation):
                pobj = pkg.packageObjFor(tree.symbol)
                if (pobj.exists):
                    return transformSelect(cpy.Select(tree)(qual.select(pobj).withSpan(qual.span), tree.name), targs)
            case _: ()
            tree1 = super.transform(tree)
            match constToLiteral(tree1):
            case (_: Literal): tree1
            case _: superAcc.transformSelect(tree1, targs)

        private def normalizeTypeArgs(tree: TypeApply)(using Context): TypeApply =
            match tree.tpe:
            case (pt: PolyType): #[ wait for more arguments coming ]# tree
            case _:
                def decompose(tree: TypeApply): (Tree, List[Tree]) =
                    match tree.fun:
                    case (fun: TypeApply):
                        val (tycon, args) = decompose(fun)
                        (tycon, args ++ tree.args)
                    case _: (tree.fun, tree.args)

                def reorderArgs(pnames: List[Name], namedArgs: List[NamedArg], otherArgs: List[Tree]): List[Tree] =
                    match pnames:
                    case pname :: pnames1:
                        match namedArgs.partition(_.name == pname):
                        case (NamedArg(_, arg) :: _, namedArgs1): arg :: reorderArgs(pnames1, namedArgs1, otherArgs)
                        case _:
                            val otherArg :: otherArgs1 = (otherArgs: @unchecked)
                            otherArg :: reorderArgs(pnames1, namedArgs, otherArgs1)
                    case nil:
                        assert(namedArgs.isEmpty and otherArgs.isEmpty)
                        Nil

                val (tycon, args) = decompose(tree)
                match tycon.tpe.widen:
                case (tp: PolyType) if args.exists(isNamedArg):
                    val (namedArgs, otherArgs) = args.partition(isNamedArg)
                    args1 = reorderArgs(tp.paramNames, namedArgs.asInstanceOf[List[NamedArg]], otherArgs)
                    TypeApply(tycon, args1).withSpan(tree.span).withType(tree.tpe)
                case _: tree

        private def markInferred(tpt: Tree)(using Context): Tree =
            """ Under cc, mark the type of InferredTypeTree arguments of inline method
                with a @caps.inferred annotation. This tells Setup to prepare the marked
                types in the body of the inline expansion as inferred types.
            """
            match tpt:
            case NamedArg(id, arg): cpy.NamedArg(tpt)(id, markInferred(arg))
            case (tpt: InferredTypeTree):
                TypeTree(AnnotatedType(tpt.tpe, Annotation(defn.InferredAnnot, tpt.span))).withSpan(tpt.span)
            case _: tpt

        open def checkUsableAsValue(tree: Tree)(using Context): Tree =
            def unusable(msg: Symbol => Message) = errorTree(tree, msg(tree.symbol))
            sym = tree.symbol
            if sym.`is`(PhantomSymbol):
                if sym.isDummyCaptureParam: unusable(DummyCaptureParamNotValue(_))
                else: unusable(ConstructorProxyNotValue(_))
            else if sym.isContextBoundCompanion: unusable(ContextBoundCompanionNotValue(_))
            else: tree

        open def checkStableSelection(tree: Tree)(using Context): Unit =
            def check(qual: Tree) =
                if not qual.tpe.isStable:
                    report.error(em"Parameter untupling cannot be used for call-by-name parameters", tree.srcPos)

            match appliedCore(closureBody(tree)):
            case Select(qual, _): check(qual)

        # simple select _n                    Select(qual, _n)
        # generic select .apply[T](n)         Apply(TypeApply(Select(qual, _), _), _)
        # context closure x ?=> f(using x)    Block(List(DefDef($anonfun, _, _, Apply(Select(Select(qual, _n), _), _)))

        open def checkNotPackage(tree: Tree)(using Context): Tree =
            if not tree.symbol.`is`(Package): tree
            else: errorTree(tree, em"{tree.symbol} cannot be used as a type")

        private def makeOverrideTypeDeclared(symbol: Symbol, tpt: Tree)(using Context): Tree =
            """ Make result types of ValDefs and DefDefs that override some other definitions
                declared types rather than InferredTypes. This is necessary since we otherwise
                clean retains annotations from such types. But for an overriding symbol the
                retains annotations come from the explicitly declared parent types, so should
                be kept.
                TODO: If the overridden type is an InferredType, we should probably clean retains
                from both types as well.
            """
            match tpt:
            case (tpt: InferredTypeTree) if Feature.ccEnabled and symbol.allOverriddenSymbols.hasNext:
                TypeTree(tpt.tpe, inferred = False).withSpan(tpt.span).withAttachmentsFrom(tpt)
            case _: tpt

        private def explicifyTpt(tree: ValOrDefDef)(using Context): Tree =
            """ Under ccEnabled, If the (return-) type of the ValDef or DefDef is an InferredType,
                make (some parts of) it non-inferred types so that embedded retains annotations
                are kept. Specifically:
                 (1) If definition overrides some other declaration, make its type non-inferred.
                     For an overriding symbol the retains annotations come from the explicitly
                     declared parent types, so should be kept.
                 (2) If the definition is not a closure, but its right hand side is a
                     closure, make all parameter types corresponding to nested closures
                     non-inferred by adding `@caps.declared` annotations.
                     In this case we need to keep references to bound capset variables in retains
                     clauses of subsequent parameters.
                 (3) If the definition is a closure that is a curried result of the
                     right hand side of a defininition meeting condition (2), also make
                     its parameter types non-inferred as specified by (2).
            """
            match tree.tpt:
            case (tpt: InferredTypeTree) if Feature.ccEnabled:
                if tree.symbol.allOverriddenSymbols.hasNext: #[ (1) ]# tpd.cpy.TypeTree(tpt)(inferred = False)
                else:
                    match tree.rhs:
                    case closureDef(mdef) if not tree.symbol.isAnonymousFunction or closuresNeedingExplicify.remove(tree.symbol):  # (2)  # (3)
                        tpe1 = makeFormalsDeclared(tpt.tpe, tree.rhs)
                        if tpe1 `ne` tpt.tpe: TypeTree(tpe1, inferred = True).withSpan(tree.span).withAttachmentsFrom(tpt)
                        else: tpt
                    case _: tpt
            case tpt: tpt

        private def makeFormalsDeclared(tp: Type, rhs: Tree)(using Context): Type =
            """ Insert a `@caps.declared` annotation on all parameter infos
                of a function type `tp` corresponding to a closure `rhs` that contain
                a "retains" annotation. TypeBound infos of type parameters get
                a `@caps.declared` on each bound that contains a "retains" annotation.
            """
            match rhs:
            case closureDef(mdef):
                closuresNeedingExplicify += mdef.symbol

                def makeFormalDeclared(formal: Type)(using Context): Type =
                    match formal:
                    case TypeBounds(lo, hi) as formal:
                        formal.derivedTypeBounds(makeFormalDeclared(lo), makeFormalDeclared(hi))
                    case _:
                        cleanup = CleanupRetains()
                        cleanup(formal)  # only used for setting cleanup.retainsFound as a side effect
                        if cleanup.retainsFound and not formal.hasAnnotation(defn.DeclaredAnnot):
                            AnnotatedType(formal, Annotation(defn.DeclaredAnnot, rhs.span))
                        else: formal

                match tp:
                case FunctionOrMethod(formals, res):
                    rhs1 =
                        match formals:
                        case (_: TypeBounds) :: _: rhs
                        case _: mdef.rhs

                    formals1 = formals.mapConserve(makeFormalDeclared)
                    tp.derivedFunctionOrMethod(formals1, makeFormalsDeclared(res, rhs1))
                case _: tp
            case _: tp

        private def evalSpreadsOnce(trees: List[Tree])(within: List[Tree] => Tree)(using Context): Tree =
            """ If one of `trees` is a spread of an expression that is not idempotent, lift out all
                non-idempotent expressions (not just the spreads) and apply `within` to the resulting
                pure references. Otherwise apply `within` to the original trees.
            """
            if:
                trees.exists:
                    case spread(elem): not (exprPurity(elem) >= TreeInfo.Idempotent)
                    case _: False
            :
                lifted = new mutable.ListBuffer[ValDef]

                def liftIfImpure(tree: Tree): Tree =
                    match tree:
                    case Apply(fn, args) as tree if fn.symbol == defn.spreadMethod:
                        cpy.Apply(tree)(fn, args.mapConserve(liftIfImpure))
                    case _ if tpd.exprPurity(tree) >= TreeInfo.Idempotent: tree
                    case _:
                        vdef = SyntheticValDef(TempResultName.fresh(), tree).withSpan(tree.span)
                        lifted += vdef
                        Ident(vdef.namedType).withSpan(tree.span)

                pureTrees = trees.mapConserve(liftIfImpure)
                Block(lifted.toList, within(pureTrees))
            else: within(trees)

        private def flattenSpreads[T](tree: SeqLiteral)(using Context): Tree =
            """ Translate sequence literal containing spread operators. Example:

                  val xs, ys: List[Int]
                  [1, xs*, 2, ys*]

                Here the sequence literal is translated at typer to

                  [1, spread(xs), 2, spread(ys)]

                This then translates to

                  scala.runtime.VarArgsBuilder.ofInt(2 + xs.length + ys.length)
                    .add(1)
                    .addSeq(xs)
                    .add(2)
                    .addSeq(ys)

                 The reason for doing a two-step typer/postTyper translation is that
                 at typer, we don't have all type variables instantiated yet.
            """
            val SeqLiteral(rawElems, elemtpt) = tree
            elemType = elemtpt.tpe
            elemCls = elemType.classSymbol
            evalSpreadsOnce(rawElems): elems =>
                lengthCalls =
                    elems.collect:
                        case spread(elem): elem.select(nme.length)

                val singleElemCount: Tree = Literal(Constant(elems.length - lengthCalls.length))

                totalLength =
                    lengthCalls.foldLeft(singleElemCount)((acc, len) => acc.select(defn.Int_+).appliedTo(len))

                def makeBuilder(name: String) = ref(defn.VarArgsBuilderModule).select(name.toTermName)

                builder =
                    if defn.ScalaValueClasses().contains(elemCls): makeBuilder(s"of{elemCls.name}")
                    else if elemCls.derivesFrom(defn.ObjectClass): makeBuilder("ofRef").appliedToType(elemType)
                    else: makeBuilder("generic").appliedToType(elemType)

                elems.foldLeft(builder.appliedTo(totalLength)): (bldr, elem) =>
                    match elem:
                    case spread(arg):
                        if arg.tpe.derivesFrom(defn.SeqClass): bldr.select("addSeq".toTermName).appliedTo(arg)
                        else: bldr.select("addArray".toTermName).appliedTo(arg.ensureConforms(defn.ArrayOf(elemType)))
                    case _: bldr.select("add".toTermName).appliedTo(elem)
                .select("result".toTermName).appliedToNone
        end flattenSpreads

        override open def transform(tree: Tree)(using Context): Tree =
            printOnAssertionError(i"error while transforming {tree}"):
                match tree:
                # TODO move CaseDef case lower: keep most probable trees first for performance
                case CaseDef(pat, _, _):
                    gadtCtx =
                        match pat.getAttachment(typer.Typer.InferredGadtConstraints):
                        case Some(gadt): ctx.fresh.setGadtState(GadtState(gadt))
                        case `None`: ctx

                    super.transform(tree)(using gadtCtx)
                case (tree: Ident):
                    if tree.isType: checkNotPackage(tree)
                    else:
                        registerNeedsInlining(tree)
                        tree1 = checkUsableAsValue(tree)
                        match tree1.tpe:
                        case (tpe: ThisType): This(tpe.cls).withSpan(tree.span)
                        case _: tree1
                case Select(qual, name) as tree:
                    registerNeedsInlining(tree)
                    if name.isTypeName:
                        Checking.checkRealizable(qual.tpe, qual.srcPos)
                        withMode(Mode.Type)(super.transform(checkNotPackage(tree)))
                    else:
                        match checkUsableAsValue(tree):
                        case (tree1: Select): transformSelect(tree1, Nil)
                        case tree1: tree1
                case (app: Apply):
                    methType = app.fun.tpe.widen.asInstanceOf[MethodType]
                    if (methType.hasErasedParams):
                        for (arg, isErased) in app.args.lazyZip(methType.paramErasureStatuses):
                            if isErased:
                                if methType.isResultDependent: Checking.checkRealizable(arg.tpe, arg.srcPos, "erased argument")

                    def app1 =
                        # reverse order of transforming args and fun. This way, we get a chance to see other
                        # well-formedness errors before reporting errors in possible inferred type args of fun.
                        args1 = transform(app.args)
                        cpy.Apply(app)(transform(app.fun), args1)

                    match methPart(app):
                    case Select(nu: New, nme.CONSTRUCTOR) if isCheckable(nu):
                        # need to check instantiability here, because the type of the New itself
                        # might be a type constructor.
                        def checkClassType(tpe: Type, stablePrefixReq: Boolean) =
                            ctx.typer.checkClassType(
                                tpe,
                                tree.srcPos,
                                traitReq = False,
                                stablePrefixReq = stablePrefixReq,
                                refinementOK = Feature.enabled(Feature.modularity)
                            )

                        checkClassType(tree.tpe, stablePrefixReq = True)
                        if not nu.tpe.isLambdaSub:
                            # Check the constructor type as well; it could be an illegal singleton type
                            # which would not be reflected as `tree.tpe`
                            checkClassType(nu.tpe, stablePrefixReq = False)
                        Checking.checkInstantiable(tree.tpe, nu.tpe, nu.srcPos)
                        withNoCheckNews(nu :: Nil)(app1)
                    case _: app1
                case UnApply(fun, implicits, patterns):
                    # Reverse transform order for the same reason as in `app1` above.
                    patterns1 = transform(patterns)
                    tree1 = cpy.UnApply(tree)(transform(fun), transform(implicits), patterns1)
                    # The pickling of UnApply trees uses the tpe of the tree,
                    # so we need to clean retains from it here
                    tree1.withType(transformAnnotsIn(CleanupRetains()(tree1.tpe)))
                case (tree: TypeApply):
                    if tree.symbol == defn.QuotedTypeModule_of: ctx.compilationUnit.needsStaging := True
                    registerNeedsInlining(tree)
                    CrossVersionChecks.checkSignaturePolymorphicCast(tree)
                    val TypeApply(fn, args) as tree1 = normalizeTypeArgs(tree)
                    for arg in args: checkInferredWellFormed(arg)
                    if (fn.symbol != defn.ChildAnnot.primaryConstructor):
                        # Make an exception for ChildAnnot, which should really have AnyKind bounds
                        Checking.checkBounds(args, fn.tpe.widen.asInstanceOf[PolyType])

                    args1 =
                        if Feature.ccEnabled and fn.symbol.isInlineMethod: transform(args).mapConserve(markInferred)
                        else: transform(args)

                    fn1 =
                        match fn:
                        case (sel: Select): transformSelect(sel, args1)  # skip the checkUsableAsValue of normal transform
                        case _: transform(fn)

                    cpy.TypeApply(tree1)(fn1, args1)
                case Inlined(call, bindings, expansion) as tree if not tree.inlinedFromOuterScope:
                    pos = call.sourcePos
                    CrossVersionChecks.checkRef(call.symbol, pos)
                    # Transform the (otherwise discarded) `call` for its checking side effects
                    # only (e.g. `Checking.checkBounds` on type arguments, see i17168). The result
                    # is thrown away — the next line rebuilds the node with a minimal `callTrace`.
                    # We skip this when already transforming a discarded `call` (Mode.NoInline):
                    # chained transparent inline operations nest each `Inlined` node's full
                    # expansion inside the next node's `call`, so re-transforming nested calls
                    # makes the work grow exponentially with the chain length (see i25728). The
                    # type arguments of nested calls are still checked when those nodes are reached
                    # through the kept `expansion` below.
                    if not ctx.mode.`is`(Mode.NoInline): withMode(Mode.NoInline)(transform(call))
                    callTrace = Inlines.inlineCallTrace(call.symbol, pos)(using ctx.withSource(pos.source))
                    cpy.Inlined(tree)(
                        callTrace,
                        transformSub(bindings),
                        transform(expansion)(using inlineContext(tree))
                    )
                case (templ: Template):
                    Checking.checkPolyFunctionExtension(templ)
                    withNoCheckNews(templ.parents.flatMap(newPart)):
                        forwardParamAccessors(templ)
                        synthMbr.addSyntheticMembers:
                            beanProps.addBeanMethods(superAcc.wrapTemplate(templ)(super.transform(_).asInstanceOf[Template]))
                case (tree: ValDef):
                    annotateExperimentalCompanion(tree.symbol)
                    registerIfHasMacroAnnotations(tree)
                    tree1 = cpy.ValDef(tree)(tpt = explicifyTpt(tree))
                    if tree1.removeAttachment(desugar.UntupledParam).isDefined: checkStableSelection(tree.rhs)
                    processValOrDefDef(super.transform(tree1))
                case (tree: DefDef):
                    registerIfHasMacroAnnotations(tree)
                    annotateContextResults(tree)
                    tree1 = cpy.DefDef(tree)(tpt = explicifyTpt(tree))
                    processValOrDefDef(superAcc.wrapDefDef(tree1)(super.transform(tree1).asInstanceOf[DefDef]))
                case (tree: TypeDef):
                    sym = tree.symbol
                    registerIfHasMacroAnnotations(tree)
                    if (sym.isClass):
                        VarianceChecker.check(tree)
                        annotateExperimentalCompanion(sym)
                        checkMacroAnnotation(sym)
                        if sym.isOneOf(GivenOrImplicit):
                            sym.keepAnnotationsCarrying(
                                thisPhase,
                                Set(defn.CompanionClassMetaAnnot),
                                orNoneOf = defn.MetaAnnots
                            )
                        match tree.rhs:
                        case (impl: Template):
                            for parent in impl.parents:
                                Checking.checkTraitInheritance(parent.tpe.classSymbol, sym.asClass, parent.srcPos)

                                # Constructor parameters are in scope when typing a parent.
                                # While they can safely appear in a parent tree, to preserve
                                # soundness we need to ensure they don't appear in a parent
                                # type (#16270). We can strip any refinement of a parent type since
                                # these refinements are split off from the parent type constructor
                                # application `parent` in Namer and don't show up as parent types
                                # of the class.
                                illegalRefs =
                                    parent.tpe.dealias.stripRefinement.namedPartsWith: p =>
                                        p.symbol.`is`(ParamAccessor) and (p.symbol.owner `eq` sym)

                                if illegalRefs.nonEmpty:
                                    report.error(
                                        em"The type of a class parent cannot refer to constructor parameters, but {parent.tpe} refers to {illegalRefs.map(_.name.show).mkString(",")}",
                                        parent.srcPos
                                    )
                    else:
                        if not sym.`is`(Param) and not sym.owner.isOneOf(AbstractOrTrait):
                            Checking.checkGoodBounds(tree.symbol)
                        # Delete all context bound companions of this TypeDef
                        if sym.owner.isClass and sym.hasAnnotation(defn.WitnessNamesAnnot):
                            decls = sym.owner.info.decls
                            for cbCompanion in decls.lookupAll(sym.name.toTermName):
                                if cbCompanion.isContextBoundCompanion: decls.openForMutations.unlink(cbCompanion)
                        match (tree.rhs, sym.info):
                        case (rhs: LambdaTypeTree, bounds: TypeBounds):
                            VarianceChecker.checkLambda(rhs, bounds)
                            if sym.isOpaqueAlias: VarianceChecker.checkLambda(rhs, TypeBounds.upper(sym.opaqueAlias))
                        case _: ()
                    processMemberDef(super.transform(scala2LibPatch(tree)))
                case (tree: Bind):
                    sym = tree.symbol
                    if sym.isType and not sym.name.`is`(WildcardParamName): Checking.checkGoodBounds(sym)
                    # Cleanup retains from the info of the Bind symbol
                    sym.copySymDenotation(info = transformAnnotsIn(CleanupRetains()(sym.info))).installAfter(thisPhase)
                    super.transform(tree)
                case (tree: New) if isCheckable(tree):
                    Checking.checkInstantiable(tree.tpe, tree.tpe, tree.srcPos)
                    super.transform(tree)
                case (tree: Closure) if not tree.tpt.isEmpty:
                    Checking.checkRealizable(tree.tpt.tpe, tree.srcPos, "SAM type")
                    super.transform(tree)
                case Annotated(annotated, annot) as tree:
                    cpy.Annotated(tree)(transform(annotated), transformAnnotTree(annot))
                case (tree: AppliedTypeTree):
                    sym = tree.tpt.symbol
                    # Ideally, this should be done by Typer, but we run into cyclic references
                    # when trying to typecheck self types which are intersections.
                    if (sym == defn.andType):  # nothing to do
                        Checking.checkNonCyclicInherited(tree.tpe, tree.args.tpes, EmptyScope, tree.srcPos)
                    else if (sym == defn.orType): ()
                    else: Checking.checkAppliedType(tree)
                    super.transform(tree)
                case SingletonTypeTree(ref):
                    if not ctx.mode.`is`(Mode.InCaptureSet): Checking.checkRealizable(ref.tpe, ref.srcPos)
                    super.transform(tree)
                case (tree: TypeBoundsTree):
                    val TypeBoundsTree(lo, hi, alias) = tree
                    if not alias.isEmpty:
                        bounds = TypeBounds(lo.tpe, hi.tpe)
                        if not bounds.contains(alias.tpe):
                            report.error(em"type {alias.tpe} outside bounds {bounds}", tree.srcPos)
                    super.transform(tree)
                case (tree: TypeTree):
                    tpe = if tree.isInferred: CleanupRetains()(tree.tpe) else: tree.tpe
                    tree.withType(transformAnnotsIn(tpe))
                case Typed(Ident(nme.WILDCARD), _): withMode(Mode.Pattern)(super.transform(tree))
                # The added mode signals that bounds in a pattern need not
                # conform to selector bounds. I.e. assume
                #     type Tree[T >: Null <: Type]
                # One is still allowed to write
                #     case x: Tree[?]
                # (which translates to)
                #     case x: (_: Tree[?])
                case MatchTypeTree(bounds, selector, cases) as m:
                    # Analog to the case above for match types
                    def transformIgnoringBoundsCheck(x: CaseDef): CaseDef =
                        withMode(Mode.Pattern)(super.transform(x)).asInstanceOf[CaseDef]

                    cpy.MatchTypeTree(tree)(
                        super.transform(bounds),
                        super.transform(selector),
                        cases.mapConserve(transformIgnoringBoundsCheck)
                    )
                case Block(_, Closure(_, _, tpt)) if ExpandSAMs.needsWrapperClass(tpt.tpe):
                    superAcc.withInvalidCurrentClass(super.transform(tree))
                case (tree: SeqLiteral) if tree.hasAttachment(HasSpreads): flattenSpreads(tree)
                case (_: Quote) | (_: QuotePattern):
                    ctx.compilationUnit.needsStaging := True
                    super.transform(tree)
                case tree: super.transform(tree)

        override open def transformStats[T](trees: List[Tree], exprOwner: Symbol, wrapResult: List[Tree] => Context ?=> T)(using Context): T =
            Checking.checkAndAdaptExperimentalImports(trees)
            super.transformStats(trees, exprOwner, wrapResult)

        private def registerNeedsInlining(tree: Tree)(using Context): Unit =
            if tree.symbol.`is`(Inline) and not Inlines.inInlineMethod and not ctx.mode.`is`(Mode.NoInline):
                ctx.compilationUnit.needsInlining := True

        private def registerIfHasMacroAnnotations(tree: DefTree)(using Context) =
            """ Check if the definition has macro annotation and sets `compilationUnit.hasMacroAnnotations` if needed."""
            if not Inlines.inInlineMethod and tree.symbol.hasMacroAnnotation:
                ctx.compilationUnit.hasMacroAnnotations := True

        private def checkMacroAnnotation(sym: Symbol)(using Context) =
            """ Check macro annotations implementations"""
            if sym.derivesFrom(defn.MacroAnnotationClass) and not sym.isStatic:
                report.error("classes that extend MacroAnnotation must not be inner/local classes", sym.srcPos)

        private def annotateExperimentalCompanion(sym: Symbol)(using Context): Unit =
            if sym.`is`(Module): ExperimentalAnnotation.copy(sym.companionClass).foreach(sym.addAnnotation)

        # It needs to run at the phase of the postTyper --- otherwise, the test of the symbols will use
        # the transformed denotation with added `Serializable` and `AbstractFunction1`.
        private def scala2LibPatch(tree: TypeDef)(using Context) =
            atPhase(thisPhase):
                sym = tree.symbol
                if compilingScala2StdLib and sym.`is`(ModuleClass):
                    # Add Serializable to companion objects of serializable classes,
                    # and add AbstractFunction1 to companion objects of case classes with 1 parameter.
                    match tree.rhs:
                    case (impl: Template):
                        var parents1 := impl.parents
                        companionClass = sym.companionClass
                        if not sym.derivesFrom(defn.SerializableClass) and companionClass.derivesFrom(defn.SerializableClass):
                            parents1 := parents1 :+ TypeTree(defn.SerializableType)
                        match argTypeOfCaseClassThatNeedsAbstractFunction1(sym):
                        case Some(args) if parents1.head.symbol.owner == defn.ObjectClass:
                            parents1 :=
                                New(defn.AbstractFunctionClass(1).typeRef).select(nme.CONSTRUCTOR).appliedToTypes(args).ensureApplied :: parents1.tail
                        case _: ()
                        impl1 = cpy.Template(impl)(parents = parents1)
                        cpy.TypeDef(tree)(rhs = impl1)
                else: tree

    #[protected]# override open def infoMayChange(sym: Symbol)(using Context): Boolean =
        compilingScala2StdLib and sym.isAllOf(ModuleClass, butNot = Package)

    open def transformInfo(tp: Type, sym: Symbol)(using Context): Type =
        match tp:
        case (info: ClassInfo):
            var parents1 := info.parents
            companionClass = sym.companionClass
            if not sym.derivesFrom(defn.SerializableClass) and companionClass.derivesFrom(defn.SerializableClass):
                parents1 := parents1 :+ defn.SerializableType
            match argTypeOfCaseClassThatNeedsAbstractFunction1(sym):
            case Some(args) if parents1.head.typeSymbol == defn.ObjectClass:
                parents1 := defn.AbstractFunctionClass(1).typeRef.appliedTo(args) :: parents1.tail
            case _: ()
            if parents1 `ne` info.parents: info.derivedClassInfo(declaredParents = parents1) else: tp
        case _: tp

    private def argTypeOfCaseClassThatNeedsAbstractFunction1(sym: Symbol)(using Context): Option[List[Type]] =
        companionClass = sym.companionClass
        if companionClass.`is`(CaseClass) and not companionClass.primaryConstructor.`is`(Private) and not companionClass.primaryConstructor.info.isVarArgsMethod:
            match sym.info.decl(nme.apply).info:
            case (info: MethodType):
                match info.paramInfos:
                case arg :: Nil: Some(arg :: info.resultType :: Nil)
                case args: `None`
            case _: `None`
        else: `None`
