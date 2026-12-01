# package dotty.tools
# package dotc
# package transform
from .core import *
from .Symbols import *
from .Contexts import *
from .Types import *
from .ContextOps import *
from .Decorators import *
from .SymDenotations import *
from .Flags import *
from .NameKinds import *
from .Denotations import Denotation, SingleDenotation
from .ast import *
from .Names import Name
from .Phases import Phase
from .DenotTransformers import DenotTransformer, IdentityDenotTransformer, SymTransformer
from .NamerOps import linkConstructorParams
from .NullOpsDecorator import stripNull
from .typer.ErrorReporting import err
from .typer.ProtoTypes import AnySelectionProto, LhsProto
from .typer.TypeAssigner import seqLitType
from .typer import ConstFold
from .reporting.Message import Note
from .config.Printers import recheckr
from .util import Property
from .StdNames import nme
from .annotation import constructorOnly
from .annotation import tailrec
from .dotty.tools.dotc.cc import boxed
from scala.collection import mutable

object Recheck:
    from .tpd import *

    val RecheckedTypes = Property.Key[util.EqHashMap[Tree, Type]]
    """ Attachment key for a toplevel tree of a unit that contains a map
        from nodes in that tree to their rechecked "new" types
    """

    def addRecheckedTypes(tree: Tree)(using Context): Tree =
        """ If tree carries a RecheckedTypes attachment, use the associated `nuTypes`
            map to produce a new tree that contains at each node the type in the
            map as the node's .tpe field
        """
        match tree.getAttachment(RecheckedTypes):
        case Some(nuTypes):
            withNuTypes =
                new TreeMap:
                    override def transform(tree: Tree)(using Context): Tree =
                        try:
                            tree1 = super.transform(tree)
                            tpe = nuTypes.lookup(tree)
                            if tpe != None: tree1.withType(tpe) else: tree1
                        except TypeError: tree

            withNuTypes.transform(tree)
        case `None`: tree

    def currentRechecker(using Context): Recheck =
        """ The currently running rechecker
            @pre   ctx.isRechecking
        """
        ctx.phase.asInstanceOf[Recheck]

    extension (sym: Symbol)(using Context):
        def updateInfo(prevPhase: DenotTransformer, newInfo: Type, newFlags: FlagSet = sym.flags, newOwner: Symbol = sym.owner): Unit =
            """ Update symbol's info to newInfo after `prevPhase`.
                Also update owner to newOwnerOrNull if it is not null.
                The update is valid until after Recheck. After that the symbol's denotation
                is reset to what it was before PreRecheck.
            """
            if (sym.info `ne` newInfo) or sym.flags != newFlags or (sym.maybeOwner `ne` newOwner):
                flags = if newInfo.isInstanceOf[LazyType]: newFlags &~ Touched else: newFlags
                sym.copySymDenotation(owner = newOwner, info = newInfo, initFlags = flags).installAfter(prevPhase)

        def isUpdatedAfter(phase: Phase) =
            """ Does symbol have a new denotation valid from phase.next that is different
                from the denotation it had before?
            """
            symd = sym.denot
            symd.validFor.firstPhaseId == phase.id + 1 and (sym.originDenotation `ne` symd)

    def mapExprType(tp: Type)(using Context): Type =
        """ Map ExprType => T to () ?=> T (and analogously for pure versions).
            Even though this phase runs after ElimByName, ExprTypes can still occur
            as by-name arguments of applied types. See note in doc comment for
            ElimByName phase. Test case is bynamefun.scala.
        """
        match tp:
        case ExprType(rt): defn.ByNameFunction(rt)
        case _: tp

    def normalizeByName(tp: Type)(using Context): Type =
        """ Normalize `=> A` types to `() ?=> A` types
             - at the top level
             - in function and method parameter types
             - under annotations
        """
        match tp.dealiasKeepAnnots:
        case (tp: ExprType): mapExprType(tp)
        case (tp: PolyType): tp.derivedLambdaType(resType = normalizeByName(tp.resType))
        case (tp: MethodType):
            tp.derivedLambdaType(
                paramInfos = tp.paramInfos.mapConserve(mapExprType),
                resType = normalizeByName(tp.resType)
            )
        case RefinedType(parent, nme.apply, rinfo) as tp if defn.isFunctionType(tp):
            tp.derivedRefinedType(parent, nme.apply, normalizeByName(rinfo))
        case defn.FunctionOf(pformals, restpe, isContextual) as tp:
            pformals1 = pformals.mapConserve(mapExprType)
            restpe1 = normalizeByName(restpe)
            if (pformals1 `ne` pformals) or (restpe1 `ne` restpe):
                defn.FunctionOf(pformals1, restpe1, isContextual)
            else: tp
        case AnnotatedType(parent, ann) as tp: tp.derivedAnnotatedType(normalizeByName(parent), ann)
        case _: tp
end Recheck

trait Recheck extends Phase, SymTransformer:
    """ A base class that runs a simplified typer pass over an already re-typed program. The pass
        does not transform trees but returns instead the re-typed type of each tree as it is
        traversed. The Recheck phase must be directly preceded by a phase of type PreRecheck.
    """
    private val thisPhase: {self} = self
    from .ast.tpd import *
    from .Recheck import *

    open def preRecheckPhase = self.prev.asInstanceOf[PreRecheck]
    """ The phase before rechecking, used to setup symbol infos."""

    open def firstPrepPhase: Phase = preRecheckPhase
    """ The first phase that pepares for rechecking. This is usually preRecheckPhase
        but could also be before. Updated symbols will snap back to their
        denotations at firestPrepPhase after rechecking.
    """

    override open def changesBaseTypes: Boolean = True
    override open def isCheckable = False

    # TODO: investigate what goes wrong we Ycheck directly after rechecking.
    # One failing test is pos/i583a.scala

    open def transformSym(symd: SymDenotation)(using Context): SymDenotation =
        """ Change denotation back to what it was before (pre-)rechecking`"""
        sym = symd.symbol

        def updatedAfter(p: Phase): Boolean =
            sym.isUpdatedAfter(p) or p != preRecheckPhase and updatedAfter(p.next)

        if updatedAfter(firstPrepPhase): atPhase(firstPrepPhase)(sym.denot.copySymDenotation()) else: symd

    #[protected]# open def run(using Context): Unit =
        ctx.base.recordRecheckPhase(self)
        rechecker = newRechecker()
        rechecker.checkUnit(ctx.compilationUnit)
        rechecker.reset()

    override open def runOn(units: List[CompilationUnit])(using runCtx: Context): List[CompilationUnit] =
        try: super.runOn(units)
        finally: preRecheckPhase.pastRecheck := True

    open def needsRecompute(tp: NamedType, lastDenotation: SingleDenotation)(using Context): Boolean =
        """ A hook to determine whether the denotation of a NamedType should be recomputed
            from its symbol and prefix, instead of just evolving the previous denotation with
            `current`. This should return true if there are complex changes to types that
            are not reflected in `current`.
        """
        False

    open val prevSelDenots = mutable.Map.empty[NamedType, Denotation]
    """ A map from NamedTypes to the denotations they had before this phase.
        Needed so that we can `reset` them after this phase.
    """

    def newRechecker()(using Context): Rechecker

    open class Rechecker(@constructorOnly ictx: Context):
        """ The typechecker pass"""
        private val ta = ictx.typeAssigner
        private val nuTypes = util.EqHashMap[Tree, Type]()

        extension [T <: Tree](tree: T):
            open def setNuType(tpe: Type): Unit =
                """ Set new type of the tree if none was installed yet and the new type is different
                    from the current type.
                """
                if nuTypes.lookup(tree) == None and (tpe `ne` tree.tpe): updNuType(tpe)

            open def updNuType(tpe: Type): Unit =
                """ Set new type of the tree unconditionally."""
                nuTypes(tree) := tpe

            open def nuType(using Context): Type =
                """ The new type of the tree, or if none was installed, the original type"""
                ntpe = nuTypes.lookup(tree)
                if ntpe != None: ntpe else: tree.tpe

            open def hasNuType: Boolean =
                """ Was a new type installed for this tree?"""
                nuTypes.lookup(tree) != None

        open def keepNuTypes(using Context): Boolean =
            """ If true, remember the new types of nodes in this compilation unit
                as an attachment in the unit's tpdTree node. By default, this is
                enabled when -Vprint:cc is set. Can be overridden.
            """
            ctx.settings.Vprint.value.containsPhase(thisPhase)

        open def resetNuTypes()(using Context): Unit = nuTypes.clear(resetToInitial = False)

        open def reset()(using Context): Unit =
            """ Reset all references in `prevSelDenots` to the denotations they had
                before this phase.
            """
            for (ref, mbr) in prevSelDenots.iterator: ref.withDenot(mbr)
            prevSelDenots.clear()

        #[protected]# open def constFold(tree: Tree, tp: Type)(using Context): Type =
            """ Constant-folded rechecked type `tp` of tree `tree`"""
            tree1 = tree.withType(tp)
            tree2 = ConstFold(tree1)
            if tree2 `ne` tree1: tree2.tpe else: tp

        open def recheckIdent(tree: Ident, pt: Type)(using Context): Type = tree.tpe

        open def recheckSelect(tree: Select, pt: Type)(using Context): Type =
            recheckSelection(
                tree,
                recheck(tree.qualifier, selectionProto(tree, pt)).widenIfUnstable,
                tree.name,
                pt
            )

        open def selectionProto(tree: Select, pt: Type)(using Context): Type =
            if tree.symbol == defn.Any_asInstanceOf: WildcardType else: AnySelectionProto

        open def recheckSelection(tree: Select, qualType: Type, name: Name, sharpen: Denotation => Denotation)(using Context): Type =
            if name.`is`(OuterSelectName): tree.tpe
            else:
                pre = ta.maybeSkolemizePrefix(qualType, name)

                mbr =
                    sharpen(qualType.findMember(name, pre, excluded = if tree.symbol.`is`(Private): EmptyFlags else: Private)).suchThat:
                        tree.symbol == _

                newType =
                    match tree.tpe:
                    case (prevType: NamedType):
                        prevDenot = prevType.denot
                        newType = qualType.select(name, mbr)
                        if (newType `eq` prevType) and (mbr.info `ne` prevDenot.info) and not prevSelDenots.contains(prevType):
                            # remember previous denot of NamedType, so that it can be reset after this phase
                            prevSelDenots(prevType) := prevDenot
                        newType
                    case _: qualType.select(name, mbr)

                constFold(tree, newType)

        #.showing(i"recheck select $qualType . $name : ${mbr.info} = $result")

        open def recheckSelection(tree: Select, qualType: Type, name: Name, pt: Type)(using Context): Type =
            """ Keep the symbol of the `select` but re-infer its type"""
            recheckSelection(tree, qualType, name, sharpen = identity[Denotation])

        open def recheckThis(tree: This, pt: Type)(using Context): Type = tree.tpe
        open def recheckSuper(tree: Super, pt: Type)(using Context): Type = tree.tpe
        open def recheckNew(tree: New, pt: Type)(using Context): Type = tree.tpe

        open def recheckBind(tree: Bind, pt: Type)(using Context): Type =
            match tree:
            case Bind(name, body):
                recheck(body, pt)
                tree.symbol.namedType

        open def recheckLabeled(tree: Labeled, pt: Type)(using Context): Type =
            match tree:
            case Labeled(bind, expr):
                val (bindType: NamedType) = (recheck(bind, pt): @unchecked)
                exprType = recheck(expr, defn.UnitType)
                bindType.symbol.info

        open def recheckValDef(tree: ValDef, sym: Symbol)(using Context): Type =
            resType = recheck(tree.tpt)

            def isUninitWildcard =
                match tree.rhs:
                case Ident(nme.WILDCARD): tree.symbol.`is`(Mutable)
                case _: False

            if tree.rhs.isEmpty or isUninitWildcard: resType else: recheck(tree.rhs, resType)

        open def recheckDefDef(tree: DefDef, sym: Symbol)(using Context): Type =
            inContext(linkConstructorParams(sym).withOwner(sym)):
                resType = recheck(tree.tpt)
                if tree.rhs.isEmpty or sym.isInlineMethod: resType else: recheck(tree.rhs, resType)

        open def recheckTypeDef(tree: TypeDef, sym: Symbol)(using Context): Type =
            recheck(tree.rhs)
            sym.typeRef

        open def recheckClassDef(tree: TypeDef, impl: Template, sym: ClassSymbol)(using Context): Type =
            recheck(impl.constr)
            impl.parents.foreach(recheck(_))
            recheck(impl._self_)
            recheckStats(impl.body)
            sym.typeRef

        private def mapJavaArgs(formals: List[Type])(using Context): List[Type] =
            """ Assuming `formals` are parameters of a Java-defined method, remap Object
                to FromJavaObject since it got lost in ElimRepeated.
                NOTE: It seems this is no longer true, and `mapJavaArgs` is not needed.
                The invocation is currently disabled in recheckApply.
            """
            tm =
                new TypeMap:
                    def apply(t: Type) =
                        match t:
                        case (t: TypeRef) if t.symbol == defn.ObjectClass: defn.FromJavaObjectType
                        case _: mapOver(t)

            formals.mapConserve(tm)

        #[protected]# open def instantiate(mt: MethodType, argTypes: List[Type], sym: Symbol)(using Context): Type =
            """ Hook for method type instantiation"""
            mt.instantiate(argTypes)

        #[protected]# open def prepareFunction(funtpe: MethodType, meth: Symbol)(using Context): MethodType =
            funtpe
        """ A hook to massage the type of an applied method"""

        #[protected]# open def recheckArg(arg: Tree, formal: Type, pref: ParamRef, app: Apply)(using Context): Type =
            recheck(arg, formal)

        #[protected]# open def recheckApplication(tree: Apply, qualType: Type, funType: MethodType, argTypes: List[Type])(using Context): Type =
            """ A hook to check all the parts of an application:
                 @param  tree      the application `fn(args)`
                 @param  qualType  if the `fn` is a select `q.m`, the type of the qualifier `q`,
                                   otherwise NoType
                 @param  funType   the method type of `fn`
                 @param  argTypes  the types of the arguments
            """
            constFold(tree, instantiate(funType, argTypes, tree.fun.symbol))

        open def recheckApply(tree: Apply, pt: Type)(using Context): Type =
            val (funtpe0, qualType) =
                match tree.fun:
                case (fun: Select):
                    qualType = recheck(fun.qualifier, selectionProto(fun, WildcardType)).widenIfUnstable
                    (recheckSelection(fun, qualType, fun.name, WildcardType), qualType)
                case _: (recheck(tree.fun), NoType)
            # reuse the tree's type on signature polymorphic methods, instead of using the (wrong) rechecked one
            funtpe1 = if tree.fun.symbol.originalSignaturePolymorphic.exists: tree.fun.tpe else: funtpe0
            match funtpe1.widen:
            case (fntpe1: MethodType):
                fntpe = prepareFunction(fntpe1, tree.fun.symbol)
                assert(fntpe.paramInfos.hasSameLengthAs(tree.args))

                formals =  # see NOTE in mapJavaArgs
                    if False and tree.symbol.`is`(JavaDefined): mapJavaArgs(fntpe.paramInfos) else: fntpe.paramInfos

                def recheckArgs(args: List[Tree], formals: List[Type], prefs: List[ParamRef]): List[Type] =
                    match args:
                    case arg :: args1:
                        argType = recheckArg(arg, normalizeByName(formals.head), prefs.head, tree)

                        formals1 =
                            if fntpe.isParamDependent: formals.tail.map(_.substParam(prefs.head, argType)) else: formals.tail

                        argType :: recheckArgs(args1, formals1, prefs.tail)
                    case Nil:
                        assert(formals.isEmpty)
                        Nil

                argTypes = recheckArgs(tree.args, formals, fntpe.paramRefs)
                recheckApplication(tree, qualType, fntpe, argTypes)
            #.showing(i"typed app $tree : $fntpe with ${tree.args}%, % : $argTypes%, % = $result")
            case tp: assert(False, i"unexpected type of {tree.fun}: {tp}")

        open def recheckTypeApply(tree: TypeApply, pt: Type)(using Context): Type =
            funtpe = recheck(tree.fun)
            match funtpe.widen:
            case (fntpe: PolyType):
                assert(fntpe.paramInfos.hasSameLengthAs(tree.args))
                argTypes = tree.args.lazyZip(fntpe.paramInfos).map(recheckTypeArg(_, _, fntpe))
                constFold(tree, fntpe.instantiate(argTypes))

        open def recheckTypeArg(arg: Tree, formal: Type, binder: PolyType)(using Context): Type =
            recheck(arg)

        open def recheckTyped(tree: Typed)(using Context): Type =
            tptType = recheck(tree.tpt)
            recheck(tree.expr, tptType)
            tptType

        open def recheckAssign(tree: Assign)(using Context): Type =
            lhsType = recheck(tree.lhs, LhsProto)
            recheck(tree.rhs, lhsType.widen)
            defn.UnitType

        #[protected]# open def avoidLocals(tp: Type, symsToAvoid: => List[Symbol])(using Context): Type =
            TypeOps.avoid(tp, symsToAvoid)

        private def recheckBlock(stats: List[Tree], expr: Tree, pt: Type)(using Context): Type =
            recheckStats(stats)
            exprType = recheck(expr, pt)
            avoidLocals(exprType, localSyms(stats).filterConserve(_.isTerm))

        open def recheckBlock(tree: Block, pt: Type)(using Context): Type =
            match tree:
            case Block((mdef: DefDef) :: Nil, closure: Closure):
                recheckClosureBlock(mdef, closure.withSpan(tree.span), pt)
            case Block(stats, expr): recheckBlock(stats, expr, pt)

        open def recheckClosureBlock(mdef: DefDef, expr: Closure, pt: Type)(using Context): Type =
            recheckBlock(mdef :: Nil, expr, pt)

        open def recheckInlined(tree: Inlined, pt: Type)(using Context): Type =
            recheckBlock(tree.bindings, tree.expansion, pt)(using inlineContext(tree))

        open def recheckIf(tree: If, pt: Type)(using Context): Type =
            recheck(tree.cond, defn.BooleanType)
            recheck(tree.thenp, pt) | recheck(tree.elsep, pt)

        open def recheckClosure(tree: Closure, pt: Type, forceDependent: Boolean = False)(using Context): Type =
            if tree.tpt.isEmpty:
                tree.meth.tpe.widen.toFunctionType(
                    tree.meth.symbol.`is`(JavaDefined),
                    alwaysDependent = forceDependent
                )
            else if defn.isByNameFunction(tree.tpt.tpe):
                val MethodType(Nil) as mt = (tree.meth.tpe.widen: @unchecked)
                cmt = ContextualMethodType(Nil, Nil, mt.resultType)
                cmt.toFunctionType(alwaysDependent = forceDependent)
            else: recheck(tree.tpt)

        open def recheckMatch(tree: Match, pt: Type)(using Context): Type =
            selectorType = recheck(tree.selector)
            casesTypes = tree.cases.map(recheckCase(_, selectorType.widen, pt))
            TypeComparer.lub(casesTypes)

        open def recheckCase(tree: CaseDef, selType: Type, pt: Type)(using Context): Type =
            recheck(tree.pat, selType)
            recheck(tree.guard, defn.BooleanType)
            recheck(tree.body, pt)

        open def recheckReturn(tree: Return)(using Context): Type =
            # Avoid local pattern defined symbols in returns from matchResult blocks
            # that are inserted by the PatternMatcher transform.
            # For regular symbols in the case branch, we already avoid them by the rule
            # for blocks since a case branch is of the form `return[MatchResultN] { ... }`
            # For source-level returns from methods, there's nothing to avoid, since the
            # result type of a method with a return must be given explicitly.
            avoidMap =
                new TypeOps.AvoidMap:
                    def toAvoid(tp: NamedType) = tp.symbol.`is`(Case) and tp.symbol.owner.isContainedIn(ctx.owner)

            # The pattern matching translation, which runs before this phase
            # sometimes instantiates return types with singleton type alternatives
            # but the returned expression is widened. We compensate by widening the expected
            # type as well. See also `widenSkolems` in `checkConformsExpr` which fixes
            # a more general problem. It turns out that pattern matching returns
            # are not checked by Ycheck, that's why these problems were allowed to slip
            # through.
            def widened(tp: Type): Type =
                match tp:
                case (tp: SingletonType): tp.widen
                case (tp: AndOrType): tp.derivedAndOrType(widened(tp.tp1), widened(tp.tp2))
                case AnnotatedType(tp1, ann) as tp: tp.derivedAnnotatedType(widened(tp1), ann)
                case _: tp

            expected = widened(tree.`from`.symbol.returnProto)
            rawType = recheck(tree.expr, expected)
            ownType = avoidMap(rawType)
            checkConforms(ownType, expected, tree)
            defn.NothingType
        end recheckReturn

        open def recheckWhileDo(tree: WhileDo)(using Context): Type =
            recheck(tree.cond, defn.BooleanType)
            recheck(tree.body, defn.UnitType)
            defn.UnitType

        open def recheckTry(tree: Try, pt: Type)(using Context): Type =
            recheckTryRest(recheck(tree.expr, pt), tree.cases, tree.finalizer, pt)

        #[protected]# open def recheckTryRest(bodyType: Type, cases: List[CaseDef], finalizer: Tree, pt: Type)(using Context): Type =
            casesTypes = cases.map(recheckCase(_, defn.ThrowableType, pt))
            finalizerType = recheck(finalizer, defn.UnitType)
            TypeComparer.lub(bodyType :: casesTypes)

        open def seqLiteralElemProto(tree: SeqLiteral, pt: Type, declared: Type)(using Context): Type =
            declared.orElse:
                match pt.stripNull().elemType:
                case NoType: WildcardType
                case (bounds: TypeBounds): WildcardType(bounds)
                case elemtp: elemtp

        open def recheckSeqLiteral(tree: SeqLiteral, pt: Type)(using Context): Type =
            declaredElemType = recheck(tree.elemtpt)
            elemProto = seqLiteralElemProto(tree, pt, declaredElemType)
            elemTypes = tree.elems.map(recheck(_, elemProto))
            seqLitType(tree, TypeComparer.lub(declaredElemType :: elemTypes))

        open def recheckTypeTree(tree: TypeTree)(using Context): Type = tree.nuType  # allows to install new types at Setup

        open def recheckAnnotated(tree: Annotated)(using Context): Type =
            match tree.tpe:
            case (tp: AnnotatedType):
                argType = recheck(tree.arg)
                tp.derivedAnnotatedType(argType, tp.annot)

        open def recheckAlternative(tree: Alternative, pt: Type)(using Context): Type =
            altTypes = tree.trees.map(recheck(_, pt))
            TypeComparer.lub(altTypes)

        open def recheckPackageDef(tree: PackageDef)(using Context): Type =
            recheckStats(tree.stats)
            NoType

        open def recheckStat(stat: Tree)(using Context): Unit = recheck(stat)

        open def recheckStats(stats: List[Tree])(using Context): Unit =
            @tailrec def traverse(stats: List[Tree])(using Context): Unit =
                match stats:
                case (imp: Import) :: rest: traverse(rest)(using ctx.importContext(imp, imp.symbol))
                case stat :: rest:
                    recheckStat(stat)
                    traverse(rest)
                case _: ()

            traverse(stats)

        open def skipRecheck(sym: Symbol)(using Context) = False
        """ A hook to prevent rechecking a ValDef or DefDef.
            Typycally used when definitions are completed on first use.
        """

        open def recheckDef(tree: ValOrDefDef, sym: Symbol)(using Context): Type =
            inContext(ctx.localContext(tree, sym)):
                match tree:
                case (tree: ValDef): recheckValDef(tree, sym)
                case (tree: DefDef): recheckDefDef(tree, sym)

        open def recheckStart(tree: Tree, pt: Type = WildcardType)(using Context): Type =
            """ Recheck tree without adapting it, returning its new type.
                @param tree        the original tree
                @param pt          the expected result type
            """
            def recheckNamed(tree: NameTree, pt: Type)(using Context): Type =
                sym = tree.symbol
                match tree:
                case (tree: Ident): recheckIdent(tree, pt)
                case (tree: Select): recheckSelect(tree, pt)
                case (tree: Bind): recheckBind(tree, pt)
                case (tree: ValOrDefDef):
                    if tree.isEmpty: NoType
                    else:
                        sym.ensureCompleted()
                        if not skipRecheck(sym): recheckDef(tree, sym)
                        sym.termRef
                case (tree: TypeDef):
                    if not skipRecheck(sym):
                        # TODO: Should we allow for completers as for ValDefs or DefDefs?
                        match tree.rhs:
                        case (impl: Template): recheckClassDef(tree, impl, sym.asClass)(using ctx.localContext(tree, sym))
                        case _: recheckTypeDef(tree, sym)(using ctx.localContext(tree, sym))
                    sym.typeRef
                case (tree: Labeled): recheckLabeled(tree, pt)

            def recheckUnnamed(tree: Tree, pt: Type): Type =
                match tree:
                case (tree: Apply): recheckApply(tree, pt)
                case (tree: TypeApply): recheckTypeApply(tree, pt)
                case (tree: This): recheckThis(tree, pt)
                case (tree: Super): recheckSuper(tree, pt)
                case (tree: New): recheckNew(tree, pt)
                case (_: Literal): tree.tpe
                case (tree: Typed): recheckTyped(tree)
                case (tree: Assign): recheckAssign(tree)
                case (tree: Block): recheckBlock(tree, pt)
                case (tree: If): recheckIf(tree, pt)
                case (tree: Closure): recheckClosure(tree, pt)
                case (tree: Match): recheckMatch(tree, pt)
                case (tree: Return): recheckReturn(tree)
                case (tree: WhileDo): recheckWhileDo(tree)
                case (tree: Try): recheckTry(tree, pt)
                case (tree: SeqLiteral): recheckSeqLiteral(tree, pt)
                case (tree: Inlined): recheckInlined(tree, pt)
                case (tree: TypeTree): recheckTypeTree(tree)
                case (tree: Annotated): recheckAnnotated(tree)
                case (tree: Alternative): recheckAlternative(tree, pt)
                case (tree: PackageDef): recheckPackageDef(tree)
                case (tree: Thicket): defn.NothingType
                case (tree: Import): defn.NothingType

            match tree:
            case (tree: NameTree): recheckNamed(tree, pt)
            case tree: recheckUnnamed(tree, pt)
        end recheckStart

        open def recheckFinish(tpe: Type, tree: Tree, pt: Type)(using Context): Type =
            """ Finish rechecking a tree node: check rechecked type against expected type
                and remember rechecked type in a tree attachment if required.
                @param tpe   the recheched type of `tree`
                @param tree  the rechecked tree
                @param pt    the expected type
            """
            tpe1 = checkConforms(tpe, pt, tree)
            tree.setNuType(tpe1)
            tpe1

        open def recheck(tree: Tree, pt: Type = WildcardType)(using Context): Type =
            try: recheckFinish(recheckStart(tree, pt), tree, pt)
            except Exception as ex:
                println(i"error while rechecking {tree}")
                raise ex

        open def widenSkolems(tp: Type)(using Context): Type =
            """ Typing and previous transforms sometimes leaves skolem types in prefixes of
                NamedTypes in `expected` that do not match the `actual` Type. -Ycheck does
                not complain (need to find out why), but a full recheck does. We compensate
                by de-skolemizing everywhere in `expected` except when variance is negative.
                @return If `tp` contains SkolemTypes in covariant or invariant positions,
                        the type where these SkolemTypes are mapped to their underlying type.
                        Otherwise, `tp` itself
            """
            object widenSkolems extends TypeMap:
                var didWiden: Boolean := False

                def apply(t: Type): Type =
                    match t:
                    case (t: SkolemType) if variance >= 0:
                        didWiden := True
                        apply(t.underlying)
                    case (t: LazyRef): t
                    case AnnotatedType(t1, ann) as t: t.derivedAnnotatedType(apply(t1), ann)
                    case _: mapOver(t)

            tp1 = widenSkolems(tp)
            if widenSkolems.didWiden: tp1 else: tp

        private val debugSuccesses = False
        """ If true, print info for some successful checkConforms operations (failing ones give
            an error message in any case).
        """

        open def checkConforms(tpe: Type, pt: Type, tree: Tree)(using Context): Type =
            """ Check that widened types of `tpe` and `pt` are compatible."""
            match tree:
            case (_: DefTree) | EmptyTree | (_: TypeTree): tpe
            case _: checkConformsExpr(tpe.widenExpr, pt.widenExpr, tree)

        open def isCompatible(actual: Type, expected: Type)(using Context): Boolean =
            printOnAssertionError(i"fail while {actual} iscompat {expected}"):
                actual <:< expected or expected.isRepeatedParam and isCompatible(actual, expected.translateFromRepeated(toArray = actual.isRef(defn.ArrayClass))) or:
                    widened = widenSkolems(expected)
                    (widened `ne` expected) and isCompatible(actual, widened)

        open def checkConformsExpr(actual: Type, expected: Type, tree: Tree, notes: List[Note] = Nil)(using Context): Type =
            #println(i"check conforms $actual <:< $expected")
            if not isCompatible(actual, expected):
                recheckr.println(i"conforms failed for {tree}: {actual} vs {expected}")
                err.typeMismatch(tree.withType(actual), expected, notes)
            actual

        open def checkUnit(unit: CompilationUnit)(using Context): Unit =
            recheck(unit.tpdTree)
            if keepNuTypes: unit.tpdTree.putAttachment(RecheckedTypes, nuTypes)
    end Rechecker

    override open def show(tree: untpd.Tree)(using Context): String =
        """ Show tree with rechecked types instead of the types stored in the `.tpe` field"""
        atPhase(thisPhase):
            withMode(Mode.Printing)(super.show(addRecheckedTypes(tree.asInstanceOf[tpd.Tree])))
end Recheck

object TestRecheck:
    """ A class that can be used to test basic rechecking without any customaization"""
    open class Pre extends PreRecheck, IdentityDenotTransformer:
        override open def isEnabled(using Context) = ctx.settings.YrecheckTest.value

open class TestRecheck extends Recheck:
    open def phaseName: String = "recheck"
    override open def isEnabled(using Context) = ctx.settings.YrecheckTest.value
    open def newRechecker()(using Context): Rechecker = Rechecker(ctx)
