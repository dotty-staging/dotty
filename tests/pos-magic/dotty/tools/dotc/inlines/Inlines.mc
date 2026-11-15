# package dotty.tools
# package dotc
# package inlines
from ast import *
from core import *
from Flags import *
from Symbols import *
from Types import *
from Decorators import *
from Constants import *
from Contexts import *
from TypeOps import *
from Names import Name
from StdNames import str, tpnme, nme
from NameOps import *
from typer import *
from NameKinds import BodyRetainerName
from SymDenotations import SymDenotation
from config.Printers import inlining
from ErrorReporting import errorTree
from dotty.tools.dotc.util import SourceFile, SourcePosition, SrcPos
from dotty.tools.dotc.transform import *
from dotty.tools.dotc.transform import MegaPhase
from dotty.tools.dotc.transform.MegaPhase import MiniPhase
from parsing.Parsers import Parser
from transform import PostTyper, Inlining, CrossVersionChecks
from staging import StagingLevel
from cc import CleanupRetains
from collection import mutable
from reporting import NotConstant, trace
from util import Property
from util.Spans import Span, spanCoord
from dotty.tools.dotc.core.Periods import PhaseId
from dotty.tools.dotc.util.chaining import *
from NameOps import expandedName
from dotty.tools.dotc.reporting import OverrideError
from dotty.tools.dotc.typer.RefChecks import OverridingPairsChecker
from dotty.tools.dotc.typer.ErrorReporting import err
from dotty.tools.dotc.core.NameKinds import DefaultGetterName
from dotty.tools.dotc.core.Phases import Phase

object Inlines:
    """ Support for querying inlineable methods and for inlining calls to such methods"""
    from tpd import *

    private[dotc] val TransparentInlinedCall: Property.Key[String] = new Property.Key
    """ Method name of the transparent inline call.

        Used for reporting type errors on the expansion, to add a note that
        precise type isn't available in transparent inline call inside an inline method.
    """

    private[dotc] class MissingInlineInfo extends Exception
    """ An exception signalling that an inline info cannot be computed due to a
        cyclic reference. i14772.scala shows a case where this happens.
    """

    def hasBodyToInline(sym: SymDenotation)(using Context): Boolean =
        (sym.isInlineMethod or sym.isInlineTrait) and sym.hasAnnotation(defn.BodyAnnot)
    """ `sym` is an inline method with a known body to inline."""

    def bodyToInline(sym: SymDenotation)(using Context): Tree =
        """ The body to inline for method `sym`, or `EmptyTree` if none exists.
            @pre  hasBodyToInline(sym)
        """
        if hasBodyToInline(sym):
            sym.getAnnotation(defn.BodyAnnot).get.tree.tap: body =>
                for annot in sym.getAnnotation(defn.NowarnAnnot):
                    val argPos = annot.argument(0).getOrElse(annot.tree).sourcePos
                    val conf = annot.argumentConstantString(0).getOrElse("")
                    ctx.run.nn.suppressions.registerNowarn(annot.tree.sourcePos, body.span)(conf, argPos)
        else: EmptyTree

    def defsToInline(traitSym: SymDenotation)(using Context): List[Tree] =
        match bodyToInline(traitSym):
        case Block(defs, _) if traitSym.isInlineTrait: defs
        case _: Nil

    def inInlineMethod(using Context): Boolean = ctx.owner.ownersIterator.exists(_.isInlineMethod)
    """ Are we in an inline method body?"""

    def inInlineContext(using Context): Boolean =
        ctx.owner.ownersIterator.exists(sym => sym.isInlineMethod or sym.isInlineTrait)

    def isInlineable(meth: Symbol)(using Context): Boolean =
        meth.isInlineMethod and meth.hasAnnotation(defn.BodyAnnot) and not inInlineMethod
    """ Can a call to method `meth` be inlined?"""

    def isInlineableFromInlineTrait(inlinedTraitSym: ClassSymbol, member: tpd.Tree)(using Context): Boolean =
        not (member.isInstanceOf[tpd.TypeDef] and inlinedTraitSym.typeParams.contains(member.symbol))
        and not member.symbol.isAllOf(Inline)

    def needsInlining(tree: Tree)(using Context): Boolean =
        """ Should call be inlined in this context?"""
        def isInlineableInCtx =
            StagingLevel.level == 0 and (ctx.phase == Phases.inliningPhase or (ctx.phase == Phases.typerPhase and needsTransparentInlining(tree)) or (ctx.inlineTraitState.inlineTraitsPhase == InlineTraitState.InlineContext.InlineTraits and not tree.symbol.`is`(Macro) and not (tree.symbol.isSpecializedTraitImplementationClass or tree.symbol.isSpecializedTraitInterface)) or (ctx.inlineTraitState.inlineTraitsPhase == InlineTraitState.InlineContext.SpecializedTraits and not tree.symbol.`is`(Macro) and (tree.symbol.isSpecializedTraitImplementationClass or tree.symbol.isSpecializedTraitInterface))) and not ctx.typer.hasInliningErrors
            and not ctx.base.stopInlining

        match tree:
        case Block(_, expr): needsInlining(expr)
        case TypeDef(_, impl: Template) as tdef:
            impl.parents.map(symbolFromParent).exists(sym => sym.isInlineTrait) and isInlineableInCtx
        # We also allow inlining of inline traits into inline traits for consistency when implementing specialized traits (see docs)
        case _:
            def isUnapplyExpressionWithDummy: Boolean =
                # The first step of typing an `unapply` consists in typing the call
                # with a dummy argument (see Applications.typedUnApply). We delay the
                # inlining of this call.
                def rec(tree: Tree): Boolean =
                    match tree:
                    case Apply(_, ProtoTypes.dummyTreeOfType(_) :: Nil): True
                    case Apply(fn, _): rec(fn)
                    case _: False

                tree.symbol.name.isUnapplyName and rec(tree)

            # We don't inline inline method calls into inline traits because we can inline them into the children and this gets around the issue of
            # needing to apply the symbol replacement map to those calls (which is tricky because we don't apply any inline maps beyond Inlined() calls)
            # See tests/pos/i11866.scala and tests/run/specialized-trait-vector-dot-product.scala
            isInlineable(tree.symbol) and not tree.tpe.widenTermRefExpr.isInstanceOf[MethodOrPoly] and isInlineableInCtx and not (ctx.owner.ownersIterator.exists(_.isInlineTrait)) and not ctx.mode.`is`(Mode.NoInline)
            and not isUnapplyExpressionWithDummy

    private[dotc] def symbolFromParent(parent: Tree)(using Context): Symbol =
        if parent.symbol.isConstructor: parent.symbol.owner else: parent.tpe.typeSymbol

    # Inline trait ancestors in linearization order.
    private def inlineTraitAncestors(cls: TypeDef)(using Context): List[Tree] =
        match cls:
        case tpd.TypeDef(_, tmpl: Template):
            val parentTrees: Map[Symbol, Tree] =
                tmpl.parents.map(par => (symbolFromParent(par), par)).toMap.filter(_._1.isInlineTrait)

            # TODO: We need to stop inlining if there is a non-inline trait or class that sits between the inline trait and the current class.
            # Because we also inline into other inline traits, it should be possible to do this by just
            # looking at the direct parents of the class instead of also needing to look at the indirect parents (baseClasses).
            # See inline-trait-non-inline-blocks-inlining.scala
            # because it must be on the RHS of a member definition in the inline trait and so pruned out later
            val ancestors: List[ClassSymbol] =  # We can skip anything that would be inlined into a class that lives somewhere inside an inline trait
                cls.tpe.baseClasses.filter: sym =>
                    sym != cls.symbol and sym.isInlineTrait
                    and not (cls.symbol.asClass.ownersIterator.toList.tail.exists(p => p.isInlineTrait))

            ancestors.flatMap: ancestor =>
                def baseTree =
                    match cls.tpe.baseType(ancestor):
                    case AppliedType(tycon, targs): Some(AppliedTypeTree(TypeTree(tycon), targs.map(TypeTree(_))))
                    case (tref: TypeRef): Some(Ident(tref))
                    case baseTpe:
                        report.error(s"unknown base type {baseTpe.show} for ancestor {ancestor.show} of {cls.symbol.show}")
                        `None`

                parentTrees.get(ancestor).orElse(baseTree.map(_.withSpan(cls.span)))
            .flatMap: tree =>
                match tree.tpe:
                case Specialization(spec) if spec.hasSpecializedParams and not spec.isFullySpecialized: `None`  # these can only exist in cases where we don't want to inline because:
                # 1) they will be pruned out later anyway and if we inline them we will create a loop (as in tests/pos/specialized-trait-inlining-causes-implementation-required-loop-bad.scala)
                # 2) they are covered by another specialized type parameter in inlining and therefore we will specialize later when the inline function is called
                #    tests/run/specialized-trait-inline-specialized-instance-with-specialization
                # 3) we already dealt with them in desugarSpecializedTraits
                case other: Some(tree)
        case _: Nil

    private def needsTransparentInlining(tree: Tree)(using Context): Boolean =
        tree.symbol.`is`(Transparent) or ctx.mode.`is`(Mode.ForceInline)

    def inlineCall(tree: Tree)(using Context): Tree =
        """ Try to inline a call to an inline method. Fail with error if the maximal
            inline depth is exceeded.

            @param tree   The call to inline
            @return   An `Inlined` node that refers to the original call and the inlined bindings
                      and body that replace it.
        """
        ctx.profiler.onInlineCall(tree.symbol):
            val stripRetains = CleanupRetains()
            """ Strip @retains annotations from inferred types in the call tree"""

            val stripper =
                new TreeTypeMap(treeMap = local:
                    case (tree: InferredTypeTree):
                        val stripped = stripRetains(tree.tpe)
                        if stripped `ne` tree.tpe: tree.withType(stripped) else: tree
                    case tree: tree
                )

            val tree0 = stripper.transform(tree)
            val symbol0 = tree0.symbol
            if symbol0.denot.exists and symbol0.effectiveOwner == defn.CompiletimeTestingPackage.moduleClass:
                if (symbol0 == defn.CompiletimeTesting_typeChecks): return Intrinsics.typeChecks(tree0)
                if (symbol0 == defn.CompiletimeTesting_typeCheckErrors): return Intrinsics.typeCheckErrors(tree0)
            if ctx.isAfterTyper:
                # During typer we wait with cross version checks until PostTyper, in order
                # not to provoke cyclic references. See i16116 for a test case.
                CrossVersionChecks.checkRef(symbol0, tree0.srcPos)
            if symbol0.isConstructor: return tree  # error already reported for the inline constructor definition

            def liftFromInlined(call: Tree) =
                """ Set the position of all trees logically contained in the expansion of
                    inlined call `call` to the position of `call`. This transform is necessary
                    when lifting bindings from the expansion to the outside of the call.
                """
                new TreeMap:
                    override def transform(t: Tree)(using Context) =
                        if call.span.exists:
                            match t:
                            case Inlined(_, Nil, expr) as t if t.inlinedFromOuterScope: expr
                            case _ if t.isEmpty: t
                            case _: super.transform(t.withSpan(call.span))
                        else: t
            end liftFromInlined

            val bindings = new mutable.ListBuffer[Tree]

            def liftBindings(tree: Tree, liftPos: Tree => Tree): Tree =
                """ Lift bindings around inline call or in its function part to
                    the `bindings` buffer. This is done as an optimization to keep
                    inline call expansions smaller.
                """
                match tree:
                case Block(stats, expr):
                    bindings ++= stats.map(liftPos)
                    liftBindings(expr, liftPos)
                case Inlined(call, stats, expr) as tree:
                    bindings ++= stats.map(liftPos)
                    val lifter = liftFromInlined(call)
                    cpy.Inlined(tree)(call, Nil, liftBindings(expr, liftFromInlined(call).transform(_)))
                case Apply(fn, args): cpy.Apply(tree)(liftBindings(fn, liftPos), args)
                case TypeApply(fn, args):
                    match fn.tpe.widenTermRefExpr:
                    case (tp: PolyType):
                        val targBounds = tp.instantiateParamInfos(args.map(_.tpe))
                        for case (arg, bounds: TypeBounds) in args.zip(targBounds):
                            if not bounds.contains(arg.tpe):
                                val boundsStr =
                                    if bounds == TypeBounds.empty: " <: Any. Note that this type is higher-kinded." else: bounds.show

                                report.error(em"{arg.tpe} does not conform to bound{boundsStr}", arg)
                    cpy.TypeApply(tree)(liftBindings(fn, liftPos), args)
                case Select(qual, name): cpy.Select(tree)(liftBindings(qual, liftPos), name)
                case _: tree

            # assertAllPositioned(tree0)   // debug
            val tree1 = liftBindings(tree0, identity)

            val tree2 =
                if bindings.nonEmpty: cpy.Block(tree0)(bindings.toList, inlineCall(tree1))
                else if enclosingInlineds.length < ctx.settings.XmaxInlines.value and not reachedInlinedTreesLimit:
                    val body =  # can typecheck the tree and thereby produce errors
                        try: bodyToInline(symbol0)
                        except MissingInlineInfo: raise CyclicReference(ctx.owner)

                    new InlineCall(tree0).expand(body)
                else:
                    ctx.base.stopInlining := True
                    val (reason, setting) =
                        if reachedInlinedTreesLimit: ("inlined trees", ctx.settings.XmaxInlinedTrees)
                        else: ("successive inlines", ctx.settings.XmaxInlines)
                    errorTree(
                        tree,
                        em"|Maximal number of {reason} ({setting.value}) exceeded,\n               |Maybe this is caused by a recursive inline method?\n               |You can use {setting.name} to change the limit.",
                        (tree :: enclosingInlineds).last.srcPos
                    )

            # if tree0 (inline call tree before expansion) is transparent
            # attach the method name to the tree2 (expanded tree)
            val tree3 =
                if symbol0.`is`(Transparent): tree2.withAttachment(TransparentInlinedCall, symbol0.show) else: tree2

            if ctx.base.stopInlining and enclosingInlineds.isEmpty: ctx.base.stopInlining := False
            # we have completely backed out of the call that overflowed;
            # reset so that further inline calls can be expanded
            tree3
    end inlineCall

    private def updateFlagsFromInlinedParent(child: FlagSet, parent: FlagSet): FlagSet =
        var updatedFlags := child
        # Parent needs to be initialised so child must also as initialisers have been inlined
        if (not parent.`is`(NoInits)): updatedFlags &~= NoInits
        # Parent is impure; contaminates child as non-abstract methods have been inlined
        if (not parent.`is`(PureInterface)): updatedFlags &~= PureInterface
        updatedFlags

    private def checkInnerClasses(tmpl: Template)(using Context) =
        tmpl.body.foreach:
            # If we want to add these back, some work was done on this in the original Master Thesis
            # (https://infoscience.epfl.ch/server/api/core/bitstreams/9413f583-46bc-4106-b994-0be32f20eeba/content)
            case (innerClass: TypeDef) if innerClass.symbol.isClass:
                report.error("Inline traits may not define inner classes or traits.", innerClass.srcPos)
            case _: ()

    def checkAndTransformInlineTrait(inlineTrait: TypeDef)(using Context): TypeDef =
        val tpd.TypeDef(_, tmpl: Template) = (inlineTrait: @unchecked)
        checkInnerClasses(tmpl)

        val body1 =
            tmpl.body.flatMap:
                case (member: MemberDef): List(member)
                case _:
                    # Remove non-memberdefs, as they are normally placed into $init()
                    Nil

        val tmpl1 = cpy.Template(tmpl)(body = body1)
        cpy.TypeDef(inlineTrait)(rhs = tmpl1)
    end checkAndTransformInlineTrait

    private def checkInlineTraitOverrides(clsSym: ClassSymbol)(using Context) =
        # We need to enforce `override` modifier constraints to ensure that the behaviour is the same as ordinary traits.
        # The usual checks only apply in refChecks which is too late for us.
        def checkInlineTraitOverride(member: Symbol, other: Symbol) =
            if not member.`is`(Override) and not other.`is`(Deferred) and member.owner == clsSym:
                report.error(
                    OverrideError("needs `override` modifier", other.info, member, other, NoType, NoType),
                    member.srcPos
                )
            else if member.owner != clsSym and other.owner != clsSym and not other.owner.derivesFrom(member.owner) and not (member.isAnyOverride or member.hasAnnotation(defn.UncheckedOverrideAnnot)) and (not other.`is`(Deferred) or other.isAllOf(Given | HasDefault)) and not member.`is`(Deferred) and not other.name.`is`(DefaultGetterName):
                report.error(
                    OverrideError(s"{clsSym} inherits conflicting members:\n  " + err.infoString(other, clsSym.asClass.thisType, showLocation = True) + "  and\n  " + err.infoString(member, clsSym.thisType, showLocation = True) + "\n(Note: this can be resolved by declaring an override in " + clsSym + ".)", other.info, member, other, NoType, NoType),
                    clsSym.srcPos
                )

        OverridingPairsChecker(clsSym, clsSym.thisType).checkAll(checkInlineTraitOverride)

    def inlineParentInlineTraits(cls: Tree)(using Context): Tree =
        match cls:
        case tpd.TypeDef(_, impl: Template) as cls:
            checkInlineTraitOverrides(cls.symbol.asClass)
            val clsOverriddenSyms = cls.symbol.info.decls.toList.flatMap(_.allOverriddenSymbols).toSet
            val ancestors = inlineTraitAncestors(cls)
            if:
                cls.symbol.isAnonymousClass and ancestors.exists(tree =>
                    Specialization.unapply(tree.tpe).exists: anc =>
                        anc.isSpecialized or anc.isFullySpecializedToTopClassesOrNothing
                )
            :
                # No need to inline into specialized trait anonymous class instances; these will later be replaced by $impl$ classes.
                return cls

            val cycleFound =
                ancestors.exists: parent =>
                    val parentSym = symbolFromParent(parent)

                    val errorPos =
                        # Trying to inline into the tree which defines parentSym (need to catch this separately
                        # as need to catch it before we inline the second time to avoid tripping an assertion)
                        if cls.symbol.ownersIterator.contains(parentSym): Some(cls.srcPos)
                        else if ctx.inlineTraitState.inlineOrigins(cls.symbol).contains(parentSym):
                            # Select the user code that caused this error so we get two errors if there are two problematic inlines, not one
                            val userPos = tpd.enclosingInlineds.last.srcPos
                            # Trying to inline into the inlined body of parentSym not in the defn tree
                            Some(userPos)
                        else: `None`
                        # Fine

                    errorPos.foreach: pos =>
                        report.error(
                            s"Inlining of inline traits looped. Tried to inline {parentSym} into its own body.",
                            pos
                        )
                    errorPos.nonEmpty

            if cycleFound: return cls

            val newDefs =
                inContext(ctx.withOwner(cls.symbol)):
                    ancestors.foldLeft((List.empty[Tree], impl.body)):
                        case ((inlineDefs, childDefs), parent):
                            val parentTraitInliner = InlineParentTrait(parent)
                            # Inline body
                            val overriddenSymbols = clsOverriddenSyms ++ inlineDefs.flatMap(_.symbol.allOverriddenSymbols)
                            # Need to put the new defs first because we process in linearization order to make overridees correct,
                            # but we want parent definitions to come first so that if child inline traits refer to values defined in a parent
                            # inline trait these are defined.
                            val inlinedDefs1 = parentTraitInliner.expandDefs(overriddenSymbols) ::: inlineDefs
                            cls.symbol.flags := updateFlagsFromInlinedParent(cls.symbol.flags, parent.symbol.flags)
                            val childDefs1 = parentTraitInliner.adaptSuperCalls(childDefs)
                            (parentTraitInliner.adaptSuperCalls(inlinedDefs1), childDefs1)

            val newbody = newDefs._1 ::: newDefs._2
            val paramAccessors = newbody.filter(_.symbol.`is`(ParamAccessor))
            for pacc in paramAccessors:
                for otherstat in newbody:
                    if not otherstat.symbol.`is`(ParamAccessor) and otherstat.denot.matches(pacc.denot.asSingleDenotation):
                        report.error(
                            s"Inlining of inline trait created name conflict on {pacc.denot.name}. Constructor parameters of inline receivers may not collide with members of inline traits.",
                            pacc.srcPos
                        )
            val impl1 = cpy.Template(impl)(body = newbody)
            cpy.TypeDef(cls)(rhs = impl1)
        case _: cls

    def inlinedUnapplyFun(fun: tpd.Tree)(using Context): Tree =
        """ Try to inline a pattern with an inline unapply method. Fail with error if the maximal
            inline depth is exceeded.

            @param fun The function of an Unapply node
            @return   An `Unapply` with a `fun` containing the inlined call to the unapply
        """
        # We cannot inline the unapply directly, since the pattern matcher relies on unapply applications
        # as signposts what to do. On the other hand, we can do the inlining only in typer, not afterwards.
        # So the trick is to create a "wrapper" unapply in an anonymous class that has the inlined unapply
        # as its right hand side. The call to the wrapper unapply serves as the signpost for pattern matching.
        # After pattern matching, the anonymous class is removed in phase InlinePatterns with a beta reduction step.
        #
        # An inline unapply `P.unapply` in a pattern `P[...](using ...)(x1,x2,...)(using t1: T1, t2: T2, ...)` is transformed into
        # `{ class $anon { def unapply(s: S)(using t1: T1, t2: T2, ...): R = P.unapply[...](using ...)(s)(using t1, t2, ...) }; new $anon }.unapply(using y1,y2,...)`
        # and the call `P.unapply[...](using ...)(x1, x2, ...)(using t1, t2, ...)` is inlined.
        # This serves as a placeholder for the inlined body until the `patternMatcher` phase. After pattern matcher
        # transforms the patterns into terms, the `inlinePatterns` phase removes this anonymous class by β-reducing
        # the call to the `unapply`.

        val sym = fun.symbol

        val newUnapply =
            AnonClass(ctx.owner, List(defn.ObjectType), sym.coord): cls =>
                # `fun` is a partially applied method that contains all type applications of the method.
                # The methodic type `fun.tpe.widen` is the type of the function starting from the scrutinee argument
                # and its type parameters are instantiated.
                val unapplyInfo = fun.tpe.widen

                val unapplySym =
                    newSymbol(cls, sym.name.toTermName, Synthetic | Method, unapplyInfo, coord = sym.coord).entered

                val unapply = DefDef(unapplySym.asTerm, argss => fun.appliedToArgss(argss).withSpan(fun.span))
                if sym.`is`(Transparent):
                    # Inline the body and refine the type of the unapply method
                    val inlinedBody = inlineCall(unapply.rhs)(using ctx.withOwner(unapplySym))
                    val refinedResultType = inlinedBody.tpe.widen

                    def refinedResult(info: Type): Type =
                        match info:
                        case (info: LambdaType):
                            info.newLikeThis(info.paramNames, info.paramInfos, refinedResult(info.resultType))
                        case _: refinedResultType

                    unapplySym.info := refinedResult(unapplyInfo)
                    List(cpy.DefDef(unapply)(tpt = TypeTree(refinedResultType), rhs = inlinedBody))
                else: List(unapply)

        newUnapply.select(sym.name).withSpan(fun.span)
    end inlinedUnapplyFun

    def bodyRetainer(mdef: DefDef)(using Context): DefDef =
        """ For a retained inline method, another method that keeps track of
            the body that is kept at runtime. For instance, an inline method

            ```
                inline override def f(x: T) = b
            ```

            is complemented by the body retainer method

            ```
                private def f$retainedBody(x: T) = f(x)
            ```

            where the call `f(x)` is inline-expanded. This body is then transferred
            back to `f` at erasure, using method addRetainedInlineBodies.
        """
        val meth = mdef.symbol.asTerm

        val retainer =
            meth.copy(name = BodyRetainerName(meth.name), flags = (meth.flags &~ (Inline | Macro | Override | AbsOverride)) | Private, coord = mdef.rhs.span.startPos).asTerm.entered

        retainer.deriveTargetNameAnnotation(meth, name => BodyRetainerName(name.asTermName))
        DefDef(retainer, prefss => inlineCall(ref(meth).appliedToArgss(prefss).withSpan(mdef.rhs.span.startPos))(using ctx.withOwner(retainer))).showing(
            i"retainer for {meth}: {result}",
            inlining
        )

    def indirectBodyRetainer(sym: Symbol, impl: Symbol, cls: ClassSymbol)(using Context): DefDef =
        """ Similar to `bodyRetainer`, a method that keeps track of the body that is kept at runtime,
            except synthesised for indirect overrides, and put into a downstream class, e.g. in:

              class Foo:
                inline def bar = True
              class Bar:
                def bar
                def test = bar
              class Test extends Foo, Bar

           `bar$indirectRetainedBody` is added to `Test`, and rewritten to `bar` in erasure.
        """
        val retainer =
            impl.asTerm.copy(owner = cls, name = NameKinds.indirectRetainerName(sym.name.asTermName), flags = (impl.flags &~ (Inline | Macro | Override | AbsOverride)) | Private, info = sym.info.asSeenFrom(cls.thisType, sym.owner), coord = cls.coord).asTerm.entered

        DefDef(
            retainer,
            prefss => inlineCall(This(cls).select(impl).appliedToArgss(prefss).withSpan(cls.span))(using ctx.withOwner(retainer))
        )

    def dropInlined(inlined: Inlined)(using Context): Tree =
        """ Replace `Inlined` node by a block that contains its bindings and expansion"""
        val tree1 =
            if inlined.bindings.isEmpty: inlined.expansion
            else: cpy.Block(inlined)(inlined.bindings, inlined.expansion)

        # Reposition in the outer most inlined call
        if (enclosingInlineds.nonEmpty): tree1 else: reposition(tree1, inlined.span)

    def reposition(tree: Tree, callSpan: Span)(using Context): Tree =
        # Reference test tests/run/i4947b

        val curSource = ctx.compilationUnit.source

        # Tree copier that changes the source of all trees to `curSource`
        val cpyWithNewSource =
            new TypedTreeCopier:
                override #[protected]# def sourceFile(tree: tpd.Tree): SourceFile = curSource

                override #[protected]# val untpdCpy: untpd.UntypedTreeCopier =
                    new untpd.UntypedTreeCopier:
                        override #[protected]# def sourceFile(tree: untpd.Tree): SourceFile = curSource

        class Reposition extends TreeMap(cpyWithNewSource):
            """ Removes all Inlined trees, replacing them with blocks.
                Repositions all trees directly inside an inlined expansion of a non empty call to the position of the call.
                Any tree directly inside an empty call (inlined in the inlined code) retains their position.

                Until we implement JSR-45, we cannot represent in output positions in other source files.
                So, reposition inlined code from other files with the call position.
            """
            override def transform(tree: Tree)(using Context): Tree =
                def fixSpan[T <: untpd.Tree](copied: T): T =
                    copied.withSpan(if tree.source == curSource: tree.span else: callSpan)

                def finalize(copied: untpd.Tree) =
                    fixSpan(copied).withAttachmentsFrom(tree).withTypeUnchecked(tree.tpe)

                inContext(ctx.withSource(curSource)):
                    match tree:
                    case (tree: Ident): finalize(untpd.Ident(tree.name)(using curSource))
                    case (tree: Literal): finalize(untpd.Literal(tree.const)(using curSource))
                    case (tree: This): finalize(untpd.This(tree.qual)(using curSource))
                    case (tree: JavaSeqLiteral):
                        finalize(untpd.JavaSeqLiteral(transform(tree.elems), transform(tree.elemtpt))(using curSource))
                    case (tree: SeqLiteral):
                        finalize(untpd.SeqLiteral(transform(tree.elems), transform(tree.elemtpt))(using curSource))
                    case (tree: Bind): finalize(untpd.Bind(tree.name, transform(tree.body))(using curSource))
                    case (tree: TypeTree): finalize(tpd.TypeTree(tree.tpe))
                    case (tree: DefTree): super.transform(tree).setDefTree
                    case EmptyTree: tree
                    case _: fixSpan(super.transform(tree))

        (new Reposition).transform(tree)
    end reposition

    def inlineCallTrace(callSym: Symbol, pos: SourcePosition)(using Context): Tree =
        """ Leave only a call trace consisting of
            - a reference to the top-level class from which the call was inlined,
            - the call's position
            in the call field of an Inlined node.
            The trace has enough info to completely reconstruct positions.
            Note: For macros it returns a Select and for other inline methods it returns an Ident (this distinction is only temporary to be able to run YCheckPositions)
        """
        assert(ctx.source == pos.source)
        val topLevelCls = callSym.topLevelClass
        if (callSym.`is`(Macro)):
            ref(topLevelCls.owner).select(topLevelCls.name)(using ctx.withOwner(topLevelCls.owner)).withSpan:
                pos.span
        else: Ident(topLevelCls.typeRef).withSpan(pos.span)

    private object Intrinsics:
        from dotty.tools.dotc.reporting.Diagnostic import Error

        private enum ErrorKind:
            case Parser, Typer

        private def compileForErrors(tree: Tree)(using Context): List[(ErrorKind, Error)] =
            assert:
                tree.symbol == defn.CompiletimeTesting_typeChecks
                or tree.symbol == defn.CompiletimeTesting_typeCheckErrors

            def stripTyped(t: Tree): Tree =
                match t:
                case Typed(t2, _): stripTyped(t2)
                case Block(Nil, t2): stripTyped(t2)
                case Inlined(_, Nil, t2): stripTyped(t2)
                case _: t

            val Apply(_, codeArg :: Nil) = (tree: @unchecked)
            val codeArg1 = stripTyped(codeArg.underlying)

            val underlyingCodeArg =
                if Inlines.isInlineable(codeArg1.symbol): stripTyped(Inlines.inlineCall(codeArg1)) else: codeArg1

            # We should not be rewriting tested strings
            val noRewriteSettings = ctx.settings.rewrite.updateIn(ctx.settingsState.reinitializedCopy(), False)

            class MegaPhaseWithCustomPhaseId(miniPhases: Array[MiniPhase], startId: PhaseId, endId: PhaseId) extends MegaPhase(miniPhases):
                override def start: Int = startId
                override def end: Int = endId

            # Let's reconstruct necessary transform MegaPhases, without anything
            # that could cause problems here (like `CrossVersionChecks`).
            # The individual lists here should line up with Compiler.scala, i.e
            # separate chunks there should also be kept separate here.
            # For now we create a single MegaPhase, since there does not seem to
            # be any important checks later (e.g. ForwardDepChecks could be applicable here,
            # but the equivalent is also not run in the scala 2's `ctx.typechecks`,
            # so let's leave it out for now).
            lazy val reconstructedTransformPhases =
                val transformPhases: List[List[(Class[?], () => MiniPhase)]] =
                    List:
                        List(
                            (classOf[InlineVals], () => new InlineVals),
                            (classOf[ElimRepeated], () => new ElimRepeated),
                            (classOf[RefChecks], () => new RefChecks)
                        )

                transformPhases.flatMap: (megaPhaseList: List[(Class[?], () => MiniPhase)]) =>
                    val (newMegaPhasePhases, phaseIds) =
                        megaPhaseList.flatMap:
                            case (filteredPhaseClass, miniphaseConstructor):
                                ctx.base.phases.find(phase => filteredPhaseClass.isInstance(phase)).map: phase =>
                                    (miniphaseConstructor(), phase.id)
                        .unzip
                    if newMegaPhasePhases.isEmpty: `None`
                    else: Some(MegaPhaseWithCustomPhaseId(newMegaPhasePhases.toArray, phaseIds.head, phaseIds.last))

            match ConstFold(underlyingCodeArg).tpe.widenTermRefExpr:
            case ConstantType(Constant(code: String)):
                val unitName = "tasty-reflect"
                val source2 = SourceFile.virtual(unitName, code)

                def compilationUnits(untpdTree: untpd.Tree, tpdTree: Tree): List[CompilationUnit] =
                    val compilationUnit = CompilationUnit(unitName, code)
                    compilationUnit.tpdTree := tpdTree
                    compilationUnit.untpdTree := untpdTree
                    List(compilationUnit)

                # We need a dummy owner, as the actual one does not have a computed denotation yet,
                # but might be inspected in a transform phase, leading to cyclic errors
                val dummyOwner = newSymbol(ctx.owner, "$dummySymbol$".toTermName, Private, defn.AnyType, NoSymbol)

                val newContext =
                    ctx.fresh.setSettings(noRewriteSettings).setNewTyperState().setTyper(new Typer(ctx.nestingLevel + 1)).setSource(source2).withOwner:
                        dummyOwner

                inContext(newContext):
                    def noErrors = ctx.reporter.allErrors.isEmpty
                    val untpdTree = new Parser(source2).block()
                    if not noErrors: ctx.reporter.allErrors.map((ErrorKind.Parser, _))
                    else:
                        val tpdTree1 = ctx.typer.typed(untpdTree)
                        match ctx.base.postTyperPhase:
                        case (postTyper: PostTyper) if noErrors:
                            val tpdTree2 =
                                atPhase(postTyper)(postTyper.runOn(compilationUnits(untpdTree, tpdTree1)).head.tpdTree)

                            match ctx.base.setRootTreePhase:
                            case setRootTree if noErrors:  # might be noPhase, if -Yretain-trees is not used
                                val tpdTree3 =
                                    atPhase(setRootTree)(setRootTree.runOn(compilationUnits(untpdTree, tpdTree2)).head.tpdTree)

                                match ctx.base.inliningPhase:
                                case (inlining: Inlining) if noErrors:
                                    val tpdTree4 = atPhase(inlining)(inlining.newTransformer.transform(tpdTree3))
                                    if noErrors and reconstructedTransformPhases.nonEmpty:
                                        var transformTree := tpdTree4
                                        for phase in reconstructedTransformPhases:
                                            if noErrors: transformTree := atPhase(phase.end + 1)(phase.transformUnit(transformTree))
                                case _: ()
                            case _: ()
                        case _: ()
                        ctx.reporter.allErrors.map((ErrorKind.Typer, _))
            case t:
                report.error(
                    em"argument to compileError must be a statically known String but was: {codeArg}",
                    codeArg1.srcPos
                )
                Nil

        private def packError(kind: ErrorKind, error: Error)(using Context): Tree =
            def lit[T](x: T)(using Constant.ValueToConstant[T]) = Literal(Constant.fromValue(x))
            val constructor: Tree = ref(defn.CompiletimeTesting_Error_apply)
            val parserErrorKind: Tree = ref(defn.CompiletimeTesting_ErrorKind_Parser)
            val typerErrorKind: Tree = ref(defn.CompiletimeTesting_ErrorKind_Typer)
            constructor.appliedTo(
                lit(error.message),
                lit(if error.pos.source.textContent().length > 0: error.pos.lineContent.reverse.dropWhile("\n ".contains).reverse else: "<no source available>"),
                lit(error.pos.column),
                if kind == ErrorKind.Parser: parserErrorKind else: typerErrorKind
            )

        private def packErrors(errors: List[(ErrorKind, Error)], pos: SrcPos)(using Context): Tree =
            val individualErrors: List[Tree] = errors.map(packError)
            val errorTpt = ref(defn.CompiletimeTesting_ErrorClass).withSpan(pos.span)
            mkList(individualErrors, errorTpt)

        def typeChecks(tree: Tree)(using Context): Tree =
            """ Expand call to scala.compiletime.testing.typeChecks"""
            val errors = compileForErrors(tree)
            Literal(Constant(errors.isEmpty)).withSpan(tree.span)

        def typeCheckErrors(tree: Tree)(using Context): Tree =
            """ Expand call to scala.compiletime.testing.typeCheckErrors"""
            val errors = compileForErrors(tree)
            packErrors(errors, tree)

        def codeOf(arg: Tree, pos: SrcPos)(using Context): Tree =
            Literal(Constant(arg.show(using ctx.withoutColors))).withSpan(pos.span)
        """ Expand call to scala.compiletime.codeOf"""
    end Intrinsics

    private class InlineCall(call: tpd.Tree)(using Context) extends Inliner(call):
        """ Produces an inlined version of `call` via its `inlined` method.

            @param  call         the original call to an inlineable method
            @param  rhsToInline  the body of the inlineable method that replaces the call.
        """
        from tpd import *
        from Inlines import *

        def expand(rhsToInline: Tree): Tree =
            """ The Inlined node representing the inlined call"""
            # Special handling of `requireConst` and `codeOf`
            match callValueArgss:
            case (arg :: Nil) :: Nil:
                if inlinedMethod == defn.Compiletime_requireConst:
                    match arg:
                    case ConstantValue(_) | Inlined(_, Nil, Typed(ConstantValue(_), _)): ()  # ok
                    case _: report.error(em"expected a constant value but found: {arg}", arg.srcPos)
                    return unitLiteral.withSpan(call.span)
                else if inlinedMethod == defn.Compiletime_codeOf: return Intrinsics.codeOf(arg, call.srcPos)
            case _: ()
            # Special handling of `constValue[T]`, `constValueOpt[T]`, `constValueTuple[T]`, `summonInline[T]` and `summonAll[T]`
            if callTypeArgs.length == 1:
                def constValueOrError(tpe: Type): Tree =
                    val constVal = tryConstValue(tpe)
                    if constVal.isEmpty:
                        val msg = NotConstant("cannot take constValue", tpe)
                        report.error(msg, callTypeArgs.head.srcPos)
                        ref(defn.Predef_undefined).withSpan(callTypeArgs.head.span).withType(ErrorType(msg))
                    else: constVal

                def searchImplicitOrError(tpe: Type): Tree =
                    val evTyper = new Typer(ctx.nestingLevel + 1)
                    val evCtx = ctx.fresh.setTyper(evTyper)
                    inContext(evCtx):
                        val evidence = evTyper.inferImplicitArg(tpe, callTypeArgs.head.span)
                        match evidence.tpe:
                        case (fail: Implicits.SearchFailureType): errorTree(call, evTyper.missingArgMsg(evidence, tpe, ""))
                        case _: evidence

                def unrollTupleTypes(tpe: Type): Option[List[Type]] =
                    match tpe.dealias:
                    case AppliedType(tycon, args) if defn.isTupleClass(tycon.typeSymbol): Some(args)
                    case AppliedType(tycon, head :: tail :: Nil) if tycon.isRef(defn.PairClass):
                        unrollTupleTypes(tail).map(head :: _)
                    case (tpe: TermRef) if tpe.symbol == defn.EmptyTupleModule: Some(Nil)
                    case (tpe: AppliedType) if tpe.isMatchAlias: unrollTupleTypes(tpe.tryNormalize)
                    case _: `None`

                if (inlinedMethod == defn.Compiletime_constValue): return constValueOrError(callTypeArgs.head.tpe)
                else if (inlinedMethod == defn.Compiletime_constValueOpt):
                    val constVal = tryConstValue(callTypeArgs.head.tpe)
                    return:
                        if (constVal.isEmpty): ref(defn.NoneModule.termRef)
                        else: New(defn.SomeClass.typeRef.appliedTo(constVal.tpe), constVal :: Nil)
                else if (inlinedMethod == defn.Compiletime_constValueTuple):
                    match unrollTupleTypes(callTypeArgs.head.tpe):
                    case Some(types):
                        val constants = types.map(constValueOrError)
                        return Typed(tpd.tupleTree(constants), TypeTree(callTypeArgs.head.tpe)).withSpan(call.span)
                    case _: return errorTree(call, em"Tuple element types must be known at compile time")
                else if (inlinedMethod == defn.Compiletime_summonInline):
                    return searchImplicitOrError(callTypeArgs.head.tpe)
                else if (inlinedMethod == defn.Compiletime_summonAll):
                    match unrollTupleTypes(callTypeArgs.head.tpe):
                    case Some(types):
                        val implicits = types.map(searchImplicitOrError)
                        return Typed(tpd.tupleTree(implicits), TypeTree(callTypeArgs.head.tpe)).withSpan(call.span)
                    case _: return errorTree(call, em"Tuple element types must be known at compile time")
            val (bindings, expansion) = super.inlined(rhsToInline)
            # Take care that only argument bindings go into `bindings`, since positions are
            # different for bindings from arguments and bindings from body.
            val inlined0 = tpd.Inlined(call, bindings, expansion)

            val hasOpaquesInResultFromCallWithTransparentContext =
                val owners = call.symbol.ownersIterator.toSet
                call.tpe.widenTermRefExpr.existsPart: part =>
                    part.typeSymbol.`is`(Opaque) and owners.contains(part.typeSymbol.owner)

            def fixThisTypeModuleClassReferences(tpe: Type): Type =
                """ Remap ThisType nodes that are incorrect in the inlined context.
                   Incorrect ThisType nodes can cause unwanted opaque type dealiasing later.
                   E.g. if inlined in a `<root>.Foo` package (but outside of <root>.Foo.Bar object) we will map
                     `TermRef(ThisType(TypeRef(ThisType(TypeRef(TermRef(ThisType(TypeRef(NoPrefix,module class <root>)),object Foo),Bar$)),MyOpaque$)),one)`
                   into
                     `TermRef(TermRef(TermRef(TermRef(ThisType(TypeRef(NoPrefix,module class <root>)),object Foo),object Bar),object MyOpaque),val one)`
                   See test i13461-d
                """
                val owners = ctx.owner.ownersIterator.toSet
                TreeTypeMap(typeMap = new TypeMap:
                    override def stopAt = StopAt.Package

                    def apply(t: Type) =
                        match t:
                        case ThisType(TypeRef(prefix, _) as tref) if tref.symbol.flags.`is`(Module) and not owners.contains(tref.symbol):
                            TermRef(apply(prefix), tref.symbol.companionModule)
                        case _: mapOver(t)
                ).typeMap(tpe)

            val inlined =
                """ Argument proxies may be typed with skolems from the call tree (see
                    Inliner#callValueSkolemss). However, TASTy pickles skolems as their underlying
                    types, so the expansion's type may change after unpickling, which break the TASTy
                    roundtrip checked by `-Ytest-pickler`.

                    To avoid this, insert the expansion with a no-op cast. This makes the pickled
                    underlying type to prevent `TypeOps.avoid` from generating a different
                    result type after unpickling.
                """
                val proxySkolems = bindings.flatMap(b => b.getAttachment(TypeAssigner.InlineProxySkolem))
                if proxySkolems.nonEmpty and inlined0.tpe.existsPart(proxySkolems.contains):
                    val sealedExpansion =
                        inContext(ctx.withSource(expansion.source))(expansion.cast(inlined0.tpe).withSpan(expansion.span))

                    tpd.Inlined(call, bindings, sealedExpansion)
                else: inlined0

            if not hasOpaqueProxies and not hasOpaquesInResultFromCallWithTransparentContext: inlined
            else:
                val (target, forceCast) =
                    if inlinedMethod.`is`(Transparent):
                        val unpacked = unpackProxiesFromResultType(inlined)

                        val withAdjustedThisTypes =
                            if call.symbol.`is`(Macro): fixThisTypeModuleClassReferences(unpacked) else: unpacked

                        (call.tpe & withAdjustedThisTypes, withAdjustedThisTypes != inlined.tpe)
                    else: (call.tpe, False)
                # `target` might contain a method reference, which is an invalid cast target. Use its return type instead.
                # see https://github.com/scala/scala3/issues/25091
                val resultType = target.widenIfUnstable
                if forceCast:
                    # We might need to force the cast for various issues, as a subtype check/ensureConform
                    # will leave out the previous type which might not be correct, e.g.:
                    #  * fixes for nonsense ThisTypes that expose opaque types would fall through any subtype check
                    #  * RefinedTypes are skipped when looking for implicits, so we want to avoid
                    #    the ones with generated RefinedType prefixes if we can
                    inlined.cast(resultType)
                else if not (inlined.tpe <:< target):
                    # Make sure that the sealing with the declared type
                    # is type correct. Without it we might get problems since the
                    # expression's type is the opaque alias but the call's type is
                    # the opaque type itself. An example is in pos/opaque-inline1.scala.
                    #
                    # Here we can't just use `inlined.ensureConforms(resultType)`:
                    # `target.widenIfUnstable` is an upper approximation of `target`,
                    # so a tree may conform to it while still not conforming to `target`.
                    # This can happen when widening drops path-/prefix-sensitive information
                    # (e.g. projected opaque-proxy types).
                    # We check conformance against the original `target`, but cast to the
                    # widened type to avoid NoType issues at erasure (see #25091, #25417).
                    inlined.cast(resultType)
                else: inlined
        end expand
    end InlineCall

    private class InlineParentTrait(parent: tpd.Tree)(using Context) extends Inliner(parent):
        from tpd import *
        from Inlines import *
        private val parentSym = symbolFromParent(parent)
        private val paramAccessorsMapper = ParamAccessorsMapper()
        private val child = ctx.owner
        private val childThisType = ctx.owner.thisType
        private val childThisTree = This(ctx.owner.asClass).withSpan(parent.span)
        def inlinedSelfType = inlinerTypeMap(parentSym.asClass.classDenot.givenSelfType)

        def expandDefs(overriddenDecls: Set[Symbol]): List[Tree] =
            paramAccessorsMapper.registerParamValuesOf(parent)

            val stats =
                Inlines.defsToInline(parentSym).filterNot(stat => overriddenDecls.contains(stat.symbol) and stat.symbol.`is`(Deferred)).filterNot: stat =>
                    stat.isDef and stat.symbol.isClass
            # Inline traits may not define inner classes; error elsewhere but skip now for best effort error msgs

            val stats1 =  # Private symbols must be entered before the RHSs are inlined
                stats.map:
                    case (member: MemberDef): Left((member, inlinedSym(member.symbol, overriddenDecls)))
                    case stat: Right(stat)

            ctx.owner.info := ctx.owner.asClass.classInfo.integrateOpaqueMembers
            stats1.map:
                case Left((tree, inlinedSym)): expandStat(tree, inlinedSym)
                case Right(tree): inlinedRhs(tree)
        end expandDefs

        def adaptSuperCalls(defs: List[Tree]) =
            val ttmap =
                TreeTypeMap(treeMap = local:
                    # We go through all ancestor inline traits so eventually we will find the one with matching parentSym
                    case Select(Super(qual, mix), name) as sel if sel.symbol.owner == parentSym:
                        # At that point either the method is overridden so needs mangling (and we just copied and mangled it in this inlining phase),
                        # or not, in which case call directly by original name. In both cases we are calling the method resulting from inlining, on the
                        # inline receiver class.
                        Select(
                            This(ctx.owner.asClass),
                            paramAccessorsMapper.getParamAccessorName(sel.symbol.owner, name).getOrElse(name)
                        )
                    case tree: tree
                )

            defs.map(ttmap(_))

        #[protected]# class InlineTraitTypeMap extends InlinerTypeMap:
            override def apply(t: Type) =
                match super.apply(t):
                case (t: ThisType) if t.cls == parentSym: childThisType
                case t: mapOver(t)

        #[protected]# class InlineTraitTreeMap extends InlinerTreeMap:
            override def apply(tree: Tree) =
                match super.apply(tree):
                case (tree: This) if tree.symbol == parentSym:
                    Inlined(EmptyTree, Nil, childThisTree).withSpan(parent.span)
                case (tree: This):
                    match tree.tpe:
                    case (thisTpe: ThisType) if thisTpe.cls.isInlineTrait:
                        integrate(This(ctx.owner.asClass).withSpan(parent.span), thisTpe.cls)
                    case _: tree
                case Select(Super(qual, mix), name) as sel:
                    if sel.symbol.owner.isInlineTrait: #[ We need to leave this intact so that adaptSuperCalls can redirect it later ]# sel
                    else:
                        report.error(
                            "Inline traits may not contain superclass references to classes or non-inline traits.",
                            sel.srcPos
                        )
                        sel
                # potentially from a different file. Recreating it discards that info.
                # See: inline-trait-multiple-stages-generic-defs.
                case Select(qual, name) as sel:
                    inContext(ctx.withSource(tree.source)):
                        #[ Need to ensure we preserve the fact that this Select was inlined ]# match paramAccessorsMapper.getParamAccessorName(qual.symbol, name):
                        case Some(newName): Select(self(qual), newName).withSpan(parent.span)
                        case `None`: cpy.Select(sel)(self(qual), name)
                case (ident: Ident) if ident.isType:
                    # A type parameter of the inline trait written as an identifier in source (e.g. the `S`
                    # in `new C[S] {}` if nested inside an inline trait) is not handled by the usual inlining machinery
                    # because S is not a method type parameter. We have our own way of handling this in types
                    # in the type map but need to also map the tree reference.
                    # See tests/pos/specialized-trait-inlining-causes-implementation-required-loop-bad.scala.
                    val mapped = inlinerTypeMap(ident.tpe)
                    if mapped `ne` ident.tpe: TypeTree(mapped).withSpan(ident.span) else: ident
                case tree: tree

        override #[protected]# val inlinerTypeMap: InlinerTypeMap = InlineTraitTypeMap()
        override #[protected]# val inlinerTreeMap: InlinerTreeMap = InlineTraitTreeMap()
        override #[protected]# def computeThisBindings(): Unit = ()
        override #[protected]# def canElideThis(tpe: ThisType): Boolean = True

        override #[protected]# def inlineCtx(inlineTyper: InlineTyper)(using Context): Context =
            ctx.fresh.setTyper(inlineTyper).setNewScope

        extension (sym: Symbol) private def isTermParamAccessor: Boolean = not sym.isType and sym.`is`(ParamAccessor)

        private def expandStat(stat: tpd.Tree, inlinedSym: Symbol)(using Context): tpd.Tree =
            match stat:
            case (stat: ValDef): inlinedValDef(stat, inlinedSym)
            case (stat: DefDef): inlinedDefDef(stat, inlinedSym)
            case (stat: TypeDef): inlinedTypeDef(stat, inlinedSym)

        private def inlinedSym(sym: Symbol, overriddenDecls: Set[Symbol], withoutFlags: FlagSet = EmptyFlags)(using Context): Symbol =
            assert(not sym.isClass)
            inlinedMemberSym(sym, overriddenDecls, withoutFlags)

        private def inlinedMemberSym(sym: Symbol, overriddenDecls: Set[Symbol], withoutFlags: FlagSet = EmptyFlags)(using Context): Symbol =
            var name := sym.name
            var flags := sym.flags | Synthetic
            if sym.isTermParamAccessor: flags &~= ParamAccessor
            if sym.`is`(Local) or (overriddenDecls.contains(sym)):
                name := paramAccessorsMapper.registerNewName(sym)
                flags |= Private | Local
                flags &~= Override  # private override is illegal; if the inlined method was already override then we might make it private override by accident.
            else: flags |= Override

            val newSym =
                sym.copy(owner = ctx.owner, name = name, flags = flags &~ withoutFlags, info = inlinerTypeMap(sym.info), coord = spanCoord(parent.span)).entered

            newSym.annotations := sym.annotations
            ctx.inlineTraitState.registerInlineOrigin(newSym, sym)
            newSym

        private def inlinedValDef(vdef: ValDef, inlinedSym: Symbol)(using Context): ValDef =
            val rhs =
                paramAccessorsMapper.getParamAccessorRhs(vdef.symbol.owner, vdef.symbol.name).getOrElse:
                    inlinedRhs(vdef, inlinedSym)

            val rhs1 = rhs.changeNonLocalOwners(inlinedSym)
            tpd.ValDef(inlinedSym.asTerm, rhs1).withSpan(parent.span)

        private def inlinedDefDef(ddef: DefDef, inlinedSym: Symbol)(using Context): DefDef =
            val rhsFun: List[List[Tree]] => Tree =
                if ddef.symbol.isSetter: _ => unitLiteral
                else:
                    paramss =>
                        val oldParamSyms = ddef.paramss.flatten.map(_.symbol)
                        val newParamSyms = paramss.flatten.map(_.symbol)
                        val ddef1 = cpy.DefDef(ddef)(rhs = ddef.rhs.subst(oldParamSyms, newParamSyms))
                        inlinedRhs(ddef1, inlinedSym)

            tpd.DefDef(inlinedSym.asTerm, rhsFun).withSpan(parent.span)

        private def inlinedTypeDef(tdef: TypeDef, inlinedSym: Symbol)(using Context): TypeDef =
            if inlinedSym.isOpaqueAlias:
                val inlinedRhsType = inlinerTypeMap(tdef.rhs.tpe)
                inlinedSym.info := inlinedSym.opaqueToBounds(TypeAlias(inlinedRhsType), tdef.rhs, List())
                inlinedSym.typeRef.recomputeDenot()
                ctx.typeAssigner.assignType(untpd.TypeDef(inlinedSym.name.asTypeName, TypeTree(inlinedRhsType)), inlinedSym).withSpan:
                    parent.span
            else: tpd.TypeDef(inlinedSym.asType).withSpan(parent.span)

        private def inlinedRhs(vddef: ValOrDefDef, inlinedSym: Symbol)(using Context): Tree =
            val rhs = vddef.rhs.changeOwner(vddef.symbol, inlinedSym)
            inlinedRhs(rhs)(using ctx.withOwner(inlinedSym))

        private def inlinedRhs(rhs: Tree)(using Context): Tree =
            if rhs.isEmpty: rhs
            else:
                val symbolMap = mutable.Map[Symbol, Symbol]()

                # TODO: This inlines also some calls to inline defs that were made in the inline trait body, is that ok?
                val rhs1 =
                    Inlined(tpd.ref(parentSym).withSpan(parent.span), Nil, inlined(rhs)._2.withSpan(parent.span).cloneIn(parentSym.source)).withSpan:
                        parent.span

                # In case of nested inline trait inlines, because BodyAnnotation is out of date,
                # body inlined misses nested expansion, but we have the symbols for the items that should be there
                # Remove them so that they can be inlined properly later.
                val ttmap =
                    TreeTypeMap(treeMap = local:
                        case TypeDef(name, tmpl: Template) as tree if Inlines.needsInlining(tree):
                            val newSym = tree.symbol.copy(coord = spanCoord(tree.span))  # Coord should correspond to original location because we will inline from there.
                            newSym.info :=
                                ClassInfo(
                                    tree.symbol.owner.thisType,
                                    newSym.asClass,
                                    tree.symbol.asClass.parentTypes,
                                    Scopes.newScope
                                )
                            val newConstructorSymbol = tree.symbol.primaryConstructor.copy(owner = newSym)
                            val rt = newSym.typeRef.appliedTo(newSym.typeParams.map(_.typeRef))

                            def resultType(tpe: Type): Type =
                                match tpe:
                                case MethodType(paramNames) as mt: mt.derivedLambdaType(paramNames, mt.paramInfos, rt)
                                case (pt: PolyType): pt.derivedLambdaType(pt.paramNames, pt.paramInfos, resultType(pt.resType))

                            newConstructorSymbol.info := resultType(newConstructorSymbol.info)
                            newConstructorSymbol.info :=
                                PolyType.fromParams(newConstructorSymbol.owner.typeParams, newConstructorSymbol.info)
                            symbolMap(tree.symbol.primaryConstructor) := newConstructorSymbol

                            val childSyms =
                                tree.symbol.info.decls.filter(sym => tmpl.body.exists(vddef => vddef.symbol == sym)).tapEach(sym => symbolMap(sym) := sym.copy(owner = newSym, coord = sym.coord)).map:
                                    symbolMap

                            childSyms.foreach(p => p.entered)
                            newConstructorSymbol.entered
                            val tmpl1 = tmpl.changeOwner(tree.symbol, newSym)

                            val rhsFun: List[List[Tree]] => Tree =
                                paramss =>
                                    val oldParamSyms = tmpl1.constr.paramss.flatten.map(_.symbol)
                                    val newParamSyms = paramss.flatten.map(_.symbol)
                                    tmpl1.constr.rhs.subst(oldParamSyms, newParamSyms)

                            val ctor = tpd.DefDef(newConstructorSymbol.asTerm, rhsFun)
                            symbolMap(tree.symbol) := newSym
                            ctx.inlineTraitState.registerInlineOrigin(newSym, child, parentSym)
                            tpd.ClassDefWithParents(newSym.asClass, ctor, tmpl1.parents, tmpl1.body)
                        case Return(expr, `from`) as tree if ctx.owner.`is`(Method) and ctx.owner.overriddenSymbol(`from`.symbol.enclosingClass.asClass) == `from`.symbol: cpy.Return(tree)(expr = expr, `from` = Ident(ctx.owner.termRef))
                        case tree: tree
                    )

                val rhs2 = ttmap(rhs1)
                TreeTypeMap(substFrom = symbolMap.keys.toList, substTo = symbolMap.values.toList, oldOwners = symbolMap.keys.toList, newOwners = symbolMap.values.toList):
                    rhs2

        private class ParamAccessorsMapper:
            private val paramAccessorsTrees: mutable.Map[Symbol, Map[Name, Tree]] = mutable.Map.empty
            private val paramAccessorsNewNames: mutable.Map[(Symbol, Name), Name] = mutable.Map.empty

            def registerParamValuesOf(parent: Tree): Unit =
                def allArgs(tree: Tree, acc: Vector[List[Tree]]): List[List[Tree]] =
                    match tree:
                    case Apply(fun, args): allArgs(fun, acc :+ args)
                    case TypeApply(fun, _): allArgs(fun, acc)
                    case _: acc.toList

                def allParams(info: Type, acc: List[List[Name]]): List[List[Name]] =
                    match info:
                    case (mt: MethodType): allParams(mt.resultType, mt.paramNames :: acc)
                    case (pt: PolyType): allParams(pt.resultType, acc)
                    case _: acc

                val info = if parent.symbol.isClass: parent.symbol.primaryConstructor.info else: parent.symbol.info
                val paramAccessors = allParams(info, Nil).flatten.zip(allArgs(parent, Vector.empty).flatten).toMap
                paramAccessorsTrees.put(symbolFromParent(parent), paramAccessors)

            def registerNewName(paramAccessorSym: Symbol): paramAccessorSym.ThisName =
                val oldName = paramAccessorSym.name
                val newName = oldName.expandedName(parentSym)
                paramAccessorsNewNames.put((paramAccessorSym.owner, oldName), newName)
                newName

            def getParamAccessorRhs(parent: Symbol, paramAccessorName: Name): Option[Tree] =
                paramAccessorsTrees.get(parent).flatMap(_.get(paramAccessorName))

            def getParamAccessorName(parent: Symbol, paramAccessorName: Name): Option[Name] =
                paramAccessorsNewNames.get(parent, paramAccessorName)
        end ParamAccessorsMapper
    end InlineParentTrait

    object InlineTraitState:
        enum InlineContext:
            case InlineTraits, SpecializedTraits, `None`

    # For symbols created during inlining of an inline trait, the chain of inlined symbols which produced it.
    # The order is not important as this is used as a "seen list" for cycle checking.
    # Persists across invocations of InlineParentTrait.
    class InlineTraitState(val inlineOrigins: mutable.Map[Symbol, Set[Symbol]] = mutable.Map.empty[Symbol, Set[Symbol]].withDefaultValue(Set.empty), val inlineTraitsPhase: InlineTraitState.InlineContext = InlineTraitState.InlineContext.`None`):
        def registerInlineOrigin(newSym: Symbol, owner: Symbol, parentSym: Symbol): Unit =
            inlineOrigins(newSym) := inlineOrigins(owner) + parentSym

        def registerInlineOrigin(newSym: Symbol, parentSym: Symbol): Unit =
            inlineOrigins(newSym) += parentSym

        def copyInPhase(phase: InlineTraitState.InlineContext) = InlineTraitState(inlineOrigins, phase)
    end InlineTraitState
end Inlines
