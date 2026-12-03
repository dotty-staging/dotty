# package dotty.tools
# package dotc
# package transform
from scala.compiletime import uninitialized
from .core import *
from .core.TypeErrors import TypeError
from .Contexts import *
from .Phases import *
from .Symbols import *
from .Decorators import *
from .Flags import PackageVal
from .staging.StagingLevel import *

object MegaPhase:
    """ A MegaPhase combines a number of mini-phases which are all executed in
        a single tree traversal.

        This is an evolution of the previous "TreeTransformers.scala", which was written by @DarkDimius and
        is described in his thesis.
    """
    from .ast.tpd import *

    abstract class MiniPhase extends Phase:
        """ The base class of tree transforms. For each kind of tree K, there are
            two methods which can be overridden:

            prepareForK: return a new Context which gets passed to the node and its children
            transformK // transform node of type K

            There are also prepare/transform hooks for

             - Stats: to prepare/transform a statement sequence in a block, template, or package def,
             - Unit : to prepare/transform a whole compilation unit
             - Other: to prepare/transform a tree that does not have a specific prepare/transform
               method pair.
        """
        private[MegaPhase] var superPhase: MegaPhase := uninitialized
        private[MegaPhase] var idxInGroup: Int := uninitialized

        open def runsAfterGroupsOf: Set[String] = Set.empty
        """ List of names of phases that should have finished their processing of all compilation units
            before this phase starts
        """

        override def relaxedTyping: Boolean = superPhase.relaxedTyping

        open def relaxedTypingInGroup: Boolean = False
        """ If set, use relaxed typing for all phases in group"""

        open val cpy: TypedTreeCopier = cpyBetweenPhases
        open def prepareForIdent(tree: Ident)(using Context): Context = ctx
        open def prepareForSelect(tree: Select)(using Context): Context = ctx
        open def prepareForThis(tree: This)(using Context): Context = ctx
        open def prepareForSuper(tree: Super)(using Context): Context = ctx
        open def prepareForApply(tree: Apply)(using Context): Context = ctx
        open def prepareForTypeApply(tree: TypeApply)(using Context): Context = ctx
        open def prepareForLiteral(tree: Literal)(using Context): Context = ctx
        open def prepareForNew(tree: New)(using Context): Context = ctx
        open def prepareForTyped(tree: Typed)(using Context): Context = ctx
        open def prepareForAssign(tree: Assign)(using Context): Context = ctx
        open def prepareForBlock(tree: Block)(using Context): Context = ctx
        open def prepareForIf(tree: If)(using Context): Context = ctx
        open def prepareForClosure(tree: Closure)(using Context): Context = ctx
        open def prepareForMatch(tree: Match)(using Context): Context = ctx
        open def prepareForCaseDef(tree: CaseDef)(using Context): Context = ctx
        open def prepareForLabeled(tree: Labeled)(using Context): Context = ctx
        open def prepareForReturn(tree: Return)(using Context): Context = ctx
        open def prepareForWhileDo(tree: WhileDo)(using Context): Context = ctx
        open def prepareForTry(tree: Try)(using Context): Context = ctx
        open def prepareForSeqLiteral(tree: SeqLiteral)(using Context): Context = ctx
        open def prepareForInlined(tree: Inlined)(using Context): Context = ctx
        open def prepareForQuote(tree: Quote)(using Context): Context = ctx
        open def prepareForSplice(tree: Splice)(using Context): Context = ctx
        open def prepareForTypeTree(tree: TypeTree)(using Context): Context = ctx
        open def prepareForBind(tree: Bind)(using Context): Context = ctx
        open def prepareForAlternative(tree: Alternative)(using Context): Context = ctx
        open def prepareForUnApply(tree: UnApply)(using Context): Context = ctx
        open def prepareForValDef(tree: ValDef)(using Context): Context = ctx
        open def prepareForDefDef(tree: DefDef)(using Context): Context = ctx
        open def prepareForTypeDef(tree: TypeDef)(using Context): Context = ctx
        open def prepareForTemplate(tree: Template)(using Context): Context = ctx
        open def prepareForPackageDef(tree: PackageDef)(using Context): Context = ctx
        open def prepareForStats(trees: List[Tree])(using Context): Context = ctx
        open def prepareForUnit(tree: Tree)(using Context): Context = ctx
        open def prepareForOther(tree: Tree)(using Context): Context = ctx
        open def transformIdent(tree: Ident)(using Context): Tree = tree
        open def transformSelect(tree: Select)(using Context): Tree = tree
        open def transformThis(tree: This)(using Context): Tree = tree
        open def transformSuper(tree: Super)(using Context): Tree = tree
        open def transformApply(tree: Apply)(using Context): Tree = tree
        open def transformTypeApply(tree: TypeApply)(using Context): Tree = tree
        open def transformLiteral(tree: Literal)(using Context): Tree = tree
        open def transformNew(tree: New)(using Context): Tree = tree
        open def transformTyped(tree: Typed)(using Context): Tree = tree
        open def transformAssign(tree: Assign)(using Context): Tree = tree
        open def transformBlock(tree: Block)(using Context): Tree = tree
        open def transformIf(tree: If)(using Context): Tree = tree
        open def transformClosure(tree: Closure)(using Context): Tree = tree
        open def transformMatch(tree: Match)(using Context): Tree = tree
        open def transformCaseDef(tree: CaseDef)(using Context): Tree = tree
        open def transformLabeled(tree: Labeled)(using Context): Tree = tree
        open def transformReturn(tree: Return)(using Context): Tree = tree
        open def transformWhileDo(tree: WhileDo)(using Context): Tree = tree
        open def transformTry(tree: Try)(using Context): Tree = tree
        open def transformSeqLiteral(tree: SeqLiteral)(using Context): Tree = tree
        open def transformInlined(tree: Inlined)(using Context): Tree = tree
        open def transformQuote(tree: Quote)(using Context): Tree = tree
        open def transformSplice(tree: Splice)(using Context): Tree = tree
        open def transformTypeTree(tree: TypeTree)(using Context): Tree = tree
        open def transformBind(tree: Bind)(using Context): Tree = tree
        open def transformAlternative(tree: Alternative)(using Context): Tree = tree
        open def transformUnApply(tree: UnApply)(using Context): Tree = tree
        open def transformValDef(tree: ValDef)(using Context): Tree = tree
        open def transformDefDef(tree: DefDef)(using Context): Tree = tree
        open def transformTypeDef(tree: TypeDef)(using Context): Tree = tree
        open def transformTemplate(tree: Template)(using Context): Tree = tree
        open def transformPackageDef(tree: PackageDef)(using Context): Tree = tree
        open def transformStats(trees: List[Tree])(using Context): List[Tree] = trees
        open def transformUnit(tree: Tree)(using Context): Tree = tree
        open def transformOther(tree: Tree)(using Context): Tree = tree

        open def transformAllDeep(tree: Tree)(using Context): Tree =
            """ Transform tree using all transforms of current group (including this one)"""
            superPhase.transformTree(tree, 0)

        open def transformFollowingDeep(tree: Tree)(using Context): Tree =
            """ Transform tree using all transforms following the current one in this group"""
            superPhase.transformTree(tree, idxInGroup + 1)

        open def transformFollowing(tree: Tree)(using Context): Tree =
            """ Transform single node using all transforms following the current one in this group"""
            superPhase.transformNode(tree, idxInGroup + 1)

        #[protected]# open def singletonGroup: MegaPhase = new MegaPhase(Array(self))
        #[protected]# open def run(using Context): Unit = singletonGroup.run

        override open def isRunnable(using Context): Boolean =
            super.isRunnable and not ctx.usedBestEffortTasty

from .MegaPhase import *

open class MegaPhase(open val miniPhases: Array[MiniPhase]) extends Phase:
    from .ast.tpd import *

    override open val phaseName: String =
        if (miniPhases.length == 1): miniPhases(0).phaseName
        else: miniPhases.map(_.phaseName).mkString("MegaPhase{", ", ", "}")

    open lazy val shortPhaseName: String =
        """ Used in progress reporting to avoid super long phase names, also the precision is not so important here"""
        if (miniPhases.length == 1): miniPhases(0).phaseName
        else: s"MegaPhase{{{miniPhases.head.phaseName},...,{miniPhases.last.phaseName}}}"

    private var relaxedTypingCache: Boolean := uninitialized
    private var relaxedTypingKnown := False

    override def relaxedTyping: Boolean =
        if (not relaxedTypingKnown):
            relaxedTypingCache := miniPhases.exists(_.relaxedTypingInGroup)
            relaxedTypingKnown := True
        relaxedTypingCache

    override open def isRunnable(using Context): Boolean =
        super.isRunnable and not ctx.usedBestEffortTasty

    private val cpy: TypedTreeCopier = cpyBetweenPhases

    open def transformNode(tree: Tree, start: Int)(using Context): Tree =
        """ Transform node using all phases in this group that have idxInGroup >= start"""
        def goNamed(tree: Tree, start: Int) =
            try:
                match tree:
                case (tree: Ident): goIdent(tree, start)
                case (tree: Select): goSelect(tree, start)
                case (tree: ValDef): goValDef(tree, start)
                case (tree: DefDef): goDefDef(tree, start)
                case (tree: TypeDef): goTypeDef(tree, start)
                case (tree: Labeled): goLabeled(tree, start)
                case (tree: Bind): goBind(tree, start)
                case _: goOther(tree, start)
            except TypeError as ex:
                report.error(ex, tree.srcPos)
                tree

        def goUnnamed(tree: Tree, start: Int) =
            try:
                match tree:
                case (tree: Apply): goApply(tree, start)
                case (tree: TypeTree): goTypeTree(tree, start)
                case (tree: Thicket): cpy.Thicket(tree)(tree.trees.mapConserve(transformNode(_, start)))
                case (tree: This): goThis(tree, start)
                case (tree: Literal): goLiteral(tree, start)
                case (tree: Block): goBlock(tree, start)
                case (tree: TypeApply): goTypeApply(tree, start)
                case (tree: If): goIf(tree, start)
                case (tree: New): goNew(tree, start)
                case (tree: Typed): goTyped(tree, start)
                case (tree: CaseDef): goCaseDef(tree, start)
                case (tree: Closure): goClosure(tree, start)
                case (tree: Assign): goAssign(tree, start)
                case (tree: SeqLiteral): goSeqLiteral(tree, start)
                case (tree: Super): goSuper(tree, start)
                case (tree: Template): goTemplate(tree, start)
                case (tree: Match): goMatch(tree, start)
                case (tree: UnApply): goUnApply(tree, start)
                case (tree: PackageDef): goPackageDef(tree, start)
                case (tree: Try): goTry(tree, start)
                case (tree: Inlined): goInlined(tree, start)
                case (tree: Return): goReturn(tree, start)
                case (tree: WhileDo): goWhileDo(tree, start)
                case (tree: Alternative): goAlternative(tree, start)
                case tree: goOther(tree, start)
            except TypeError as ex:
                report.error(ex, tree.srcPos)
                tree

        if (tree.isInstanceOf[NameTree]): goNamed(tree, start) else: goUnnamed(tree, start)

    open def transformTree(tree: Tree, start: Int)(using Context): Tree =
        """ Transform full tree using all phases in this group that have idxInGroup >= start"""
        inline def inLocalContext[T](inline op: Context ?=> T)(using Context): T =
            sym = tree.symbol
            runWithOwner(if (sym.`is`(PackageVal)): sym.moduleClass else: sym)(op)

        def transformNamed(tree: Tree, start: Int, outerCtx: Context): Tree =
            match tree:
            case (tree: Ident): inContext(prepIdent(tree, start)(using outerCtx))(goIdent(tree, start))
            case (tree: Select):
                inContext(prepSelect(tree, start)(using outerCtx)):
                    qual = transformTree(tree.qualifier, start)
                    goSelect(cpy.Select(tree)(qual, tree.name), start)
            case (tree: ValDef):
                inContext(prepValDef(tree, start)(using outerCtx)):
                    def mapValDef(using Context) =
                        tpt = transformTree(tree.tpt, start)
                        rhs = transformTree(tree.rhs, start)
                        cpy.ValDef(tree)(tree.name, tpt, rhs)

                    if tree.isEmpty: tree
                    else: goValDef(if tree.symbol.exists: inLocalContext(mapValDef) else: mapValDef, start)
            case (tree: DefDef):
                inContext(prepDefDef(tree, start)(using outerCtx)):
                    def mapDefDef(using Context) =
                        paramss = tree.paramss.mapConserve(transformSpecificTrees(_, start)).asInstanceOf[List[ParamClause]]
                        tpt = transformTree(tree.tpt, start)
                        rhs = transformTree(tree.rhs, start)
                        cpy.DefDef(tree)(tree.name, paramss, tpt, rhs)

                    goDefDef(inLocalContext(mapDefDef), start)
            case (tree: TypeDef):
                inContext(prepTypeDef(tree, start)(using outerCtx)):
                    rhs = inLocalContext(transformTree(tree.rhs, start))
                    goTypeDef(cpy.TypeDef(tree)(tree.name, rhs), start)
            case (tree: Labeled):
                inContext(prepLabeled(tree, start)(using outerCtx)):
                    bind = transformTree(tree.bind, start).asInstanceOf[Bind]
                    expr = transformTree(tree.expr, start)
                    goLabeled(cpy.Labeled(tree)(bind, expr), start)
            case (tree: Bind):
                inContext(prepBind(tree, start)(using outerCtx)):
                    body = transformTree(tree.body, start)
                    goBind(cpy.Bind(tree)(tree.name, body), start)
            case _: inContext(prepOther(tree, start)(using outerCtx))(goOther(tree, start))

        def transformUnnamed(tree: Tree, start: Int, outerCtx: Context): Tree =
            match tree:
            case (tree: Apply):
                inContext(prepApply(tree, start)(using outerCtx)):
                    fun = transformTree(tree.fun, start)
                    args = transformTrees(tree.args, start)
                    goApply(cpy.Apply(tree)(fun, args), start)
            case (tree: TypeTree): inContext(prepTypeTree(tree, start)(using outerCtx))(goTypeTree(tree, start))
            case (tree: Thicket): cpy.Thicket(tree)(transformTrees(tree.trees, start))
            case (tree: This): inContext(prepThis(tree, start)(using outerCtx))(goThis(tree, start))
            case (tree: Literal): inContext(prepLiteral(tree, start)(using outerCtx))(goLiteral(tree, start))
            case (tree: Block): inContext(prepBlock(tree, start)(using outerCtx))(transformBlock(tree, start))
            case (tree: TypeApply):
                inContext(prepTypeApply(tree, start)(using outerCtx)):
                    fun = transformTree(tree.fun, start)
                    args = transformTrees(tree.args, start)
                    goTypeApply(cpy.TypeApply(tree)(fun, args), start)
            case (tree: If):
                inContext(prepIf(tree, start)(using outerCtx)):
                    cond = transformTree(tree.cond, start)
                    thenp = transformTree(tree.thenp, start)
                    elsep = transformTree(tree.elsep, start)
                    goIf(cpy.If(tree)(cond, thenp, elsep), start)
            case (tree: New):
                inContext(prepNew(tree, start)(using outerCtx)):
                    tpt = transformTree(tree.tpt, start)
                    goNew(cpy.New(tree)(tpt), start)
            case (tree: Typed):
                inContext(prepTyped(tree, start)(using outerCtx)):
                    expr = transformTree(tree.expr, start)
                    tpt = transformTree(tree.tpt, start)
                    goTyped(cpy.Typed(tree)(expr, tpt), start)
            case (tree: CaseDef):
                inContext(prepCaseDef(tree, start)(using outerCtx)):
                    pat = withMode(Mode.Pattern)(transformTree(tree.pat, start))
                    guard = transformTree(tree.guard, start)
                    body = transformTree(tree.body, start)
                    goCaseDef(cpy.CaseDef(tree)(pat, guard, body), start)
            case (tree: Closure):
                inContext(prepClosure(tree, start)(using outerCtx)):
                    env = transformTrees(tree.env, start)
                    meth = transformTree(tree.meth, start)
                    tpt = transformTree(tree.tpt, start)
                    goClosure(cpy.Closure(tree)(env, meth, tpt), start)
            case (tree: Assign):
                inContext(prepAssign(tree, start)(using outerCtx)):
                    lhs = transformTree(tree.lhs, start)
                    rhs = transformTree(tree.rhs, start)
                    goAssign(cpy.Assign(tree)(lhs, rhs), start)
            case (tree: SeqLiteral):
                inContext(prepSeqLiteral(tree, start)(using outerCtx)):
                    elems = transformTrees(tree.elems, start)
                    elemtpt = transformTree(tree.elemtpt, start)
                    goSeqLiteral(cpy.SeqLiteral(tree)(elems, elemtpt), start)
            case (tree: Super): inContext(prepSuper(tree, start)(using outerCtx))(goSuper(tree, start))
            case (tree: Template):
                inContext(prepTemplate(tree, start)(using outerCtx)):
                    constr = transformSpecificTree(tree.constr, start)
                    parents = transformTrees(tree.parents, start)(using ctx.superCallContext)
                    _self_ = transformSpecificTree(tree._self_, start)
                    body = transformStats(tree.body, tree.symbol, start)
                    goTemplate(cpy.Template(tree)(constr, parents, Nil, _self_, body), start)
            case (tree: Match):
                inContext(prepMatch(tree, start)(using outerCtx)):
                    selector = transformTree(tree.selector, start)
                    cases = transformSpecificTrees(tree.cases, start)
                    goMatch(cpy.Match(tree)(selector, cases), start)
            case (tree: UnApply):
                inContext(prepUnApply(tree, start)(using outerCtx)):
                    fun = transformTree(tree.fun, start)
                    implicits = transformTrees(tree.implicits, start)
                    patterns = transformTrees(tree.patterns, start)
                    goUnApply(cpy.UnApply(tree)(fun, implicits, patterns), start)
            case (tree: PackageDef):
                inContext(prepPackageDef(tree, start)(using outerCtx)):
                    def mapPackage(using Context) =
                        pid = transformSpecificTree(tree.pid, start)
                        stats = transformStats(tree.stats, tree.symbol, start)
                        cpy.PackageDef(tree)(pid, stats)

                    goPackageDef(inLocalContext(mapPackage), start)
            case (tree: Try):
                inContext(prepTry(tree, start)(using outerCtx)):
                    expr = transformTree(tree.expr, start)
                    cases = transformSpecificTrees(tree.cases, start)
                    finalizer = transformTree(tree.finalizer, start)
                    goTry(cpy.Try(tree)(expr, cases, finalizer), start)
            case (tree: Inlined):
                inContext(prepInlined(tree, start)(using outerCtx)):
                    bindings = transformSpecificTrees(tree.bindings, start)
                    expansion = transformTree(tree.expansion, start)(using inlineContext(tree))
                    goInlined(cpy.Inlined(tree)(tree.call, bindings, expansion), start)
            case (tree: Quote):
                inContext(prepQuote(tree, start)(using outerCtx)):
                    body = transformTree(tree.body, start)(using quoteContext)
                    goQuote(cpy.Quote(tree)(body, Nil), start)
            case (tree: Splice):
                inContext(prepSplice(tree, start)(using outerCtx)):
                    expr = transformTree(tree.expr, start)(using spliceContext)
                    goSplice(cpy.Splice(tree)(expr), start)
            case (tree: Return):
                inContext(prepReturn(tree, start)(using outerCtx)):
                    expr = transformTree(tree.expr, start)
                    goReturn(cpy.Return(tree)(expr, tree.`from`), start)
                    # don't transform `tree.from`, as this is not a normal ident, but
                    # a pointer to the enclosing method.
            case (tree: WhileDo):
                inContext(prepWhileDo(tree, start)(using outerCtx)):
                    cond = transformTree(tree.cond, start)
                    body = transformTree(tree.body, start)
                    goWhileDo(cpy.WhileDo(tree)(cond, body), start)
            case (tree: Alternative):
                inContext(prepAlternative(tree, start)(using outerCtx)):
                    trees = transformTrees(tree.trees, start)
                    goAlternative(cpy.Alternative(tree)(trees), start)
            case tree: inContext(prepOther(tree, start)(using outerCtx))(goOther(tree, start))

        # try
        if (tree.source != ctx.source and tree.source.exists):
            transformTree(tree, start)(using ctx.withSource(tree.source))
        else if (tree.isInstanceOf[NameTree]): transformNamed(tree, start, ctx)
        else: transformUnnamed(tree, start, ctx)
        # catch case ex: AssertionError =>
        #  println(i"error while transforming $tree")
        #  throw ex

    open def transformSpecificTree[T <: Tree](tree: T, start: Int)(using Context): T =
        transformTree(tree, start).asInstanceOf[T]

    open def transformStats(trees: List[Tree], exprOwner: Symbol, start: Int)(using Context): List[Tree] =
        nestedCtx = prepStats(trees, start)
        trees1 = trees.mapStatements(exprOwner, transformTree(_, start), stats1 => stats1)(using nestedCtx)
        goStats(trees1, start)(using nestedCtx)

    open def transformBlock(tree: Block, start: Int)(using Context): Tree =
        nestedCtx = prepStats(tree.stats, start)

        block1 =
            tree.stats.mapStatements(ctx.owner, transformTree(_, start), stats1 =>
                ctx ?=>
                    stats2 = goStats(stats1, start)(using nestedCtx)
                    expr2 = transformTree(tree.expr, start)
                    cpy.Block(tree)(stats2, expr2)
            )(using nestedCtx)

        goBlock(block1, start)

    open def transformUnit(tree: Tree)(using Context): Tree =
        nestedCtx = prepUnit(tree, 0)
        tree1 = transformTree(tree, 0)(using nestedCtx)
        goUnit(tree1, 0)(using nestedCtx)

    open def transformTrees(trees: List[Tree], start: Int)(using Context): List[Tree] =
        trees.flattenedMapConserve(transformTree(_, start))

    open def transformSpecificTrees[T <: Tree](trees: List[T], start: Int)(using Context): List[T] =
        transformTrees(trees, start).asInstanceOf[List[T]]

    #[protected]# open def run(using Context): Unit =
        ctx.compilationUnit.tpdTree :=
            atPhase(miniPhases.last.next)(transformUnit(ctx.compilationUnit.tpdTree))

    # Initialization code

    private val clsMethodsCache = new java.util.IdentityHashMap[Class[?], Set[String]]
    """ Class#getDeclaredMethods is slow, and we want to search by name, so we cache its output"""

    private def defines(phase: MiniPhase, name: String) =
        """ Does `phase` contain a redefinition of method `name`?
            (which is a method of MiniPhase)
        """
        def hasRedefinedMethod(cls: Class[?]): Boolean =
            if (cls.eq(classOf[MiniPhase])): False
            else:
                var clsMethods := clsMethodsCache.get(cls)
                if (clsMethods == None):
                    clsMethods := cls.getDeclaredMethods.map(_.getName).toSet
                    clsMethodsCache.put(cls, clsMethods)
                clsMethods(name) or hasRedefinedMethod(cls.getSuperclass.nn)

        hasRedefinedMethod(phase.getClass)

    private def newNxArray = new Array[MiniPhase | Null](miniPhases.length + 1)
    private val emptyNxArray = newNxArray

    private def init(methName: String): Array[MiniPhase | Null] =
        var nx: Array[MiniPhase | Null] := emptyNxArray
        for idx in miniPhases.length - 1 `to` 0 `by` -1:
            subPhase = miniPhases(idx)
            if (defines(subPhase, methName)):
                if (nx `eq` emptyNxArray): nx := newNxArray
                nx(idx) := subPhase
            else if (nx `ne` emptyNxArray): nx(idx) := nx(idx + 1)
        nx

    private val nxIdentPrepPhase = init("prepareForIdent")
    private val nxIdentTransPhase = init("transformIdent")
    private val nxSelectPrepPhase = init("prepareForSelect")
    private val nxSelectTransPhase = init("transformSelect")
    private val nxThisPrepPhase = init("prepareForThis")
    private val nxThisTransPhase = init("transformThis")
    private val nxSuperPrepPhase = init("prepareForSuper")
    private val nxSuperTransPhase = init("transformSuper")
    private val nxApplyPrepPhase = init("prepareForApply")
    private val nxApplyTransPhase = init("transformApply")
    private val nxTypeApplyPrepPhase = init("prepareForTypeApply")
    private val nxTypeApplyTransPhase = init("transformTypeApply")
    private val nxLiteralPrepPhase = init("prepareForLiteral")
    private val nxLiteralTransPhase = init("transformLiteral")
    private val nxNewPrepPhase = init("prepareForNew")
    private val nxNewTransPhase = init("transformNew")
    private val nxTypedPrepPhase = init("prepareForTyped")
    private val nxTypedTransPhase = init("transformTyped")
    private val nxAssignPrepPhase = init("prepareForAssign")
    private val nxAssignTransPhase = init("transformAssign")
    private val nxBlockPrepPhase = init("prepareForBlock")
    private val nxBlockTransPhase = init("transformBlock")
    private val nxIfPrepPhase = init("prepareForIf")
    private val nxIfTransPhase = init("transformIf")
    private val nxClosurePrepPhase = init("prepareForClosure")
    private val nxClosureTransPhase = init("transformClosure")
    private val nxMatchPrepPhase = init("prepareForMatch")
    private val nxMatchTransPhase = init("transformMatch")
    private val nxCaseDefPrepPhase = init("prepareForCaseDef")
    private val nxCaseDefTransPhase = init("transformCaseDef")
    private val nxLabeledPrepPhase = init("prepareForLabeled")
    private val nxLabeledTransPhase = init("transformLabeled")
    private val nxReturnPrepPhase = init("prepareForReturn")
    private val nxReturnTransPhase = init("transformReturn")
    private val nxWhileDoPrepPhase = init("prepareForWhileDo")
    private val nxWhileDoTransPhase = init("transformWhileDo")
    private val nxTryPrepPhase = init("prepareForTry")
    private val nxTryTransPhase = init("transformTry")
    private val nxSeqLiteralPrepPhase = init("prepareForSeqLiteral")
    private val nxSeqLiteralTransPhase = init("transformSeqLiteral")
    private val nxInlinedPrepPhase = init("prepareForInlined")
    private val nxInlinedTransPhase = init("transformInlined")
    private val nxQuotePrepPhase = init("prepareForQuote")
    private val nxQuoteTransPhase = init("transformQuote")
    private val nxSplicePrepPhase = init("prepareForPrep")
    private val nxSpliceTransPhase = init("transformSplice")
    private val nxTypeTreePrepPhase = init("prepareForTypeTree")
    private val nxTypeTreeTransPhase = init("transformTypeTree")
    private val nxBindPrepPhase = init("prepareForBind")
    private val nxBindTransPhase = init("transformBind")
    private val nxAlternativePrepPhase = init("prepareForAlternative")
    private val nxAlternativeTransPhase = init("transformAlternative")
    private val nxUnApplyPrepPhase = init("prepareForUnApply")
    private val nxUnApplyTransPhase = init("transformUnApply")
    private val nxValDefPrepPhase = init("prepareForValDef")
    private val nxValDefTransPhase = init("transformValDef")
    private val nxDefDefPrepPhase = init("prepareForDefDef")
    private val nxDefDefTransPhase = init("transformDefDef")
    private val nxTypeDefPrepPhase = init("prepareForTypeDef")
    private val nxTypeDefTransPhase = init("transformTypeDef")
    private val nxTemplatePrepPhase = init("prepareForTemplate")
    private val nxTemplateTransPhase = init("transformTemplate")
    private val nxPackageDefPrepPhase = init("prepareForPackageDef")
    private val nxPackageDefTransPhase = init("transformPackageDef")
    private val nxStatsPrepPhase = init("prepareForStats")
    private val nxStatsTransPhase = init("transformStats")
    private val nxUnitPrepPhase = init("prepareForUnit")
    private val nxUnitTransPhase = init("transformUnit")
    private val nxOtherPrepPhase = init("prepareForOther")
    private val nxOtherTransPhase = init("transformOther")
    for (phase, idx) in miniPhases.zipWithIndex:
        phase.superPhase := self
        phase.idxInGroup := idx

    # Boilerplate snippets

    open def prepIdent(tree: Ident, start: Int)(using Context): Context =
        phase = nxIdentPrepPhase(start)
        if (phase == None): ctx
        else: prepIdent(tree, phase.idxInGroup + 1)(using phase.prepareForIdent(tree))

    open def goIdent(tree: Ident, start: Int)(using Context): Tree =
        phase = nxIdentTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformIdent(tree):
            case (tree1: Ident): goIdent(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepSelect(tree: Select, start: Int)(using Context): Context =
        phase = nxSelectPrepPhase(start)
        if (phase == None): ctx
        else: prepSelect(tree, phase.idxInGroup + 1)(using phase.prepareForSelect(tree))

    open def goSelect(tree: Select, start: Int)(using Context): Tree =
        phase = nxSelectTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformSelect(tree):
            case (tree1: Select): goSelect(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepThis(tree: This, start: Int)(using Context): Context =
        phase = nxThisPrepPhase(start)
        if (phase == None): ctx else: prepThis(tree, phase.idxInGroup + 1)(using phase.prepareForThis(tree))

    open def goThis(tree: This, start: Int)(using Context): Tree =
        phase = nxThisTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformThis(tree):
            case (tree1: This): goThis(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepSuper(tree: Super, start: Int)(using Context): Context =
        phase = nxSuperPrepPhase(start)
        if (phase == None): ctx
        else: prepSuper(tree, phase.idxInGroup + 1)(using phase.prepareForSuper(tree))

    open def goSuper(tree: Super, start: Int)(using Context): Tree =
        phase = nxSuperTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformSuper(tree):
            case (tree1: Super): goSuper(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepApply(tree: Apply, start: Int)(using Context): Context =
        phase = nxApplyPrepPhase(start)
        if (phase == None): ctx
        else: prepApply(tree, phase.idxInGroup + 1)(using phase.prepareForApply(tree))

    open def goApply(tree: Apply, start: Int)(using Context): Tree =
        phase = nxApplyTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformApply(tree):
            case (tree1: Apply): goApply(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepTypeApply(tree: TypeApply, start: Int)(using Context): Context =
        phase = nxTypeApplyPrepPhase(start)
        if (phase == None): ctx
        else: prepTypeApply(tree, phase.idxInGroup + 1)(using phase.prepareForTypeApply(tree))

    open def goTypeApply(tree: TypeApply, start: Int)(using Context): Tree =
        phase = nxTypeApplyTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformTypeApply(tree):
            case (tree1: TypeApply): goTypeApply(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepLiteral(tree: Literal, start: Int)(using Context): Context =
        phase = nxLiteralPrepPhase(start)
        if (phase == None): ctx
        else: prepLiteral(tree, phase.idxInGroup + 1)(using phase.prepareForLiteral(tree))

    open def goLiteral(tree: Literal, start: Int)(using Context): Tree =
        phase = nxLiteralTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformLiteral(tree):
            case (tree1: Literal): goLiteral(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepNew(tree: New, start: Int)(using Context): Context =
        phase = nxNewPrepPhase(start)
        if (phase == None): ctx else: prepNew(tree, phase.idxInGroup + 1)(using phase.prepareForNew(tree))

    open def goNew(tree: New, start: Int)(using Context): Tree =
        phase = nxNewTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformNew(tree):
            case (tree1: New): goNew(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepTyped(tree: Typed, start: Int)(using Context): Context =
        phase = nxTypedPrepPhase(start)
        if (phase == None): ctx
        else: prepTyped(tree, phase.idxInGroup + 1)(using phase.prepareForTyped(tree))

    open def goTyped(tree: Typed, start: Int)(using Context): Tree =
        phase = nxTypedTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformTyped(tree):
            case (tree1: Typed): goTyped(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepAssign(tree: Assign, start: Int)(using Context): Context =
        phase = nxAssignPrepPhase(start)
        if (phase == None): ctx
        else: prepAssign(tree, phase.idxInGroup + 1)(using phase.prepareForAssign(tree))

    open def goAssign(tree: Assign, start: Int)(using Context): Tree =
        phase = nxAssignTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformAssign(tree):
            case (tree1: Assign): goAssign(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepBlock(tree: Block, start: Int)(using Context): Context =
        phase = nxBlockPrepPhase(start)
        if (phase == None): ctx
        else: prepBlock(tree, phase.idxInGroup + 1)(using phase.prepareForBlock(tree))

    open def goBlock(tree: Block, start: Int)(using Context): Tree =
        phase = nxBlockTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformBlock(tree):
            case (tree1: Block): goBlock(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepIf(tree: If, start: Int)(using Context): Context =
        phase = nxIfPrepPhase(start)
        if (phase == None): ctx else: prepIf(tree, phase.idxInGroup + 1)(using phase.prepareForIf(tree))

    open def goIf(tree: If, start: Int)(using Context): Tree =
        phase = nxIfTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformIf(tree):
            case (tree1: If): goIf(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepClosure(tree: Closure, start: Int)(using Context): Context =
        phase = nxClosurePrepPhase(start)
        if (phase == None): ctx
        else: prepClosure(tree, phase.idxInGroup + 1)(using phase.prepareForClosure(tree))

    open def goClosure(tree: Closure, start: Int)(using Context): Tree =
        phase = nxClosureTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformClosure(tree):
            case (tree1: Closure): goClosure(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepMatch(tree: Match, start: Int)(using Context): Context =
        phase = nxMatchPrepPhase(start)
        if (phase == None): ctx
        else: prepMatch(tree, phase.idxInGroup + 1)(using phase.prepareForMatch(tree))

    open def goMatch(tree: Match, start: Int)(using Context): Tree =
        phase = nxMatchTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformMatch(tree):
            case (tree1: Match): goMatch(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepCaseDef(tree: CaseDef, start: Int)(using Context): Context =
        phase = nxCaseDefPrepPhase(start)
        if (phase == None): ctx
        else: prepCaseDef(tree, phase.idxInGroup + 1)(using phase.prepareForCaseDef(tree))

    open def goCaseDef(tree: CaseDef, start: Int)(using Context): Tree =
        phase = nxCaseDefTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformCaseDef(tree):
            case (tree1: CaseDef): goCaseDef(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepLabeled(tree: Labeled, start: Int)(using Context): Context =
        phase = nxLabeledPrepPhase(start)
        if (phase == None): ctx
        else: prepLabeled(tree, phase.idxInGroup + 1)(using phase.prepareForLabeled(tree))

    open def goLabeled(tree: Labeled, start: Int)(using Context): Tree =
        phase = nxLabeledTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformLabeled(tree):
            case (tree1: Labeled): goLabeled(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepReturn(tree: Return, start: Int)(using Context): Context =
        phase = nxReturnPrepPhase(start)
        if (phase == None): ctx
        else: prepReturn(tree, phase.idxInGroup + 1)(using phase.prepareForReturn(tree))

    open def goReturn(tree: Return, start: Int)(using Context): Tree =
        phase = nxReturnTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformReturn(tree):
            case (tree1: Return): goReturn(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepWhileDo(tree: WhileDo, start: Int)(using Context): Context =
        phase = nxWhileDoPrepPhase(start)
        if (phase == None): ctx
        else: prepWhileDo(tree, phase.idxInGroup + 1)(using phase.prepareForWhileDo(tree))

    open def goWhileDo(tree: WhileDo, start: Int)(using Context): Tree =
        phase = nxWhileDoTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformWhileDo(tree):
            case (tree1: WhileDo): goWhileDo(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepTry(tree: Try, start: Int)(using Context): Context =
        phase = nxTryPrepPhase(start)
        if (phase == None): ctx else: prepTry(tree, phase.idxInGroup + 1)(using phase.prepareForTry(tree))

    open def goTry(tree: Try, start: Int)(using Context): Tree =
        phase = nxTryTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformTry(tree):
            case (tree1: Try): goTry(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepSeqLiteral(tree: SeqLiteral, start: Int)(using Context): Context =
        phase = nxSeqLiteralPrepPhase(start)
        if (phase == None): ctx
        else: prepSeqLiteral(tree, phase.idxInGroup + 1)(using phase.prepareForSeqLiteral(tree))

    open def goSeqLiteral(tree: SeqLiteral, start: Int)(using Context): Tree =
        phase = nxSeqLiteralTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformSeqLiteral(tree):
            case (tree1: SeqLiteral): goSeqLiteral(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepInlined(tree: Inlined, start: Int)(using Context): Context =
        phase = nxInlinedPrepPhase(start)
        if (phase == None): ctx
        else: prepInlined(tree, phase.idxInGroup + 1)(using phase.prepareForInlined(tree))

    open def goInlined(tree: Inlined, start: Int)(using Context): Tree =
        phase = nxInlinedTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformInlined(tree):
            case (tree1: Inlined): goInlined(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepQuote(tree: Quote, start: Int)(using Context): Context =
        phase = nxQuotePrepPhase(start)
        if (phase == None): ctx
        else: prepQuote(tree, phase.idxInGroup + 1)(using phase.prepareForQuote(tree))

    open def goQuote(tree: Quote, start: Int)(using Context): Tree =
        phase = nxQuoteTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformQuote(tree):
            case (tree1: Quote): goQuote(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepSplice(tree: Splice, start: Int)(using Context): Context =
        phase = nxSplicePrepPhase(start)
        if (phase == None): ctx
        else: prepSplice(tree, phase.idxInGroup + 1)(using phase.prepareForSplice(tree))

    open def goSplice(tree: Splice, start: Int)(using Context): Tree =
        phase = nxSpliceTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformSplice(tree):
            case (tree1: Splice): goSplice(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepTypeTree(tree: TypeTree, start: Int)(using Context): Context =
        phase = nxTypeTreePrepPhase(start)
        if (phase == None): ctx
        else: prepTypeTree(tree, phase.idxInGroup + 1)(using phase.prepareForTypeTree(tree))

    open def goTypeTree(tree: TypeTree, start: Int)(using Context): Tree =
        phase = nxTypeTreeTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformTypeTree(tree):
            case (tree1: TypeTree): goTypeTree(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepBind(tree: Bind, start: Int)(using Context): Context =
        phase = nxBindPrepPhase(start)
        if (phase == None): ctx else: prepBind(tree, phase.idxInGroup + 1)(using phase.prepareForBind(tree))

    open def goBind(tree: Bind, start: Int)(using Context): Tree =
        phase = nxBindTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformBind(tree):
            case (tree1: Bind): goBind(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepAlternative(tree: Alternative, start: Int)(using Context): Context =
        phase = nxAlternativePrepPhase(start)
        if (phase == None): ctx
        else: prepAlternative(tree, phase.idxInGroup + 1)(using phase.prepareForAlternative(tree))

    open def goAlternative(tree: Alternative, start: Int)(using Context): Tree =
        phase = nxAlternativeTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformAlternative(tree):
            case (tree1: Alternative): goAlternative(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepUnApply(tree: UnApply, start: Int)(using Context): Context =
        phase = nxUnApplyPrepPhase(start)
        if (phase == None): ctx
        else: prepUnApply(tree, phase.idxInGroup + 1)(using phase.prepareForUnApply(tree))

    open def goUnApply(tree: UnApply, start: Int)(using Context): Tree =
        phase = nxUnApplyTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformUnApply(tree):
            case (tree1: UnApply): goUnApply(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepValDef(tree: ValDef, start: Int)(using Context): Context =
        phase = nxValDefPrepPhase(start)
        if (phase == None): ctx
        else: prepValDef(tree, phase.idxInGroup + 1)(using phase.prepareForValDef(tree))

    open def goValDef(tree: ValDef, start: Int)(using Context): Tree =
        phase = nxValDefTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformValDef(tree):
            case (tree1: ValDef): goValDef(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepDefDef(tree: DefDef, start: Int)(using Context): Context =
        phase = nxDefDefPrepPhase(start)
        if (phase == None): ctx
        else: prepDefDef(tree, phase.idxInGroup + 1)(using phase.prepareForDefDef(tree))

    open def goDefDef(tree: DefDef, start: Int)(using Context): Tree =
        phase = nxDefDefTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformDefDef(tree):
            case (tree1: DefDef): goDefDef(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepTypeDef(tree: TypeDef, start: Int)(using Context): Context =
        phase = nxTypeDefPrepPhase(start)
        if (phase == None): ctx
        else: prepTypeDef(tree, phase.idxInGroup + 1)(using phase.prepareForTypeDef(tree))

    open def goTypeDef(tree: TypeDef, start: Int)(using Context): Tree =
        phase = nxTypeDefTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformTypeDef(tree):
            case (tree1: TypeDef): goTypeDef(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepTemplate(tree: Template, start: Int)(using Context): Context =
        phase = nxTemplatePrepPhase(start)
        if (phase == None): ctx
        else: prepTemplate(tree, phase.idxInGroup + 1)(using phase.prepareForTemplate(tree))

    open def goTemplate(tree: Template, start: Int)(using Context): Tree =
        phase = nxTemplateTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformTemplate(tree):
            case (tree1: Template): goTemplate(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepPackageDef(tree: PackageDef, start: Int)(using Context): Context =
        phase = nxPackageDefPrepPhase(start)
        if (phase == None): ctx
        else: prepPackageDef(tree, phase.idxInGroup + 1)(using phase.prepareForPackageDef(tree))

    open def goPackageDef(tree: PackageDef, start: Int)(using Context): Tree =
        phase = nxPackageDefTransPhase(start)
        if (phase == None): tree
        else:
            match phase.transformPackageDef(tree):
            case (tree1: PackageDef): goPackageDef(tree1, phase.idxInGroup + 1)
            case tree1: transformNode(tree1, phase.idxInGroup + 1)

    open def prepStats(trees: List[Tree], start: Int)(using Context): Context =
        phase = nxStatsPrepPhase(start)
        if (phase == None): ctx
        else: prepStats(trees, phase.idxInGroup + 1)(using phase.prepareForStats(trees))

    open def goStats(trees: List[Tree], start: Int)(using Context): List[Tree] =
        phase = nxStatsTransPhase(start)
        if (phase == None): trees else: goStats(phase.transformStats(trees), phase.idxInGroup + 1)

    open def prepUnit(tree: Tree, start: Int)(using Context): Context =
        phase = nxUnitPrepPhase(start)
        if (phase == None): ctx else: prepUnit(tree, phase.idxInGroup + 1)(using phase.prepareForUnit(tree))

    open def goUnit(tree: Tree, start: Int)(using Context): Tree =
        phase = nxUnitTransPhase(start)
        if (phase == None): tree else: goUnit(phase.transformUnit(tree), phase.idxInGroup + 1)

    open def prepOther(tree: Tree, start: Int)(using Context): Context =
        phase = nxOtherPrepPhase(start)
        if (phase == None): ctx
        else: prepOther(tree, phase.idxInGroup + 1)(using phase.prepareForOther(tree))

    open def goOther(tree: Tree, start: Int)(using Context): Tree =
        phase = nxOtherTransPhase(start)
        if (phase == None): tree else: goOther(phase.transformOther(tree), phase.idxInGroup + 1)
