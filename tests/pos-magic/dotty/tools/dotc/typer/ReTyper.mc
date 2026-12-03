# package dotty.tools.dotc
# package typer
from .core import *
from .Contexts import *
from .Types import *
from .Symbols import *
from .StdNames import *
from .Decorators import *
from .typer.ProtoTypes import *
from .ast import tpd, untpd
from .util.Spans import Span
from .Nullables import *
from .staging.StagingLevel import *

open class ReTyper(nestingLevel: Int = 0) extends Typer(nestingLevel), Checking.ReChecking:
    """ A version of Typer that keeps all symbols defined and referenced in a
        previously typed tree.

        All definition nodes keep their symbols. All leaf nodes for idents, selects,
        and TypeTrees keep their types. Indexing is a no-op.

        Otherwise, everything is as in Typer.
    """
    from .tpd import *

    private def assertTyped(tree: untpd.Tree)(using Context): Unit =
        assert(tree.hasType, i"{tree} {tree.getClass} {tree.uniqueId}")

    #[protected]# open def promote(tree: untpd.Tree)(using Context): tree.ThisTree[Type] =
        """ Checks that the given tree has been typed"""
        assertTyped(tree)
        tree.withType(tree.typeOpt)

    override open def typedIdent(tree: untpd.Ident, pt: Type)(using Context): Tree = promote(tree)

    override open def typedSelect(tree: untpd.Select, pt: Type)(using Context): Tree =
        assertTyped(tree)
        qual1 = withoutMode(Mode.Pattern)(typed(tree.qualifier, AnySelectionProto))
        untpd.cpy.Select(tree)(qual1, tree.name).withType(tree.typeOpt)

    override open def typedLiteral(tree: untpd.Literal)(using ctc: Context): Tree = promote(tree)
    override open def typedThis(tree: untpd.This)(using Context): Tree = promote(tree)
    override open def typedSuper(tree: untpd.Super, pt: Type)(using Context): Tree = promote(tree)
    override open def typedImport(tree: untpd.Import)(using Context): Tree = promote(tree)

    override open def typedTyped(tree: untpd.Typed, pt: Type)(using Context): Tree =
        assertTyped(tree)
        tpt1 = checkSimpleKinded(typedType(tree.tpt))

        expr1 =
            match tree.expr:
            case (id: untpd.Ident) if (ctx.mode `is` Mode.Pattern) and untpd.isVarPattern(id) and (id.name == nme.WILDCARD or id.name == nme.WILDCARD_STAR):
                tree.expr.withType(tpt1.tpe)
            case _: typed(tree.expr)

        result = untpd.cpy.Typed(tree)(expr1, tpt1).withType(tree.typeOpt)
        if ctx.mode.isExpr: result.withNotNullInfo(expr1.notNullInfo) else: result

    override open def typedTypeTree(tree: untpd.TypeTree, pt: Type)(using Context): TypeTree =
        promote(tree)

    override open def typedRefinedTypeTree(tree: untpd.RefinedTypeTree)(using Context): TypTree =
        promote(TypeTree(tree.typeOpt).withSpan(tree.span))

    override open def typedExport(exp: untpd.Export)(using Context): Export = promote(exp)

    override open def typedBind(tree: untpd.Bind, pt: Type)(using Context): Bind =
        assertTyped(tree)
        body1 = typed(tree.body, pt)
        untpd.cpy.Bind(tree)(tree.name, body1).withType(tree.typeOpt)

    override open def typedUnApply(tree: untpd.UnApply, selType: Type)(using Context): UnApply =
        fun1 =
            # retract PatternOrTypeBits like in typedExpr
            withoutMode(Mode.PatternOrTypeBits)(typedUnadapted(tree.fun, AnyFunctionProto))

        implicits1 = tree.implicits.map(typedExpr(_))
        patterns1 = tree.patterns.mapconserve(pat => typed(pat, pat.typeOpt))
        untpd.cpy.UnApply(tree)(fun1, implicits1, patterns1).withType(tree.typeOpt)

    override open def typedUnApply(tree: untpd.Apply, selType: Type)(using Context): Tree =
        typedApply(tree, selType)

    override open def typedInlined(tree: untpd.Inlined, pt: Type)(using Context): Tree =
        val (bindings1, exprCtx) = typedBlockStats(tree.bindings)
        expansion1 = typed(tree.expansion, pt)(using inlineContext(promote(tree))(using exprCtx))
        untpd.cpy.Inlined(tree)(tree.call, bindings1.asInstanceOf[List[MemberDef]], expansion1).withType:
            avoidingType(expansion1, bindings1)

    override open def typedQuote(tree: untpd.Quote, pt: Type)(using Context): Tree =
        assertTyped(tree)
        body1 = typed(tree.body, promote(tree).bodyType)(using quoteContext)
        for tag in tree.tags: assertTyped(tag)
        untpd.cpy.Quote(tree)(body1, tree.tags).withType(tree.typeOpt)

    override open def typedSplice(tree: untpd.Splice, pt: Type)(using Context): Tree =
        assertTyped(tree)
        exprType = #[ Expr[T] ]# defn.QuotedExprClass.typeRef.appliedTo(tree.typeOpt)
        quoteType = #[ Quotes ?=> Expr[T] ]# defn.FunctionType(1, isContextual = True).appliedTo(defn.QuotesClass.typeRef, exprType)
        expr1 = typed(tree.expr, quoteType)(using spliceContext)
        untpd.cpy.Splice(tree)(expr1).withType(tree.typeOpt)

    override open def typedQuotePattern(tree: untpd.QuotePattern, pt: Type)(using Context): Tree =
        assertTyped(tree)
        bindings1 = tree.bindings.map(typed(_))

        bodyCtx =
            quoteContext.retractMode(Mode.Pattern).addMode:
                if tree.body.isType: Mode.QuotedTypePattern else: Mode.QuotedExprPattern

        body1 = typed(tree.body, promote(tree).bodyType)(using bodyCtx)
        quotes1 = typed(tree.quotes, defn.QuotesClass.typeRef)
        untpd.cpy.QuotePattern(tree)(bindings1, body1, quotes1).withType(tree.typeOpt)

    override open def typedSplicePattern(tree: untpd.SplicePattern, pt: Type)(using Context): Tree =
        assertTyped(tree)
        typeargs1 = tree.typeargs.mapconserve(typedType(_))
        args1 = tree.args.mapconserve(typedExpr(_))

        patternTpe =
            if not typeargs1.isEmpty:
                QuotesAndSplices.PolyFunctionOf(typeargs1.map(_.tpe), args1.map(_.tpe), tree.typeOpt)
            else if args1.isEmpty: tree.typeOpt
            else: defn.FunctionType(args1.size).appliedTo(args1.map(_.tpe) :+ tree.typeOpt)

        bodyCtx = spliceContext.addMode(Mode.Pattern).retractMode(Mode.QuotedPatternBits)
        body1 = typed(tree.body, defn.QuotedExprClass.typeRef.appliedTo(patternTpe))(using bodyCtx)
        untpd.cpy.SplicePattern(tree)(body1, typeargs1, args1).withType(tree.typeOpt)

    override open def typedHole(tree: untpd.Hole, pt: Type)(using Context): Tree = promote(tree)

    override open def localDummy(cls: ClassSymbol, impl: untpd.Template)(using Context): Symbol =
        impl.symbol

    override open def retrieveSym(tree: untpd.Tree)(using Context): Symbol = tree.symbol
    override open def symbolOfTree(tree: untpd.Tree)(using Context): Symbol = tree.symbol
    override open def localTyper(sym: Symbol): Typer = self
    override open def index(trees: List[untpd.Tree])(using Context): Context = ctx

    override open def tryInsertApplyOrImplicit(tree: Tree, pt: ProtoType, locked: TypeVars)(fallBack: => Tree)(using Context): Tree =
        fallBack

    override open def completeAnnotations(mdef: untpd.MemberDef, sym: Symbol)(using Context): Unit = ()

    override open def ensureConstrCall(cls: ClassSymbol, parent: Tree, psym: Symbol)(using Context): Tree =
        parent

    override open def handleUnexpectedFunType(tree: untpd.Apply, fun: Tree)(using Context): Tree =
        match fun.tpe:
        case (mt: MethodType):
            val args: List[Tree] = tree.args.zipWithConserve(mt.paramInfos)(typedExpr)
            assignType(untpd.cpy.Apply(tree)(fun, args), fun, args)
        case _: super.handleUnexpectedFunType(tree, fun)

    override open def addCanThrowCapabilities(expr: untpd.Tree, cases: List[CaseDef])(using Context): untpd.Tree =
        expr

    override open def inlineExpansion(mdef: DefDef)(using Context): List[Tree] = mdef :: Nil

    override open def inferView(`from`: Tree, to: Type)(using Context): Implicits.SearchResult =
        Implicits.NoMatchingImplicitsFailure

    override open def checkCanEqual(left: Tree, right: Tree, span: Span)(using Context): Unit = ()
    override open def widenEnumCase(tree: Tree, pt: Type)(using Context): Tree = tree

    override #[protected]# open def addAccessorDefs(cls: Symbol, body: List[Tree])(using Context): List[Tree] =
        body

    override #[protected]# open def checkEqualityEvidence(tree: tpd.Tree, pt: Type)(using Context): Tree =
        tree

    override #[protected]# open def matchingApply(methType: MethodOrPoly, pt: FunProto)(using Context): Boolean =
        True

    override #[protected]# open def typedScala2MacroBody(call: untpd.Tree)(using Context): Tree =
        promote(call)

    override #[protected]# open def migrate[T](migration: => T, disabled: => T = ()): T = disabled
