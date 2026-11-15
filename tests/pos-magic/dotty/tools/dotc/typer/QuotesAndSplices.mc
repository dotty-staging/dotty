# package dotty.tools.dotc
# package typer
from dotty.tools.dotc.ast import *
from dotty.tools.dotc.config.Feature import *
from dotty.tools.dotc.config.SourceVersion import *
from dotty.tools.dotc.core import *
from dotty.tools.dotc.core.Annotations import *
from dotty.tools.dotc.core.Contexts import *
from dotty.tools.dotc.core.Decorators import *
from dotty.tools.dotc.core.Flags import *
from dotty.tools.dotc.core.NameKinds import PatMatGivenVarName
from dotty.tools.dotc.core.Names import *
from dotty.tools.dotc.core.StdNames import *
from dotty.tools.dotc.core.Symbols import *
from dotty.tools.dotc.core.Types import *
from dotty.tools.dotc.inlines import PrepareInlineable
from dotty.tools.dotc.quoted import QuotePatterns
from dotty.tools.dotc.staging.StagingLevel import *
from dotty.tools.dotc.typer.ErrorReporting import errorTree
from dotty.tools.dotc.typer.Implicits import *
from dotty.tools.dotc.typer.Inferencing import *
from dotty.tools.dotc.util import Property
from dotty.tools.dotc.util.Spans import *
from dotty.tools.dotc.util.Stats import record
from dotty.tools.dotc.reporting import IllegalVariableInPatternAlternative
from scala.collection import mutable
from scala.collection import SeqMap

trait QuotesAndSplices:
    """ Type quotes `'{ ... }` and splices `${ ... }`"""
    val self: Typer
    private val _self_ : {self} = self
    from tpd import *
    from QuotesAndSplices import *

    def typedQuote(tree: untpd.Quote, pt: Type)(using Context): Tree =
        """ Translate `'{ e }` into `scala.quoted.Expr.apply(e)` and `'[T]` into `scala.quoted.Type.apply[T]`
            while tracking the quotation level in the context.
        """
        record("typedQuote")
        match tree.body:
        case (_: untpd.Splice) if tree.isTerm and not ctx.mode.`is`(Mode.Pattern):
            report.warning(
                "Canceled splice directly inside a quote. '{ ${ XYZ } } is equivalent to XYZ.",
                tree.srcPos
            )
        case _: ()
        val quotes = inferImplicitArg(defn.QuotesClass.typeRef, tree.span)
        if quotes.tpe.isInstanceOf[SearchFailureType]:
            report.error(missingArgMsg(quotes, defn.QuotesClass.typeRef, ""), ctx.source.atSpan(tree.span))
        else if not quotes.tpe.isStable:
            report.error(em"Quotes require stable Quotes, but found non stable {quotes}", quotes.srcPos)
        if ctx.mode.`is`(Mode.Pattern): typedQuotePattern(tree, pt, quotes).withSpan(tree.span)
        else if tree.isTypeQuote:
            val msg =
                em"Quoted types `'[..]` can only be used in patterns.\n                    |\n                    |Hint: To get a scala.quoted.Type[T] use scala.quoted.Type.of[T] instead.\n                    |"

            report.error(msg, tree.srcPos)
            EmptyTree
        else:
            # TODO typecheck directly (without `exprQuote`)
            val exprQuoteTree = untpd.Apply(untpd.ref(defn.QuotedRuntime_exprQuote.termRef), tree.body)

            val quotedExpr =
                match typedApply(exprQuoteTree, pt)(using quoteContext):
                case Apply(TypeApply(fn, tpt :: Nil), quotedExpr :: Nil):
                    untpd.Quote(quotedExpr, Nil).withBodyType(tpt.tpe)

            makeInlineable(quotedExpr.select(nme.apply).appliedTo(quotes).withSpan(tree.span))

    private def makeInlineable(tree: Tree)(using Context): Tree =
        inContext(ctx.withOwner(ctx.owner.skipLocalOwners))(PrepareInlineable.makeInlineable(tree))

    def typedSplice(tree: untpd.Splice, pt: Type)(using Context): Tree =
        """ Translate `${ t: Expr[T] }` into expression `t.splice` while tracking the quotation level in the context"""
        record("typedSplice")
        checkSpliceOutsideQuote(tree)
        assert(not ctx.mode.isQuotedPattern)
        match tree.expr:
        case untpd.Quote(innerExpr, Nil) if innerExpr.isTerm:
            report.warning(
                "Canceled quote directly inside a splice. ${ '{ XYZ } } is equivalent to XYZ.",
                tree.srcPos
            )
            return typed(innerExpr, pt)
        case _: ()
        if (level == 0):
            # Mark the first inline method from the context as a macro
            def markAsMacro(c: Context): Unit =
                if (c.owner `eq` c.outer.owner): markAsMacro(c.outer)
                else if (c.owner.isInlineMethod): c.owner.setFlag(Macro)
                else if (not c.outer.owner.`is`(Package)): markAsMacro(c.outer)
                else: assert(ctx.reporter.hasErrors)
            # Did not find inline def to mark as macro

            markAsMacro(ctx)
        # TODO typecheck directly (without `exprSplice`)
        val internalSplice = untpd.Apply(untpd.ref(defn.QuotedRuntime_exprSplice.termRef), tree.expr)
        match typedApply(internalSplice, pt)(using spliceContext).withSpan(tree.span):
        case Apply(TypeApply(_, tpt :: Nil), spliced :: Nil) as tree if tree.symbol == defn.QuotedRuntime_exprSplice:
            cpy.Splice(tree)(spliced)
        case tree: tree

    def typedQuotePattern(tree: untpd.QuotePattern, pt: Type)(using Context): Tree =
        raise new UnsupportedOperationException("cannot type check a Hole node")

    def typedSplicePattern(tree: untpd.SplicePattern, pt: Type)(using Context): Tree =
        record("typedSplicePattern")
        if isFullyDefined(pt, ForceDegree.flipBottom):
            val typedArgs =
                withMode(Mode.InQuotePatternHoasArgs):
                    tree.args.map:
                        case (arg: untpd.Ident): typedExpr(arg)
                        case arg:
                            report.error("Open pattern expected an identifier", arg.srcPos)
                            EmptyTree

            val typedTypeargs =
                tree.typeargs.map:
                    case (typearg: untpd.Ident):
                        val typedTypearg = typedType(typearg)
                        val bounds = ctx.gadt.fullBounds(typedTypearg.symbol)
                        if bounds != None and bounds != TypeBounds.empty:
                            report.error(
                                "Implementation restriction: Type arguments to Open pattern are expected to have no bounds",
                                typearg.srcPos
                            )
                        typedTypearg
                    case arg:
                        report.error("Open pattern expected an identifier", arg.srcPos)
                        EmptyTree

            for arg in typedArgs:
                if arg.symbol.isMutableVarOrAccessor:
                    #[ TODO support these patterns. Possibly using scala.quoted.util.Var ]# report.error("References to `var`s cannot be used in higher-order pattern", arg.srcPos)
            val argTypes = typedArgs.map(_.tpe.widenTermRefExpr)

            val patType =
                match (tree.typeargs.isEmpty, tree.args.isEmpty):
                case (True, True): pt
                case (True, False): defn.FunctionNOf(argTypes, pt)
                case (False, _): PolyFunctionOf(typedTypeargs.tpes, argTypes, pt)

            val pat =
                typedPattern(tree.body, defn.QuotedExprClass.typeRef.appliedTo(patType))(using quotePatternSpliceContext)

            val baseType = pat.tpe.baseType(defn.QuotedExprClass)
            val argType = if baseType.exists: baseType.argTypesHi.head else: defn.NothingType
            untpd.cpy.SplicePattern(tree)(pat, typedTypeargs, typedArgs).withType(pt)
        else:
            errorTree(
                tree,
                em"Type must be fully defined.\nConsider annotating the splice using a type ascription:\n  ({tree}: XYZ).",
                tree.body.srcPos
            )

    def typedHole(tree: untpd.Hole, pt: Type)(using Context): Tree =
        raise new UnsupportedOperationException("cannot type check a Hole node")

    def typedAppliedSplice(tree: untpd.Apply, pt: Type)(using Context): Tree =
        """ Types a splice applied to some arguments `$f(arg1, ..., argn)` in a quote pattern.

            The tree is desugared into `$f.apply(arg1, ..., argn)` where the expression `$f`
            is expected to type as a function type `(T1, ..., Tn) => R`.
            `Ti` is the type of the argument `argi` and R if the type of the prototype.
            The prototype must be fully defined to be able to infer the type of `R`.
        """
        assert(ctx.mode.isQuotedPattern)
        val untpd.Apply(splice: untpd.SplicePattern, args) = (tree: @unchecked)
        def isInBraces: Boolean = splice.span.end != splice.body.span.end
        if isInBraces:  # ${x}(...) match an application
            val typedArgs = args.map(arg => typedExpr(arg))
            val argTypes = typedArgs.map(_.tpe.widenTermRefExpr)
            val splice1 = typedSplicePattern(splice, defn.FunctionNOf(argTypes, pt))
            untpd.cpy.Apply(tree)(splice1.select(nme.apply), typedArgs).withType(pt)
        else:
            # $x(...) higher-order quasipattern
            if args.isEmpty: report.error("Missing arguments for open pattern", tree.srcPos)
            typedSplicePattern(untpd.cpy.SplicePattern(tree)(splice.body, Nil, args), pt)

    def typedAppliedSpliceWithTypes(tree: untpd.Apply, pt: Type)(using Context): Tree =
        """ Types a splice applied to some type arguments and arguments
             `$f[targs1, ..., targsn](arg1, ..., argn)` in a quote pattern.

           Refer to: typedAppliedSplice
        """
        assert(ctx.mode.isQuotedPattern)
        val untpd.Apply(untpd.TypeApply(splice: untpd.SplicePattern, typeargs) as typeApplyTree, args) =
            (tree: @unchecked)
        def isInBraces: Boolean = splice.span.end != splice.body.span.end
        if isInBraces:  # ${x}[...](...) match an application
            val typedTypeargs = typeargs.map(arg => typedType(arg))
            val typedArgs = args.map(arg => typedExpr(arg))
            val argTypes = typedArgs.map(_.tpe.widenTermRefExpr)

            val splice1 =
                typedSplicePattern(splice, ProtoTypes.PolyProto(typedArgs, defn.FunctionOf(argTypes, pt)))

            val typedTypeApply = untpd.cpy.TypeApply(typeApplyTree)(splice1.select(nme.apply), typedTypeargs)
            untpd.cpy.Apply(tree)(typedTypeApply, typedArgs).withType(pt)
        else:
            # $x[...](...) higher-order quasipattern
            # Empty args is allowed
            if typeargs.isEmpty: report.error("Missing type arguments for open pattern", tree.srcPos)
            typedSplicePattern(untpd.cpy.SplicePattern(tree)(splice.body, typeargs, args), pt)

    def typedTypeAppliedSplice(tree: untpd.TypeApply, pt: Type)(using Context): Tree =
        typedAppliedSpliceWithTypes(untpd.Apply(tree, Nil), pt)

    def typedQuotedTypeVar(tree: untpd.Ident, pt: Type)(using Context): Tree =
        """ Type check a type binding reference in a quoted pattern.

            If no binding exists with that name, this becomes the definition of a new type binding.
        """
        val typeSymInfo =
            match pt:
            case (pt: TypeBounds): pt
            case _: TypeBounds.empty

        def warnOnInferredBounds(typeSym: Symbol) =
            if not (typeSymInfo =:= TypeBounds.empty) and not (typeSym.info <:< typeSymInfo):
                val (openQuote, closeQuote) =
                    if ctx.mode.`is`(Mode.QuotedExprPattern): ("'{", "}") else: ("'[", "]")
                report.warning(
                    em"Ignored bound{typeSymInfo}\n\nConsider defining bounds explicitly:\n  {openQuote} {typeSym}{typeSym.info & typeSymInfo}; ... {closeQuote}",
                    tree.srcPos
                )

        match getQuotedPatternTypeVariable(tree.name.asTypeName):
        case Some(typeSym):
            warnOnInferredBounds(typeSym)
            ref(typeSym)
        case `None`:
            if ctx.mode.`is`(Mode.InPatternAlternative):
                report.error(IllegalVariableInPatternAlternative(tree.name), tree.srcPos)

            val typeSym =
                inContext(quotePatternOuterContext(ctx)):
                    newSymbol(ctx.owner, tree.name.toTypeName, Synthetic | Case, typeSymInfo, NoSymbol, tree.span)

            addQuotedPatternTypeVariable(typeSym)
            Bind(typeSym, untpd.Ident(nme.WILDCARD).withType(typeSymInfo)).withSpan(tree.span)

    private def checkSpliceOutsideQuote(tree: untpd.Tree)(using Context): Unit =
        if (level == 0 and not ctx.owner.ownersIterator.exists(_.isInlineMethod)):
            report.error("Splice ${...} outside quotes '{...} or inline method", tree.srcPos)
        else if (level < 0):
            report.error(
                em"Splice ${{...}} at level {level}.\n            |\n            |Inline method may contain a splice at level 0 but the contents of this splice cannot have a splice.\n            |",
                tree.srcPos
            )

    private def typedQuotePattern(tree: untpd.Quote, pt: Type, quotes: Tree)(using Context): Tree =
        """ Type a quote pattern `case '{ <pattern> } =>` given the a current prototype. Typing the pattern
            will create a QuotePattern tree.

            Code directly inside the quote is typed as an expression using Mode.QuotedPattern. Splices
            within the quotes become patterns again and typed accordingly.
        """
        val quoted = tree.body
        if quoted.isTerm and not pt.derivesFrom(defn.QuotedExprClass):
            report.error("Quote pattern can only match scrutinees of type scala.quoted.Expr", tree.srcPos)
        else if quoted.isType and not pt.derivesFrom(defn.QuotedTypeClass):
            report.error("Quote pattern can only match scrutinees of type scala.quoted.Type", tree.srcPos)
        val exprPt = pt.baseType(if quoted.isType: defn.QuotedTypeClass else: defn.QuotedExprClass)

        val quotedPt =
            match exprPt.argInfos.headOption:
            case Some(argPt: ValueType): argPt  # excludes TypeBounds
            case _: defn.AnyType

        val (untpdTypeVariables, quoted0) =
            desugar.quotedPatternTypeVariables:
                desugar.quotedPattern(quoted, untpd.TypedSplice(TypeTree(quotedPt)))

        val checkedUntpdTypeVariables =
            untpdTypeVariables.filter: tdef =>
                match tdef.rhs:
                case (_: TypeBoundsTree): True  # ok
                case LambdaTypeTree(_, body: TypeBoundsTree): True  # ok
                case (_: untpd.ContextBounds):
                    report.error("Quote type variable definition cannot have context bounds", tdef.srcPos)
                    False  # we filter this out to avoid crashes
                case _:
                    report.error("Quote type variable definition cannot be an alias", tdef.srcPos)
                    True

        if ctx.mode.`is`(Mode.InPatternAlternative):
            for tpVar in untpdTypeVariables:
                report.error(IllegalVariableInPatternAlternative(tpVar.name), tpVar.srcPos)
        val (typeTypeVariables, patternBlockCtx) =
            val quoteCtx = quotePatternContext(quoted.isType)
            if checkedUntpdTypeVariables.isEmpty: (Nil, quoteCtx)
            else: typedBlockStats(checkedUntpdTypeVariables)(using quoteCtx)

        val patternCtx =
            patternBlockCtx.addMode(if quoted.isType: Mode.QuotedTypePattern else: Mode.QuotedExprPattern)

        val allTypeBindings = List.newBuilder[Bind]
        for tpVar in typeTypeVariables:
            val sym = tpVar.symbol
            allTypeBindings += Bind(sym, untpd.Ident(nme.WILDCARD).withType(sym.info)).withSpan(tpVar.span)

        val body1 =
            inContext(patternCtx):
                for typeVariable in typeTypeVariables: addQuotedPatternTypeVariable(typeVariable.symbol)
                if quoted.isType: typedType(quoted0, WildcardType) else: typedExpr(quoted0, WildcardType)

        val extractTypeBindings =
            new TreeMapWithVariance:
                override def transform(tree: Tree)(using Context) =
                    match tree:
                    case (pat: Bind) if pat.isType:
                        if inContravariantPosition:
                            pat.symbol.addAnnotation:
                                Annotation(New(ref(defn.QuotedRuntimePatterns_fromAboveAnnot.typeRef)).withSpan(pat.span))
                        allTypeBindings += pat
                        TypeTree(pat.symbol.typeRef).withSpan(pat.span)
                    case (_: SplicePattern): tree
                    case _: super.transform(tree)

        val body2 = extractTypeBindings.transform(body1)
        val quoteClass = if quoted.isTerm: defn.QuotedExprClass else: defn.QuotedTypeClass
        val pt1 = quoteClass.typeRef.appliedTo(body2.tpe)
        val quotePattern = QuotePattern(allTypeBindings.result(), body2, quotes, pt1)
        QuotePatterns.checkPattern(quotePattern)
        quotePattern

object QuotesAndSplices:
    from tpd import *

    private val TypeVariableKey = new Property.Key[collection.mutable.Map[TypeName, Symbol]]
    """ Key for mapping from quoted pattern type variable names into their symbol"""

    def getQuotedPatternTypeVariable(name: TypeName)(using Context): Option[Symbol] =
        ctx.property(TypeVariableKey).get.get(name)
    """ Get the symbol for the quoted pattern type variable if it exists"""

    def addQuotedPatternTypeVariable(sym: Symbol)(using Context): Unit =
        ctx.property(TypeVariableKey).get.update(sym.name.asTypeName, sym)
    """ Get the symbol for the quoted pattern type variable if it exists"""

    def quotePatternContext(isTypePattern: Boolean)(using Context): Context =
        """ Context used to type the contents of a quote pattern"""
        quoteContext.fresh.setNewScope.retractMode(Mode.Pattern).setProperty(
            TypeVariableKey,
            collection.mutable.Map.empty
        )

    def quotePatternSpliceContext(using Context): Context =
        """ Context used to type the contents of a quote pattern splice"""
        spliceContext.retractMode(Mode.QuotedPatternBits).addMode(Mode.Pattern).withOwner:
            quotePatternOuterContext(ctx).owner

    def quotePatternOuterContext(ctx: Context): Context =
        if ctx.mode.isQuotedPattern: quotePatternOuterContext(ctx.outer) else: ctx
    """ First outer context that is outside of a quoted pattern."""

    private[QuotesAndSplices] class TreeMapWithVariance extends TreeMap:
        private var variance: Int := 1
        def inContravariantPosition: Boolean = variance == -1

        inline private def atVariance[T](v: Int)(op: => T): T =
            val saved = variance
            variance := v
            val res = op
            variance := saved
            res

        override def transform(tree: Tree)(using Context) =
            match tree:
            # TODO: handle TypeBoundsTree, LambdaTypeTree as well as method parameters in DefTrees?
            case AppliedTypeTree(tpt, args) as tree:
                val args1: List[Tree] =
                    args.zipWithConserve(tpt.tpe.typeParams.map(_.paramVarianceSign)): (arg, v) =>
                        match arg.tpe:
                        case (_: TypeBounds): transform(arg)
                        case _: atVariance(v * variance)(transform(arg))

                cpy.AppliedTypeTree(tree)(transform(tpt), args1)
            case _: super.transform(tree)
    end TreeMapWithVariance

    object PolyFunctionOf:
        def apply(typeargs: List[Type], args: List[Type], resultType: Type)(using Context): Type =
            """ Return a polymorphic function type `[$typeargs] => ($args) => ($resultType)`
                where typeargs occur in `args` and `resultType`.
            """
            val typeargs1 = PolyType.syntheticParamNames(typeargs.length)
            val bounds = typeargs `map` (_ => TypeBounds.empty)

            val resultTypeExp =
                (pt: PolyType) =>
                    val fromSymbols = typeargs `map` (_.typeSymbol)
                    val args1 = args `map` (_.subst(fromSymbols, pt.paramRefs))
                    val resultType1 = resultType.subst(fromSymbols, pt.paramRefs)
                    defn.FunctionNOf(args1, resultType1)

            defn.PolyFunctionOf(PolyType(typeargs1)(_ => bounds, resultTypeExp))
