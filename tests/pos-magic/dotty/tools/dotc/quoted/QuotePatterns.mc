# package dotty.tools.dotc
# package quoted
from dotty.tools.dotc.ast import TreeTypeMap
from dotty.tools.dotc.ast.Trees import *
from dotty.tools.dotc.ast import tpd
from dotty.tools.dotc.ast import untpd
from dotty.tools.dotc.core import *
from dotty.tools.dotc.core.Annotations import *
from dotty.tools.dotc.core.Constants import *
from dotty.tools.dotc.core.Contexts import *
from dotty.tools.dotc.core.Decorators import *
from dotty.tools.dotc.core.Flags import *
from dotty.tools.dotc.core.NameKinds import PatMatGivenVarName
from dotty.tools.dotc.core.Names import *
from dotty.tools.dotc.core.StdNames import *
from dotty.tools.dotc.core.Symbols import *
from dotty.tools.dotc.core.TypeOps import *
from dotty.tools.dotc.core.Types import *
from dotty.tools.dotc.reporting import IllegalVariableInPatternAlternative
from scala.collection import mutable

object QuotePatterns:
    from tpd import *

    def checkPattern(quotePattern: QuotePattern)(using Context): Unit =
        """ Check for restricted patterns"""
        def validatePatternAndCollectTypeVars(): Set[Symbol] =
            new tpd.TreeAccumulator[Set[Symbol]]:
                override def apply(typevars: Set[Symbol], tree: tpd.Tree)(using Context): Set[Symbol] =
                    # Collect type variables
                    val typevars1 =
                        match tree:
                        case DefDef(_, paramss, _, _) as tree:
                            typevars `union` paramss.flatMap: params =>
                                match params:
                                case TypeDefs(tdefs): tdefs.map(_.symbol)
                                case _: List.empty
                            .toSet `union` typevars
                        case _: typevars

                    # Validate pattern
                    match tree:
                    case (tree: SplicePattern):
                        if not tree.body.typeOpt.derivesFrom(defn.QuotedExprClass):
                            report.error(i"Splice pattern must match an Expr[...]", tree.body.srcPos)
                        typevars1
                    case (tdef: TypeDef) if tdef.symbol.isClass:
                        val kind = if tdef.symbol.`is`(Module): "objects" else: "classes"
                        report.error(em"Implementation restriction: cannot match {kind}", tree.srcPos)
                        typevars1
                    case (tree: NamedDefTree):
                        if tree.name.`is`(NameKinds.WildcardParamName):
                            report.warning(
                                "Use of `_` for lambda in quoted pattern. Use explicit lambda instead or use `$_` to match any term.",
                                tree.srcPos
                            )
                        if tree.name.isTermName and not tree.nameSpan.isSynthetic and tree.name != nme.ANON_FUN and tree.name.startsWith("$"):
                            report.error("Names cannot start with $ quote pattern", tree.namePos)
                        foldOver(typevars1, tree)
                    case (_: Match):
                        report.error("Implementation restriction: cannot match `match` expressions", tree.srcPos)
                        typevars1
                    case (_: Try):
                        report.error("Implementation restriction: cannot match `try` expressions", tree.srcPos)
                        typevars1
                    case (_: Return):
                        report.error("Implementation restriction: cannot match `return` statements", tree.srcPos)
                        typevars1
                    case _: foldOver(typevars1, tree)
            .apply(Set.empty, quotePattern.body)

        val boundTypeVars = validatePatternAndCollectTypeVars()
        #[
         * This part checks well-formedness of arguments to hoas patterns.
         * (1) Type arguments of a hoas patterns must be introduced in the quote pattern.ctxShow
         *     Examples
         *       well-formed: '{ [A] => (x : A) => $a[A](x) } // A is introduced in the quote pattern
         *       ill-formed:  '{ (x : Int) => $a[Int](x) }    // Int is defined outside of the quote pattern
         * (2) If value arguments of a hoas pattern has a type with type variables that are introduced in
         *     the quote pattern, those type variables should be in type arguments to the hoas patternHole
         *     Examples
         *       well-formed: '{ [A] => (x : A) => $a[A](x) } // a : [A] => (x:A) => A
         *       ill-formed:  '{ [A] => (x : A) => $a(x) }    // a : (x:A) => A ...but A is undefined; hence ill-formed
        ]#
        new tpd.TreeTraverser:
            override def traverse(tree: tpd.Tree)(using Context): Unit =
                match tree:
                case (tree: SplicePattern):
                    def uncapturedTypeVars(arg: tpd.Tree, capturedTypeVars: List[tpd.Tree]): Set[Type] =
                        #[ Sometimes arg is untyped when a splice pattern is ill-formed.
                         * Return early in such case.
                         * Refer to QuoteAndSplices::typedSplicePattern
                        ]#
                        if not arg.hasType: return Set.empty
                        val capturedTypeVarsSet = capturedTypeVars.map(_.symbol).toSet
                        new TypeAccumulator[Set[Type]]:
                            def apply(x: Set[Type], tp: Type): Set[Type] =
                                if boundTypeVars.contains(tp.typeSymbol) and not capturedTypeVarsSet.contains(tp.typeSymbol):
                                    foldOver(x + tp, tp)
                                else: foldOver(x, tp)
                        .apply(Set.empty, arg.tpe)

                    for typearg in tree.typeargs:  # case (1)
                        if not boundTypeVars.contains(typearg.symbol):
                            report.error(
                                "Type arguments of a hoas pattern needs to be defined inside the quoted pattern",
                                typearg.srcPos
                            )
                    for arg in tree.args:  # case (2)
                        if not uncapturedTypeVars(arg, tree.typeargs).isEmpty:
                            report.error(
                                "Type variables that this argument depends on are not captured in this hoas pattern",
                                arg.srcPos
                            )
                case _: traverseChildren(tree)
        .traverse(quotePattern.body)

    def encode(quotePattern: QuotePattern)(using Context): UnApply =
        """ Encode the quote pattern into an `unapply` that the pattern matcher can handle.

            A quote pattern
            ```
            '{
              // type variables (QuotePattern.bindings Bind list)
              type t1 >: l1 <: b1
              ...
              type tn >: ln <: bn
              // pattern (QuotePattern.body)
              ... $x1: T1 ... ${ F(x2) }: T2 ... $f(a1: A1, ..., an: An): T3 ...
            } // (using quotes) (QuotePattern.quotes)
            ```

            is transformed into the pattern

            ```
            quotes
              .asInstanceOf[QuoteMatching] // scala.quoted.runtime.QuoteMatching
              .ExprMatch // or TypeMatch
              .unapply[
                KCons[t1 >: l1 <: b1, ...KCons[tn >: ln <: bn, KNil]...], // scala.quoted.runtime.{KCons, KNil}
                (Expr[T1], Expr[T2], Expr[(A1, ..., An) => T3], ...)
              ](
                '{
                  type t1' >: l1' <: b1'
                  ...
                  type tn' >: ln' <: bn'
                  // scala.quoted.runtime.Patterns.{patternHole, higherOrderHole}
                  ... $patternHole[T1] ... $patternHole[T2] ... $higherOrderHole[T3](a1, ..., an) ...
                 },
                 quotes
              )

             Here ti' is a `TypeDef` that represents `ti` in the (pickled) pattern body. The type bounds
             `>: l1' <: b1` of `ti'` are the same as the type bounds `>: l1 <: b1` replacing all references
             to `tj` with `tj'`.
            ```
        """
        val quoteClass = if (quotePattern.body.isTerm): defn.QuotedExprClass else: defn.QuotedTypeClass

        val matchModule =
            if quotePattern.body.isTerm: defn.QuoteMatching_ExprMatch else: defn.QuoteMatching_TypeMatch

        val unapplySym =
            if quotePattern.body.isTerm: defn.QuoteMatching_ExprMatch_unapply
            else: defn.QuoteMatching_TypeMatch_unapply

        val unapplyFun =
            quotePattern.quotes.asInstance(defn.QuoteMatchingClass.typeRef).select(matchModule).select:
                unapplySym

        val typeBindingsTuple = tpd.hkNestedPairsTypeTree(quotePattern.bindings)
        val (splicePatterns, shape0) = splitQuotePattern(quotePattern.body)

        val shape1 =
            if quotePattern.bindings.isEmpty: shape0
            else:
                val oldBindings = quotePattern.bindings.map(_.symbol)

                val newBindings =
                    quotePattern.bindings.map: binding =>
                        val sym = binding.symbol
                        val typeSym = newSymbol(ctx.owner, sym.name, EmptyFlags, sym.info, NoSymbol, binding.span)
                        typeSym.addAnnotation(defn.QuotedRuntimePatterns_patternTypeAnnot)
                        for fromAbove in sym.getAnnotation(defn.QuotedRuntimePatterns_fromAboveAnnot):
                            typeSym.addAnnotation(fromAbove)
                        typeSym.asType

                var newBindingsRefs := newBindings.map(_.typeRef)
                for newBinding in newBindings:
                    newBinding.info := newBinding.info.subst(oldBindings, newBindingsRefs)
                val patternTypes = newBindings.map(sym => TypeDef(sym).withSpan(sym.span))
                Block(patternTypes, shape0.subst(oldBindings, newBindings))

        val quotedShape =
            if (quotePattern.body.isTerm):
                tpd.Quote(shape1, Nil).select(nme.apply).appliedTo(quotePattern.quotes)
            else: ref(defn.QuotedTypeModule_of.termRef).appliedToTypeTree(shape1).appliedTo(quotePattern.quotes)

        val givenTypes =
            quotePattern.bindings.map: binding =>
                val name = binding.symbol.name.toTypeName
                val nameOfSyntheticGiven = PatMatGivenVarName.fresh(name.toTermName)
                val tpe = defn.QuotedTypeClass.typeRef.appliedTo(binding.symbol.typeRef)
                val givenTypeSym = newPatternBoundSymbol(nameOfSyntheticGiven, tpe, binding.span, flags = Given)
                Bind(givenTypeSym, untpd.Ident(nme.WILDCARD).withType(tpe)).withSpan(binding.span)

        val patterns = givenTypes ::: splicePatterns
        val patternTypes = patterns.map(_.tpe.widenTermRefExpr)

        val splicePat =
            if patterns.isEmpty: ref(defn.EmptyTupleModule.termRef)
            else if patterns.size <= Definitions.MaxTupleArity:
                val tupleNUnapply =
                    ref(defn.TupleType(patterns.size).nn.typeSymbol.companionModule).select(nme.unapply).appliedToTypes:
                        patternTypes

                UnApply(tupleNUnapply, Nil, patterns, defn.tupleType(patternTypes))
            else:
                val tupleXXLUnapplySeq = ref(defn.TupleXXL_unapplySeq)
                val unapply = UnApply(tupleXXLUnapplySeq, Nil, patterns, defn.tupleType(patternTypes))
                Typed(unapply, TypeTree(defn.TupleXXLClass.typeRef))

        val patType =
            val quotedTypes =
                quotePattern.bindings.map: givenType =>
                    defn.QuotedTypeClass.typeRef.appliedTo(givenType.symbol.typeRef)

            val quotedExprs = splicePatterns.map(_.tpe.widenTermRefExpr)
            defn.tupleType(quotedTypes ::: quotedExprs)

        UnApply(
            fun = unapplyFun.appliedToTypeTrees(typeBindingsTuple :: TypeTree(patType) :: Nil),
            implicits = quotedShape :: Nil,
            patterns = splicePat :: Nil,
            quotePattern.tpe
        )

    private def splitQuotePattern(body: Tree)(using Context): (List[Tree], Tree) =
        """ Split a typed quoted pattern into the contents of its splices and replace them with place holders.

            A quote pattern
            ```
            case '${
              val a: T = ???
              List[T](
                 $x,
                 ${Expr(y)},
                 $f(a))
              )
            } => ...
            ```
            will return
            ```
            (
              List(
                <x: Expr[T]>: Tree,
                <Expr(y): Expr[T]>: Tree,
                <f: Expr[T => T]>: Tree)
              <'{
                 val a: T = ???
                 List[T](
                   scala.quoted.runtime.Patterns.patternHole[T],
                   scala.quoted.runtime.Patterns.patternHole[T],
                   scala.quoted.runtime.Patterns.higherOrderHole[T](a)
                 )
              }>: Tree,
            )
            ```
        """
        val patBuf = new mutable.ListBuffer[Tree]

        val shape =
            new tpd.TreeMap:
                override def transform(tree: Tree)(using Context) =
                    match tree:
                    case Typed(SplicePattern(pat, Nil, Nil) as splice, tpt) if not tpt.tpe.derivesFrom(defn.RepeatedParamClass):
                        transform(tpt)  # Collect type bindings
                        transform(splice)
                    case SplicePattern(pat, typeargs, args):
                        val patType = pat.tpe.widen
                        val patType1 = patType.translateFromRepeated(toArray = False)
                        val pat1 = if (patType `eq` patType1): pat else: pat.withType(patType1)
                        patBuf += pat1
                        if typeargs.isEmpty and args.isEmpty:
                            ref(defn.QuotedRuntimePatterns_patternHole.termRef).appliedToType(tree.tpe).withSpan(tree.span)
                        else if typeargs.isEmpty:
                            ref(defn.QuotedRuntimePatterns_higherOrderHole.termRef).appliedToType(tree.tpe).appliedTo(SeqLiteral(args, TypeTree(defn.AnyType))).withSpan:
                                tree.span
                        else:
                            ref(defn.QuotedRuntimePatterns_higherOrderHoleWithTypes.termRef).appliedToTypeTrees(List(TypeTree(tree.tpe), tpd.hkNestedPairsTypeTree(typeargs))).appliedTo(SeqLiteral(args, TypeTree(defn.AnyType))).withSpan:
                                tree.span
                    case _: super.transform(tree)
            .transform(body)

        (patBuf.toList, shape)

    def decode(tree: UnApply)(using Context): QuotePattern =
        """ Decodes an encoded pattern into a QuotePattern.

            See the documentation of `encode`, this does the opposite transformation.
        """
        val (fun, implicits, patternTuple) =
            match (tree: @unchecked):
            case UnApply(fun, implicits, patternTuple :: Nil): (fun, implicits, patternTuple)

        val patterns =
            match patternTuple:
            case (_: Ident): Nil  # EmptyTuple
            case UnApply(_, _, patterns): patterns  # TupleN
            case Typed(UnApply(_, _, patterns), _): patterns  # TupleXXL

        val shape =
            match (implicits: @unchecked):
            case Apply(Select(Quote(shape, _), _), _) :: Nil: shape
            case List(Apply(TypeApply(_, shape :: Nil), _)): shape

        match fun:
        # <quotes>.asInstanceOf[QuoteMatching].{ExprMatch,TypeMatch}.unapply[<typeBindings>, <resTypes>]
        case TypeApply(Select(Select(TypeApply(Select(quotes, _), _), _), _), typeBindings :: resTypes :: Nil):
            val bindings = unrollHkNestedPairsTypeTree(typeBindings)

            val addPattenSplice =
                new TreeMap:
                    private val patternIterator =
                        patterns.iterator.filter:
                            case (pat: Bind): not pat.symbol.name.`is`(PatMatGivenVarName)
                            case _: True

                    override def transform(tree: tpd.Tree)(using Context): tpd.Tree =
                        match tree:
                        case TypeApply(patternHole, _) if patternHole.symbol == defn.QuotedRuntimePatterns_patternHole:
                            cpy.SplicePattern(tree)(patternIterator.next(), Nil, Nil)
                        case Apply(patternHole, SeqLiteral(args, _) :: Nil) if patternHole.symbol == defn.QuotedRuntimePatterns_higherOrderHole:
                            cpy.SplicePattern(tree)(patternIterator.next(), Nil, args)
                        case Apply(TypeApply(patternHole, List(_, targsTpe)), SeqLiteral(args, _) :: Nil) if patternHole.symbol == defn.QuotedRuntimePatterns_higherOrderHoleWithTypes:
                            cpy.SplicePattern(tree)(patternIterator.next(), unrollHkNestedPairsTypeTree(targsTpe), args)
                        case _: super.transform(tree)

            val body =
                match addPattenSplice.transform(shape):
                case Block((tdef: TypeDef) :: rest, expr) as block if tdef.symbol.hasAnnotation(defn.QuotedRuntimePatterns_patternTypeAnnot):
                    val (tdefs, stats) =
                        rest.span:
                            case (tdef: TypeDef): tdef.symbol.hasAnnotation(defn.QuotedRuntimePatterns_patternTypeAnnot)
                            case _: False
                    val shapeBindingSyms = tdef.symbol :: tdefs.map(_.symbol)
                    for (binding, shapeBinding) in bindings.zip(shapeBindingSyms):
                        if shapeBinding.hasAnnotation(defn.QuotedRuntimePatterns_fromAboveAnnot):
                            binding.symbol.addAnnotation(defn.QuotedRuntimePatterns_fromAboveAnnot)
                    val body1 = if stats.isEmpty: expr else: cpy.Block(block)(stats, expr)
                    body1.subst(shapeBindingSyms, bindings.map(_.symbol))
                case body: body

            cpy.QuotePattern(tree)(bindings, body, quotes)

    private def unrollHkNestedPairsTypeTree(tree: Tree)(using Context): List[Tree] =
        match tree:
        case AppliedTypeTree(tupleN, bindings) if defn.isTupleClass(tupleN.symbol): bindings  # TupleN, 1 <= N <= 22
        case AppliedTypeTree(_, head :: tail :: Nil): head :: unrollHkNestedPairsTypeTree(tail)  # KCons or *:
        case _: Nil  # KNil or EmptyTuple
