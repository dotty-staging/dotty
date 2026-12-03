# package dotty.tools
# package dotc
# package transform
from .core import *
from .Contexts import *
from .Symbols import *
from .Types import *
from .Constants import *
from .StdNames import *
from .Decorators import *
from .ast import untpd
from .Erasure.Boxing import *
from .TypeErasure import *
from .core.Flags import *
from .util.Spans import *
from .reporting import *
from .reporting.messages import MatchCaseUnreachable, TypeTestAlwaysDiverges, UncheckedTypePattern
from .config.Printers import transforms as debug
from .patmat.Space import Typ
from .dotty.tools.dotc.util import SrcPos

object TypeTestsCasts:
    """ This transform normalizes type tests and type casts,
        also replacing type tests with singleton argument type with reference equality check
        Any remaining type tests
         - use the object methods `$isInstanceOf` and `$asInstanceOf`
         - have a reference type as receiver
         - can be translated directly to machine instructions

       Unfortunately this phase ended up being not Y-checkable unless types are erased. A cast to an ConstantType(3) or x.type
       cannot be rewritten before erasure. That's why TypeTestsCasts is called from Erasure.
    """
    from .ast.tpd import *
    from .typer.Inferencing import maximizeType
    from .typer.ProtoTypes import constrained

    def whyUncheckable(X: Type, P: Type, span: Span, trustTypeApplication: Boolean)(using Context): String =
        " Tests whether `(x: X).isInstanceOf[P]` is uncheckable at runtime, returning the reason,\n or the empty string if it is checkable.\n\n First do the following substitution:\n (a) replace `T @unchecked` and pattern binder types (e.g., `_$1`) in P with WildcardType\n\n Then check:\n\n 1. if `X <:< P`, \"\"\n 2. if `P` is a singleton type, \"\"\n 3. if `P` refers to an abstract type member or type parameter, \"it refers to an abstract type member or type parameter\"\n 4. if `P = Array[T]`, checkable(E, T) where `E` is the element type of `X`, defaults to `Any`.\n 5. if `P` is `pre.F[Ts]` and `pre.F` refers to a class which is not `Array`:\n    (a) replace `Ts` with fresh type variables `Xs`\n    (b) constrain `Xs` with `pre.F[Xs] <:< X`\n    (c) maximize `pre.F[Xs]`\n    (d) if !`pre.F[Xs] <:< P`, \"its type arguments can't be determined from \\$X\"\n 6. if `P = T1 | T2` or `P = T1 & T2`, checkable(X, T1) && checkable(X, T2).\n 7. if `P` is a refinement type, \"it's a refinement type\"\n 8. if `P` is a local class which is not statically reachable from the scope where `X` is defined, \"it's a local class\"\n 9. if `X` is `T1 | T2`, checkable(T1, P) && checkable(T2, P).\n 10. otherwise, \"\""
        atPhase(Phases.refchecksPhase.next):
            extension (inline s1: String) inline def &&(inline s2: String): String = if s1 == "": s2 else: s1
            extension (inline b: Boolean) inline def |||(inline s: String): String = if b: "" else: s
            # Run just before ElimOpaque transform (which follows RefChecks)
            def isAbstract(P: Type) = not P.dealias.typeSymbol.isClass

            def replaceP(tp: Type)(using Context) =
                new TypeMap:
                    def apply(tp: Type) =
                        match tp:
                        case (tref: TypeRef) if tref.typeSymbol.isPatternBound: WildcardType
                        case AnnotatedType(_, annot) if annot.symbol == defn.UncheckedAnnot: WildcardType
                        case _: mapOver(tp)
                .apply(tp)

            def typeArgsDeterminable(X: Type, P: AppliedType)(using Context) =
                """ Returns true if the type arguments of `P` can be determined from `X`"""
                inContext(ctx.fresh.setExploreTyperState().setFreshGADTBounds):
                    val AppliedType(tycon, _) = P

                    def underlyingLambda(tp: Type): TypeLambda =
                        match tp.ensureLambdaSub:
                        case (tp: TypeLambda): tp
                        case (tp: TypeProxy): underlyingLambda(tp.superType)

                    typeLambda = underlyingLambda(tycon)
                    tvars = constrained(typeLambda)
                    P1 = tycon.appliedTo(tvars)
                    debug.println("before " + ctx.typerState.constraint.show)
                    debug.println("P : " + P.show)
                    debug.println("P1 : " + P1.show)
                    debug.println("X : " + X.show)
                    # It does not matter whether P1 is a subtype of X or not.
                    # It just tries to infer type arguments of P1 from X if the value x
                    # conforms to the type skeleton pre.F[_]. Then it goes on to check
                    # if P1 <: P, which means the type arguments in P are trivial,
                    # thus no runtime checks are needed for them.
                    withMode(Mode.GadtConstraintInference):
                        # Why not widen type arguments here? Given the following program
                        #
                        #    trait Tree[-T] class Ident[-T] extends Tree[T]
                        #
                        #    def foo1(tree: Tree[Int]) = tree.isInstanceOf[Ident[Int]]
                        #
                        # In checking whether the test tree.isInstanceOf[Ident[Int]]
                        # is realizable, we want to constrain Ident[X] <: Tree[Int],
                        # such that we can infer X = Int and Ident[X] <:< Ident[Int].
                        #
                        # If we perform widening, we will get X = Nothing, and we don't have
                        # Ident[X] <:< Ident[Int] any more.
                        forceInvariantRefinement = not tycon.classSymbol.`is`(Trait)
                        TypeComparer.constrainPatternType(P1, X, forceInvariantRefinement = forceInvariantRefinement)
                        debug.println:
                            TypeComparer.explained:
                                _.constrainPatternType(P1, X, forceInvariantRefinement = forceInvariantRefinement)
                    # Maximization of the type means we try to cover all possible values
                    # which conform to the skeleton pre.F[_] and X. Then we have to make
                    # sure all of them are actually of the type P, which implies that the
                    # type arguments in P are trivial (no runtime check needed).
                    maximizeType(P1, span)
                    debug.println("after " + ctx.typerState.constraint.show)
                    res = P1 <:< P
                    debug.println(TypeComparer.explained(_.isSubType(P1, P)))
                    debug.println("P1 : " + P1.show)
                    debug.println("P1 <:< P = " + res)
                    res

            def recur(X: Type, P: Type): String =
                trace(s"recur({X.show}, {P.show})"):
                    (X <:< P) ||| P.dealias.matchWith:
                        case (_: SingletonType): ""
                        case MatchType.Normalizing(tp): recur(X, tp)
                        case (_: TypeProxy) if isAbstract(P): "it refers to an abstract type member or type parameter"
                        case defn.ArrayOf(tpT):
                            match X:
                            case defn.ArrayOf(tpE): recur(tpE, tpT)
                            case _: recur(defn.AnyType, tpT)
                        case AppliedType(tycon, targs) as tpe if not trustTypeApplication:
                            match X.widenDealias:
                            case OrType(tp1, tp2):
                                # This case is required to retrofit type inference,
                                # which cut constraints in the following two cases:
                                #   - T1 <:< T2 | T3
                                #   - T1 & T2 <:< T3
                                # See TypeComparer#either
                                recur(tp1, P) and recur(tp2, P)
                            case FlexibleType(hi): recur(hi, P)
                            case x:
                                # always false test warnings are emitted elsewhere
                                # provablyDisjoint wants fully applied types as input; because we're in the middle of erasure, we sometimes get raw types here
                                xApplied =
                                    tparams = x.typeParams
                                    if tparams.isEmpty: x else: x.appliedTo(tparams.map(_ => WildcardType))

                                (TypeComparer.provablyDisjoint(xApplied, tpe.derivedAppliedType(tycon, targs.map(_ => WildcardType))) or typeArgsDeterminable(X, tpe)) ||| i"its type arguments can't be determined from {X}"
                        case AndType(tp1, tp2): recur(X, tp1) and recur(X, tp2)
                        case OrType(tp1, tp2): recur(X, tp1) and recur(X, tp2)
                        case AnnotatedType(t, _): recur(X, t)
                        case (tp2: RefinedType):
                            recur(X, tp2.parent)
                            and (TypeComparer.hasMatchingMember(tp2.refinedName, X, tp2) ||| i"it's a refinement type")
                        case (tp2: RecType): recur(X, tp2.parent)
                        case _ if P.classSymbol.isLocal and effectiveClassSymbols(X).exists(P.classSymbol.isInaccessibleChildOf): #[ 8 ]# "it's a local class"
                        case _: ""

            res = recur(X.widen, replaceP(P))
            debug.println(i"checking  {X} isInstanceOf {P} = {res}")
            res

    def interceptTypeApply(tree: TypeApply)(using Context): Tree =
        trace(s"transforming {tree.show}", show = True):
            def interceptWith(expr: Tree): Tree =
                """ Intercept `expr.xyz[XYZ]`"""
                if (expr.isEmpty): tree
                else:
                    sym = tree.symbol
                    def isPrimitive(tp: Type) = tp.classSymbol.isPrimitiveValueClass

                    def derivedTree(expr1: Tree, sym: Symbol, tp: Type) =
                        cpy.TypeApply(tree)(expr1.select(sym).withSpan(expr.span), List(TypeTree(tp)))

                    def inMatch = tree.fun.symbol == defn.Any_typeTest or #[ new scheme ]# expr.symbol.`is`(Case)  # old scheme

                    def transformIsInstanceOf(expr: Tree, testType: Type, unboxedTestType: Type, flagUnrelated: Boolean): Tree =
                        def testCls = effectiveClass(testType.widen)
                        def unboxedTestCls = effectiveClass(unboxedTestType.widen)

                        def unreachable(why: => String)(using Context): {False} =
                            if flagUnrelated:
                                if inMatch: report.error(MatchCaseUnreachable(why), expr.srcPos)
                                else: report.warning(em"this will always yield false since {why}", expr.srcPos)
                            False

                        # if `test` is primitive but `found` is not, we might have a case like
                        # found = java.lang.Integer, test = Int, which could be true
                        # (not sure why that is so, but scalac behaves the same way)

                        # foundCls can be `Boolean`, while testCls is `Integer`
                        # it can happen in `(3: Boolean | Int).isInstanceOf[Int]`

                        # we don't have the logic to handle derived value classes
                        def isCheckable(foundCls: Symbol) =
                            """ Are `foundCls` and `testCls` classes that allow checks
                                whether a test would be always false?
                            """
                            foundCls.isClass and testCls.isClass and not (testCls.isPrimitiveValueClass and not foundCls.isPrimitiveValueClass) and not (not testCls.isPrimitiveValueClass and foundCls.isPrimitiveValueClass) and not testCls.isDerivedValueClass
                            and not ctx.platform.typeMightBeSubtypeAtRuntime(foundCls, testCls)

                        def checkSensical(foundClasses: List[Symbol])(using Context): Boolean =
                            """ Check whether a runtime test that a value of `foundCls` can be a `testCls`
                                can be true in some cases. Issues a warning or an error otherwise.
                            """
                            def exprType = i"type {expr.tpe.widen.stripped}"

                            def check(foundCls: Symbol): Boolean =
                                if foundCls.isDerivedValueClass:
                                    checkSensical(effectiveClassSymbols(ValueClasses.valueClassUnbox(foundCls.asClass).info.resultType))
                                else if (not isCheckable(foundCls)): True
                                else if (not foundCls.derivesFrom(testCls)):
                                    unrelated =
                                        not testCls.derivesFrom(foundCls) and not unboxedTestCls.derivesFrom(foundCls)
                                        and (testCls.`is`(Final) or not testCls.`is`(Trait) and not foundCls.`is`(Trait))

                                    if (foundCls.`is`(Final)): unreachable(i"{exprType} is not a subclass of {testCls}")
                                    else if (unrelated): unreachable(i"{exprType} and {testCls} are unrelated")
                                    else: True
                                else: True
                            end check

                            foundClasses.exists(check)
                        end checkSensical

                        tp = if expr.tpe.isPrimitiveValueType: defn.boxedType(expr.tpe) else: expr.tpe
                        if tp <:< testType and inMatch:
                            if expr.tpe.isNotNull: constant(expr, Literal(Constant(True))) else: expr.testNotNull
                        else:
                            if expr.tpe.isBottomType: report.warning(TypeTestAlwaysDiverges(expr.tpe, testType), tree.srcPos)
                            nestedCtx = ctx.fresh.setNewTyperState()
                            foundClsSyms = effectiveClassSymbols(expr.tpe.widen)
                            sensical = checkSensical(foundClsSyms)(using nestedCtx)
                            if (not sensical):
                                nestedCtx.typerState.commit()
                                constant(expr, Literal(Constant(False)))
                            else if (testCls.isPrimitiveValueClass):
                                match foundClsSyms:
                                case List(cls) if cls.isPrimitiveValueClass and not ctx.platform.typeMightBeSubtypeAtRuntime(testCls, cls):
                                    constant(expr, Literal(Constant(foundClsSyms.head == testCls)))
                                case _: transformIsInstanceOf(expr, defn.boxedType(testCls.typeRef), testCls.typeRef, flagUnrelated)
                            else: derivedTree(expr, defn.Any_isInstanceOf, testType)

                    def transformAsInstanceOf(testType: Type): Tree =
                        def testCls = effectiveClass(testType.widen)

                        def foundClsSymPrimitive =
                            foundClsSyms = effectiveClassSymbols(expr.tpe.widen)
                            foundClsSyms.size == 1 and foundClsSyms.head.isPrimitiveValueClass

                        if (erasure(expr.tpe) <:< testType): Typed(expr, tree.args.head)  # Replace cast by type ascription (which does not generate any bytecode)
                        else if (testCls `eq` defn.BoxedUnitClass):
                            # as a special case, casting to Unit always successfully returns Unit
                            Block(expr :: Nil, unitLiteral).withSpan(expr.span)
                        else if (foundClsSymPrimitive):
                            if (testCls.isPrimitiveValueClass): primitiveConversion(expr, testCls)
                            else: derivedTree(box(expr), defn.Any_asInstanceOf, testType)
                        else if (testCls.isPrimitiveValueClass): unbox(expr.ensureConforms(defn.ObjectType), testType)
                        else if (testType.widen.isErasedValueType or isDerivedValueClass(testCls)): expr
                        else if (testCls `eq` defn.NothingClass):
                            # adaptToType in Erasure will do the necessary type adaptation

                            # In the JVM `x.asInstanceOf[Nothing]` would throw a class cast exception except when `x eq null`.
                            # To avoid this loophole we execute `x` and then regardless of the result throw a `ClassCastException`
                            throwCCE =
                                Throw:
                                    New(
                                        defn.ClassCastExceptionClass.typeRef,
                                        defn.ClassCastExceptionClass_stringConstructor,
                                        Literal(Constant("Cannot cast to scala.Nothing")) :: Nil
                                    )

                            Block(expr :: Nil, throwCCE).withSpan(expr.span)
                        else: derivedTree(expr, defn.Any_asInstanceOf, testType)

                    def transformTypeTest(expr: Tree, testType: Type, flagUnrelated: Boolean): Tree =
                        """ Transform isInstanceOf

                              expr.isInstanceOf[A | B]          ~~>  expr.isInstanceOf[A] | expr.isInstanceOf[B]
                              expr.isInstanceOf[A & B]          ~~>  expr.isInstanceOf[A] & expr.isInstanceOf[B]
                              expr.isInstanceOf[Tuple]          ~~>  scala.runtime.Tuples.isInstanceOfTuple(expr)
                              expr.isInstanceOf[EmptyTuple]     ~~>  scala.runtime.Tuples.isInstanceOfEmptyTuple(expr)
                              expr.isInstanceOf[NonEmptyTuple]  ~~>  scala.runtime.Tuples.isInstanceOfNonEmptyTuple(expr)
                              expr.isInstanceOf[*:[_, _]]       ~~>  scala.runtime.Tuples.isInstanceOfNonEmptyTuple(expr)

                            The transform happens before erasure of `testType`, thus cannot be merged
                            with `transformIsInstanceOf`, which depends on erased type of `testType`.
                        """
                        match testType.dealias:
                        case (tref: TermRef) if tref.symbol == defn.EmptyTupleModule:
                            ref(defn.RuntimeTuples_isInstanceOfEmptyTuple).appliedTo(expr)
                        case (_: SingletonType): expr.isInstance(testType).withSpan(tree.span)
                        case OrType(tp1, tp2):
                            evalOnce(expr): e =>
                                transformTypeTest(e, tp1, flagUnrelated = False).`or`:
                                    transformTypeTest(e, tp2, flagUnrelated = False)
                        case AndType(tp1, tp2):
                            evalOnce(expr): e =>
                                transformTypeTest(e, tp1, flagUnrelated).`and`(transformTypeTest(e, tp2, flagUnrelated))
                        case defn.MultiArrayOf(elem, ndims) if isGenericArrayElement(elem, isScala2 = False):
                            def isArrayTest(arg: Tree) =
                                ref(defn.runtimeMethodRef(nme.isArray)).appliedTo(arg, Literal(Constant(ndims)))

                            if (ndims == 1): isArrayTest(expr)
                            else: evalOnce(expr)(e => derivedTree(e, defn.Any_isInstanceOf, e.tpe).`and`(isArrayTest(e)))
                        case (tref: TypeRef) if tref.symbol == defn.TupleClass:
                            ref(defn.RuntimeTuples_isInstanceOfTuple).appliedTo(expr)
                        case (tref: TypeRef) if tref.symbol == defn.NonEmptyTupleClass:
                            ref(defn.RuntimeTuples_isInstanceOfNonEmptyTuple).appliedTo(expr)
                        case AppliedType(tref: TypeRef, _) if tref.symbol == defn.PairClass:
                            ref(defn.RuntimeTuples_isInstanceOfNonEmptyTuple).appliedTo(expr)
                        case _:
                            testWidened = testType.widen
                            match defn.untestableClasses.find(testWidened.isRef(_)):
                            case Some(untestable):
                                report.error(em"{untestable} cannot be used in runtime type tests", tree.srcPos)
                                constant(expr, Literal(Constant(False)))
                            case _:
                                erasedTestType = erasure(testType)
                                transformIsInstanceOf(expr, erasedTestType, erasedTestType, flagUnrelated)

                    if (sym.isTypeTest):
                        argType = tree.args.head.tpe
                        isTrusted = tree.hasAttachment(PatternMatcher.TrustedTypeTestKey)
                        checkTypePattern(expr.tpe, argType, expr.srcPos, isTrusted)
                        transformTypeTest(expr, argType, flagUnrelated = enclosingInlineds.isEmpty)  # if test comes from inlined code, don't flag it even if it always false
                    else if (sym.isTypeCast): transformAsInstanceOf(erasure(tree.args.head.tpe))
                    else: tree

            expr =
                match tree.fun:
                case Select(expr, _): expr
                case (i: Ident):
                    expr = desugarIdentPrefix(i)
                    if (expr.isEmpty): expr else: expr.withSpan(i.span)
                case _: EmptyTree

            interceptWith(expr)

    def checkBind(tree: Bind)(using Context) =
        """ After PatternMatcher, only Bind nodes are present in simple try-catch trees
            See i19013
        """
        checkTypePattern(defn.ThrowableType, tree.body.tpe, tree.srcPos)

    private def checkTypePattern(exprTpe: Type, castTpe: Type, pos: SrcPos, trustTypeApplication: Boolean = False)(using Context) =
        isUnchecked = exprTpe.widenTermRefExpr.hasAnnotation(defn.UncheckedAnnot)
        if not isUnchecked:
            whyNot = whyUncheckable(exprTpe, castTpe, pos.span, trustTypeApplication)
            if whyNot.nonEmpty: report.uncheckedWarning(UncheckedTypePattern(castTpe, whyNot), pos)

    private def effectiveClass(tp: Type)(using Context): Symbol =
        if tp.isRef(defn.PairClass): effectiveClass(erasure(tp))
        else if tp.isRef(defn.AnyValClass): defn.AnyClass
        else: tp.classSymbol

    private[transform] def effectiveClassSymbols(tp: Type)(using Context): List[Symbol] =
        def go(tp: Type, acc: List[Type])(using Context): List[Type] =
            match tp.dealias:
            case OrType(tp1, tp2): go(tp2, go(tp1, acc))
            case AndType(tp1, tp2): ([AndType(t1, t2) for t1 in go(tp1, Nil) for t2 in go(tp2, Nil)]) ::: acc
            case _: tp :: acc

        go(tp, Nil).map(effectiveClass)
