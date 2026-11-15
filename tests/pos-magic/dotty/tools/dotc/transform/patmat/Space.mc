# package dotty.tools
# package dotc
# package transform
# package patmat
from core import *
from Constants import *
from Contexts import *
from Decorators import *
from Flags import *
from NullOpsDecorator import *
from Symbols import *
from Types import *
from Names import *
from NameOps import *
from StdNames import *
from ast import *
from tpd import *
from config.Printers import exhaustivity
from printing import Printer, *
from Texts import *
from reporting import *
from typer import *
from Applications import *
from Inferencing import *
from ProtoTypes import *
from util import *
from scala.annotation.internal import sharable
from scala.annotation import tailrec
from scala.collection import mutable
from SpaceEngine import *

#[ Space logic for checking exhaustivity and unreachability of pattern matching
 *
 *  Space can be thought of as a set of possible values. A type or a pattern
 *  both refer to spaces. The space of a type is the values that inhabit the
 *  type. The space of a pattern is the values that can be covered by the
 *  pattern.
 *
 *  Space is recursively defined as follows:
 *
 *      1. `Empty` is a space
 *      2. For a type T, `Typ(T)` is a space
 *      3. A union of spaces `S1 | S2 | ...` is a space
 *      4. `Prod(S1, S2, ..., Sn)` is a product space.
 *
 *  For the problem of exhaustivity check, its formulation in terms of space is as follows:
 *
 *      Is the space Typ(T) a subspace of the union of space covered by all the patterns?
 *
 *  The problem of unreachable patterns can be formulated as follows:
 *
 *      Is the space covered by a pattern a subspace of the space covered by previous patterns?
 *
 *  Assumption:
 *    (1) One case class cannot be inherited directly or indirectly by another
 *        case class.
 *    (2) Inheritance of a case class cannot be well handled by the algorithm.
 *
]#

private val IsSubspaceCacheKey = new Property.Key[mutable.Map[(Space, Space), Boolean]]
""" A key to be used in a context property that caches the results of isSubspace checks"""

private val ExpandingCaseClassesKey = new Property.Key[mutable.Set[Symbol]]
""" A key to track which case classes are currently being expanded in simplify, to prevent infinite recursion"""

sealed trait Space extends Showable:
    """ space definition"""
    def isSubspace(b: Space)(using Context): Boolean =
        val a = self
        val a2 = a.simplify
        val b2 = b.simplify
        if (a `ne` a2) or (b `ne` b2): a2.isSubspace(b2)
        else if a == Empty: True
        else if b == Empty: False
        else: ctx.property(IsSubspaceCacheKey).get.getOrElseUpdate((a, b), computeIsSubspace(a, b))

    @sharable private var mySimplified: Space | Null := None

    def simplify(using Context): Space =
        val simplified = mySimplified
        if simplified == None:
            val simplified = SpaceEngine.computeSimplify(self)
            mySimplified := simplified
            simplified
        else: simplified

    def toText(p: Printer): Text =
        inContext(p.printerContext):
            match self:
            case Empty: s"Empty"
            case (sp: Typ): s"Typ({display(sp)})"
            case (sp: Prod): s"Prod({display(sp)})"
            case (sp: Or): s"Or({display(sp)})"
end Space

case object Empty extends Space
""" Empty space"""

case class Typ(tp: Type, decomposed: Boolean = True) extends Space:
    """ Space representing the set of all values of a type

       @param tp: the type this space represents
       @param decomposed: does the space result from decomposition? Used for pretty print
    """
    private var myDecompose: List[Typ] | Null := None
    def canDecompose(using Context): Boolean = decompose != ListOfTypNoType

    def decompose(using Context): List[Typ] =
        val decompose = myDecompose
        if decompose == None:
            val decompose =
                match tp:
                case Parts(parts): parts.map(Typ(_, decomposed = True))
                case _: ListOfTypNoType

            myDecompose := decompose
            decompose
        else: decompose
end Typ

case class Prod(tp: Type, unappTp: TermRef, params: List[Space]) extends Space
""" Space representing an extractor pattern"""

case class Or(spaces: Seq[Space]) extends Space
""" Union of spaces"""

object SpaceEngine:
    def simplify(space: Space)(using Context): Space = space.simplify
    def isSubspace(a: Space, b: Space)(using Context): Boolean = a.isSubspace(b)
    def canDecompose(typ: Typ)(using Context): Boolean = typ.canDecompose
    def decompose(typ: Typ)(using Context): List[Typ] = typ.decompose
    def nullSpace(using Context): Space = Typ(ConstantType(Constant(None)), decomposed = False)

    def computeSimplify(space: Space)(using Context): Space =
        """ Simplify space such that a space equal to `Empty` becomes `Empty`"""
        trace(i"simplify({space})"):
            match space:
            case Prod(tp, fun, spaces):
                val sps = spaces.mapconserve(simplify)
                if sps.contains(Empty): Empty
                else if decompose(tp).isEmpty: Empty
                else if sps `eq` spaces: space
                else: Prod(tp, fun, sps)
            case Or(spaces):
                val spaces2 = spaces.map(simplify).filter(_ != Empty)
                if spaces2.isEmpty: Empty
                else if spaces2.lengthIs == 1: spaces2.head
                else if spaces2.corresponds(spaces)(_ `eq` _): space
                else: Or(spaces2)
            case (typ: Typ):
                if decompose(typ).isEmpty: Empty
                else:
                    val cls = typ.tp.classSymbol
                    match ctx.property(ExpandingCaseClassesKey):
                    case Some(expanding) if cls.`is`(CaseClass) and not cls.isOneOf(AbstractOrTrait) and not expanding.contains(cls):
                        expanding += cls
                        try:
                            match expandCaseClass(typ.tp):
                            case None: space
                            case prod: if prod.simplify == Empty: Empty else: space
                        finally: expanding -= cls
                    case _: space
            case _: space

    private def expandCaseClass(tp: Type)(using Context): Prod | Null =
        """ Try to expand a case class type into a Prod space with its field types.
            Returns null if the expansion is not possible (no companion, custom unapply, etc).
        """
        val cls = tp.classSymbol
        val companion = cls.companionModule
        if not companion.exists: return None
        val companionRef = companion.termRef
        val unapplyDenot = companionRef.member(nme.unapply)
        if not unapplyDenot.exists or unapplyDenot.hasAltWith(not _.symbol.`is`(Synthetic)) or companionRef.member(nme.unapplySeq).exists:
            return None
        val fun = TermRef(companionRef, nme.unapply, unapplyDenot)
        val arity = productArity(tp)
        if arity <= 0: return None
        val sig = signature(fun, tp, arity)
        Prod(tp, fun, sig.map(Typ(_, False)))

    def dedup(spaces: Seq[Space])(using Context): Seq[Space] =
        """ Remove a space if it's a subspace of remaining spaces

            Note: `dedup` will return the same result if the sequence >= 10
        """
        if (spaces.lengthCompare(1) <= 0 or spaces.lengthCompare(10) >= 0): spaces
        else:
            val res =
                spaces.map(sp => (sp, spaces.filter(_ `ne` sp))).find:
                    case (sp, sps): isSubspace(sp, Or(LazyList(*sps)))

            if (res.isEmpty): spaces else: res.get._2

    def flatten(space: Space)(using Context): Seq[Space] =
        """ Flatten space to get rid of `Or` for pretty print"""
        match space:
        case Prod(tp, fun, spaces):
            val ss = LazyList(*spaces).map(flatten)
            ss.foldLeft(LazyList(Nil: List[Space]))((acc, flat) => [sps :+ s for sps in acc for s in flat]).map: sps =>
                Prod(tp, fun, sps)
        case Or(spaces): LazyList(*spaces).flatMap(flatten)
        case _: List(space)

    def computeIsSubspace(a: Space, b: Space)(using Context): Boolean =
        """ Is `a` a subspace of `b`? Equivalent to `simplify(simplify(a) - simplify(b)) == Empty`, but faster"""
        trace(i"isSubspace({a}, {b})"):
            #[* Is decomposition allowed on the right-hand side of a pattern? ]#
            #[* We only allow decomposition on the right-hand side of a pattern if the type is not a type parameter, a type parameter reference, or a deferred type reference ]#

            inline def rhsDecompositionAllowed(tp: Type): Boolean =
                """ This is because decomposition on the right-hand side of a pattern can lead to false positive warnings"""
                match tp.dealias:
                case (_: TypeParamRef): False
                case (tr: TypeRef) if tr.symbol.`is`(TypeParam) or (tr.symbol.`is`(Deferred) and not tr.symbol.isClass):
                    False
                case _: True

            val a2 = simplify(a)
            val b2 = simplify(b)
            if (a `ne` a2) or (b `ne` b2): isSubspace(a2, b2)
            else:
                match (a, b):
                case (Empty, _): True
                case (_, Empty): False
                case (Or(ss), _): ss.forall(isSubspace(_, b))
                case (Typ(tp1, _) as a, Or(ss)):
                    #[ optimization: don't go to subtraction too early ]# ss.exists(isSubspace(a, _)) or canDecompose(a) and isSubspace(Or(decompose(a)), b)
                case (_, Or(_)): simplify(minus(a, b)) == Empty
                case (Typ(tp1, _) as a, Typ(tp2, _) as b):
                    isSubType(tp1, tp2) or canDecompose(a) and isSubspace(Or(decompose(a)), b)
                    or (canDecompose(b) and rhsDecompositionAllowed(tp2)) and isSubspace(a, Or(decompose(b)))
                case (Prod(tp1, _, _), Typ(tp2, _)): isSubType(tp1, tp2)
                case (Typ(tp1, _) as a, Prod(tp2, fun, ss)):
                    isSubType(tp1, tp2) and covers(fun, tp1, ss.length) and isSubspace(Prod(tp2, fun, signature(fun, tp1, ss.length).map(Typ(_, False))), b)
                    or canDecompose(a) and isSubspace(Or(decompose(a)), b)
                case (Prod(_, fun1, ss1), Prod(_, fun2, ss2)):
                    isSameUnapply(fun1, fun2) and ss1.lazyZip(ss2).forall(isSubspace)

    def intersect(a: Space, b: Space)(using Context): Space =
        """ Intersection of two spaces"""
        trace(i"intersect({a} & {b})"):
            match (a, b):
            case (Empty, _) | (_, Empty): Empty
            case (_, Or(ss)): Or(ss.map(intersect(a, _)).filter(_ `ne` Empty))
            case (Or(ss), _): Or(ss.map(intersect(_, b)).filter(_ `ne` Empty))
            case (Typ(tp1, _) as a, Typ(tp2, _) as b):
                if isSubType(tp1, tp2): a
                else if isSubType(tp2, tp1): b
                else: intersectUnrelatedAtomicTypes(tp1, tp2)(a)
            case (Typ(tp1, _) as a, Prod(tp2, fun, ss) as b):  # problematic corner case: inheriting a case class
                if isSubType(tp2, tp1): b
                else if isSubType(tp1, tp2): a
                else: intersectUnrelatedAtomicTypes(tp1, tp2)(b)
            case (Prod(tp1, fun, ss) as a, Typ(tp2, _) as b):  # problematic corner case: inheriting a case class
                if isSubType(tp1, tp2): a
                else if isSubType(tp2, tp1): a
                else: intersectUnrelatedAtomicTypes(tp1, tp2)(a)
            case (Prod(tp1, fun1, ss1) as a, Prod(tp2, fun2, ss2)):
                if not isSameUnapply(fun1, fun2): intersectUnrelatedAtomicTypes(tp1, tp2)(a)
                else if ss1.lazyZip(ss2).exists((a, b) => simplify(intersect(a, b)) == Empty): Empty
                else: Prod(tp1, fun1, ss1.lazyZip(ss2).map(intersect))

    def minus(a: Space, b: Space)(using Context): Space =
        """ The space of a not covered by b"""
        trace(i"minus({a} - {b})"):
            match (a, b):
            case (Empty, _): Empty
            case (_, Empty): a
            case (Or(ss), _): Or(ss.map(minus(_, b)))
            case (_, Or(ss)): ss.foldLeft(a)(minus)
            case (Typ(tp1, _) as a, Typ(tp2, _) as b):
                if isSubType(tp1, tp2): Empty
                else if canDecompose(a): minus(Or(decompose(a)), b)
                else if canDecompose(b): minus(a, Or(decompose(b)))
                else: a
            case (Typ(tp1, _) as a, Prod(tp2, fun, ss)):
                # rationale: every instance of `tp1` is covered by `tp2(_)`
                val applicable = isSubType(tp1.stripNamedTuple, tp2) or tp1.classSymbol == tp2.classSymbol
                if applicable and covers(fun, tp1, ss.length):
                    minus(Prod(tp1, fun, signature(fun, tp1, ss.length).map(Typ(_, False))), b)
                else if canDecompose(a): minus(Or(decompose(a)), b)
                else: a
            case (Prod(tp1, fun, ss), Typ(tp2, _) as b):
                # uncovered corner case: tp2 :< tp1, may happen when inheriting case class
                if isSubType(tp1, tp2): Empty
                else if simplify(a) == Empty: Empty
                else if canDecompose(b): minus(a, Or(decompose(b)))
                else: a
            case (Prod(tp1, fun1, ss1), Prod(tp2, fun2, ss2)) if not isSameUnapply(fun1, fun2): a
            case (Prod(tp1, fun1, ss1), Prod(tp2, fun2, ss2)) if fun1.symbol.name == nme.unapply and ss1.length != ss2.length:
                a
            case (Prod(tp1, fun1, ss1) as a, Prod(tp2, fun2, ss2)):
                val range = ss1.indices.toList
                val cache = Array.fill[Space | Null](ss2.length)(None)

                def sub(i: Int) =
                    if cache(i) == None: cache(i) := minus(ss1(i), ss2(i))
                    cache(i).nn

                if range.exists(i => isSubspace(ss1(i), sub(i))): a
                else if cache.forall(sub => isSubspace(sub.nn, Empty)): Empty
                else:
                    # `(_, _, _) - (Some, None, _)` becomes `(None, _, _) | (_, Some, _) | (_, _, Empty)`
                    val spaces =
                        LazyList(*range).flatMap(i => flatten(sub(i)).map(s => Prod(tp1, fun1, ss1.updated(i, s))))

                    Or(spaces)

    private def javaRecordUnapplyParam(unapp: TermRef)(using Context): Option[Type] =
        """ If `unapp` is the synthetic extractor of a Java record, the record type, otherwise None"""
        if unapp.symbol.`is`(Synthetic):
            unapp.widen.firstParamTypes.headOption.filter(_.classSymbol.isJavaRecord)
        else: `None`

    def isIrrefutable(unapp: TermRef, argLen: Int)(using Context): Boolean =
        """ Is the unapply or unapplySeq irrefutable?
            @param  unapp   The unapply function reference
        """
        val unappResult = unapp.widen.finalResultType
        unappResult.isRef(defn.SomeClass) or unappResult <:< ConstantType(Constant(True)) or (unapp.symbol.`is`(Synthetic) and unapp.symbol.owner.linkedClass.`is`(Case)) or unapplySeqTypeElemTp(unappResult).exists or isProductMatch(unappResult.stripNamedTuple, argLen) or javaRecordUnapplyParam(unapp).isDefined or extractorMemberType(unappResult, nme.isEmpty, NoSourcePosition) <:< ConstantType(Constant(False)) or unappResult.derivesFrom(defn.NonEmptyTupleClass)  # only for unapply  # scala2 compatibility  # only for unapplySeq  # a Java record's extractor always matches
        or unapp.symbol == defn.TupleXXL_unapplySeq
        # Fixes TupleXXL.unapplySeq which returns Some but declares Option

    def isIrrefutable(unapp: Tree, argLen: Int)(using Context): Boolean =
        """ Is the unapply or unapplySeq irrefutable?
            @param  unapp   The unapply function tree
        """
        match funPart(unapp).tpe:
        case (funRef: TermRef): isIrrefutable(funRef, argLen)
        case (_: ErrorType): False

    def isIrrefutableQuotePattern(pat: QuotePattern, pt: Type)(using Context): Boolean =
        """ Is this an `'{..}` or `'[..]` irrefutable quoted patterns?
            @param  body The body of the quoted pattern
            @param  pt The scrutinee body type
        """
        if pat.body.isType: pat.bindings.isEmpty and pt =:= pat.tpe
        else:
            match pat.body:
            case (_: SplicePattern) | Typed(_: SplicePattern, _): pat.bindings.isEmpty and pt <:< pat.tpe
            case _: False

    def intersectUnrelatedAtomicTypes(tp1: Type, tp2: Type)(sp: Typ | Prod)(using Context): Space =
        """ Return a space containing the values of both types.

           The types should be atomic (non-decomposable) and unrelated (neither
           should be a subtype of the other).
        """
        trace(i"intersectUnrelatedAtomicTypes({tp1}, {tp2})({sp.className})"):
            # Precondition: !isSubType(tp1, tp2) && !isSubType(tp2, tp1).
            def intersection =
                match sp:
                case (sp: Prod): sp.copy(AndType(tp1, tp2))
                case (sp: Typ): sp.copy(AndType(tp1, tp2))

            if not ctx.mode.`is`(Mode.SafeNulls) and (tp1.isNullType or tp2.isNullType):
                # Since projections of types don't include null, intersection with null is empty.
                Empty
            else if tp1.classSymbol.isNumericValueClass and tp2.classSymbol.isNumericValueClass:
                # unrelated numeric value classes can equal each other, so let's not consider type space intersection empty
                intersection
            else if isPrimToBox(tp1, tp2) or isPrimToBox(tp2, tp1): intersection
            else if TypeComparer.provablyDisjoint(tp1, tp2): Empty
            else: intersection

    def project(pat: Tree)(using Context): Space =
        """ Return the space that represents the pattern `pat`"""
        trace(i"project({pat} {pat.className} {pat.tpe})"):
            match pat:
            case Literal(c):
                if (c.value.isInstanceOf[Symbol]): Typ(c.value.asInstanceOf[Symbol].termRef, decomposed = False)
                else: Typ(ConstantType(c), decomposed = False)
            case (pat: Ident) if isBackquoted(pat): Typ(pat.tpe, decomposed = False)
            case Ident(_) | Select(_, _):
                Typ(erase(pat.tpe.stripAnnots.widenSkolem, isValue = True), decomposed = False)
            case Alternative(trees): Or(trees.map(project(_)))
            case Bind(_, pat): project(pat)
            case SeqLiteral(pats, _): projectSeq(pats)
            case UnApply(fun, _, pats):
                val fun1 = funPart(fun)
                val funRef = fun1.tpe.asInstanceOf[TermRef]
                if (fun.symbol.name == nme.unapplySeq):
                    val (arity, elemTp, resultTp) = unapplySeqInfo(fun.tpe.widen.finalResultType, fun.srcPos)
                    if fun.symbol.owner == defn.SeqFactoryClass and toUnderlying(pat.tpe).dealias.derivesFrom(defn.ListClass):
                        # The exhaustivity and reachability logic already handles decomposing sum types (into its subclasses)
                        # and product types (into its components).  To get better counter-examples for patterns that are of type
                        # List (or a super-type of list, like LinearSeq) we project them into spaces that use `::` and Nil.
                        # Doing so with a pattern of `case Seq() =>` with a scrutinee of type `Vector()` doesn't work because the
                        # space is then discarded leading to a false positive reachability warning, see #13931.
                        projectSeq(pats)
                    else if (elemTp.exists):
                        Prod(erase(pat.tpe.stripAnnots, isValue = False), funRef, projectSeq(pats) :: Nil)
                    else:
                        Prod(
                            erase(pat.tpe.stripAnnots, isValue = False),
                            funRef,
                            pats.take(arity - 1).map(project) :+ projectSeq(pats.drop(arity - 1))
                        )
                else: Prod(erase(pat.tpe.stripAnnots, isValue = False), funRef, pats.map(project))
            case Typed(UnApply(_, _, _) as pat, _): project(pat)
            case Typed(_, tpt):
                Typ(erase(tpt.tpe.stripAnnots, isValue = True, isTyped = True), decomposed = False)
            case This(_): Typ(pat.tpe.stripAnnots, decomposed = False)
            case EmptyTree: #[ default rethrow clause of try/catch, check tests/patmat/try2.scala ]# Typ(WildcardType, decomposed = False)
            case Block(Nil, expr): project(expr)
            case _:
                # Pattern is an arbitrary expression; assume a skolem (i.e. an unknown value) of the pattern type
                Typ(pat.tpe.narrow(), decomposed = False)

    private def project(tp: Type)(using Context): Space =
        match tp:
        case OrType(tp1, tp2): Or(project(tp1) :: project(tp2) :: Nil)
        case tp: Typ(tp, decomposed = True)

    private def unapplySeqInfo(resTp: Type, pos: SrcPos)(using Context): (Int, Type, Type) =
        var resultTp := resTp
        var elemTp := unapplySeqTypeElemTp(resultTp)
        var arity := productArity(resultTp, pos)
        if (not elemTp.exists and arity <= 0):
            resultTp := resTp.select(nme.get).finalResultType
            elemTp := unapplySeqTypeElemTp(resultTp.widen)
            arity := productSelectorTypes(resultTp, pos).size
        (arity, elemTp, resultTp)

    private def erase(tp: Type, inArray: Boolean = False, isValue: Boolean = False, isTyped: Boolean = False)(using Context): Type =
        """ Erase pattern bound types with WildcardType

            For example, the type `C[T$1]` should match any `C[?]`, thus
            `v` should be `WildcardType` instead of `T$1`:

               sealed trait B
               case class C[T](v: T) extends B
               (b: B) match {
                  case C(v) =>      //    case C.unapply[T$1 @ T$1](v @ _):C[T$1]
               }

            However, we cannot use WildcardType for Array[?], due to that
            `Array[WildcardType] <: Array[Array[WildcardType]]`, which may
            cause false unreachable warnings. See tests/patmat/t2425.scala

            We cannot use type erasure here, as it would lose the constraints
            involving GADTs. For example, in the following code, type
            erasure would lose the constraint that `x` and `y` must be
            the same type, resulting in false inexhaustive warnings:

               sealed trait Expr[T]
               case class IntExpr(x: Int) extends Expr[Int]
               case class BooleanExpr(b: Boolean) extends Expr[Boolean]

               def foo[T](x: Expr[T], y: Expr[T]) = (x, y) match {
                 case (IntExpr(_), IntExpr(_)) =>
                 case (BooleanExpr(_), BooleanExpr(_)) =>
               }

            @param inArray whether `tp` is a type argument to `Array`
            @param isValue whether `tp` is the type which match against values
            @param isTyped whether `tp` is the type from a `Typed` tree

            If `isValue` is true, then pattern-bound symbols are erased to its upper bound.
            This is needed to avoid spurious unreachable warnings. See tests/patmat/i6197.scala.
        """
        val inArr = if inArray: " inArray" else: ""
        val isVal = if isValue: " isValue" else: ""
        val isTyp = if isTyped: " isTyped" else: ""
        trace(i"erase({tp} {tp.className}{inArr}{isVal}{isTyp})"):
            match tp:
            case AppliedType(tycon, args) as tp if tycon.typeSymbol.isPatternBound: WildcardType
            case AppliedType(tycon, args) as tp:
                val inArray = tycon.isRef(defn.ArrayClass) or tp.translucentSuperType.isRef(defn.ArrayClass)

                val args2 =
                    if isTyped and not inArray: args.map(_ => WildcardType)
                    else: args.map(arg => erase(arg, inArray = inArray, isValue = False, isTyped = False))

                tp.derivedAppliedType(erase(tycon, inArray = inArray, isValue = False, isTyped = False), args2)
            case OrType(tp1, tp2) as tp:
                OrType(erase(tp1, inArray, isValue, isTyped), erase(tp2, inArray, isValue, isTyped), tp.isSoft)
            case AndType(tp1, tp2):
                AndType(erase(tp1, inArray, isValue, isTyped), erase(tp2, inArray, isValue, isTyped))
            case RefinedType(parent, name, info) as tp:
                tp.derivedRefinedType(
                    erase(parent, inArray, isValue, isTyped),
                    name,
                    erase(info, inArray, isValue, isTyped)
                )
            case (tref: TypeRef) if tref.symbol.isPatternBound:
                if inArray: erase(tref.underlying, inArray, isValue, isTyped)
                else if isValue: erase(tref.superType, inArray, isValue, isTyped)
                else: WildcardType
            case _: tp

    def projectSeq(pats: List[Tree])(using Context): Space =
        """ Space of the pattern: unapplySeq(a, b, c*)"""
        if (pats.isEmpty): return Typ(defn.NilType, False)
        val (items, zero) =
            if (isWildcardStarArg(pats.last)):
                (pats.init, Typ(defn.ListType.appliedTo(pats.last.tpe.elemType), False))
            else: (pats, Typ(defn.NilType, False))
        val unapplyTp = defn.ConsType.classSymbol.companionModule.termRef.select(nme.unapply)
        items.foldRight[Space](zero): (pat, acc) =>
            val consTp = defn.ConsType.appliedTo(pats.head.tpe.widen)
            Prod(consTp, unapplyTp, project(pat) :: acc :: Nil)

    def isPrimToBox(tp: Type, pt: Type)(using Context): Boolean =
        tp.isPrimitiveValueType and (defn.boxedType(tp).classSymbol `eq` pt.classSymbol)

    def isSubType(tp1: Type, tp2: Type)(using Context): Boolean =  # See isTupleXXLExtract, fixes TupleXXL parameter type
        """ Is `tp1` a subtype of `tp2`?"""
        trace(i"{tp1} <:< {tp2}"):
            if tp1 == ConstantType(Constant(None)) and not ctx.mode.`is`(Mode.SafeNulls):
                tp2 == ConstantType(Constant(None))
            else if tp1.isTupleXXLExtract(tp2): True
            else: tp1 <:< tp2

    def isSameUnapply(tp1: TermRef, tp2: TermRef)(using Context): Boolean =
        """ True if we can assume that the two unapply methods are the same.
            That is, given the same parameter, they return the same result.

            We assume that unapply methods are pure, but the same method may
            be called with different prefixes, thus behaving differently.
        """
        trace(i"isSameUnapply({tp1}, {tp2})"):
            def isStable(tp: TermRef) = not tp.symbol.`is`(ExtensionMethod) and tp.prefix.isStable  # The "prefix" of an extension method may be, but the receiver isn't, so exclude
            # The synthetic extractor of a Java record lives in a fresh anonymous class for
            # each pattern, so its prefix is neither stable nor equal across patterns. Treat
            # two such extractors as the same when they unapply the same record type.
            match (javaRecordUnapplyParam(tp1), javaRecordUnapplyParam(tp2)):
            case (Some(rec1), Some(rec2)): rec1 =:= rec2
            case _:
                # always assume two TypeTest[S, T].unapply are the same if they are equal in types
                (isStable(tp1) and isStable(tp2) or tp1.symbol == defn.TypeTest_unapply) and tp1 =:= tp2

    def signature(unapp: TermRef, scrutineeTp: Type, argLen: Int)(using Context): List[Type] =
        """ Return term parameter types of the extractor `unapp`.
            Parameter types of the case class type `tp`. Adapted from `unapplyPlan` in patternMatcher
        """
        trace(i"signature({unapp}, {scrutineeTp}, {argLen})"):
            val unappSym = unapp.symbol

            val mt: MethodType =
                match unapp.widen:
                case (mt: MethodType): mt
                case (pt: PolyType):
                    match scrutineeTp:
                    case AppliedType(tycon, targs) if unappSym.`is`(Synthetic) and (pt.resultType.asInstanceOf[MethodType].paramInfos.head.typeConstructor =:= tycon):
                        # Special case synthetic unapply/unapplySeq's
                        # Provided the shapes of the types match:
                        # the scrutinee type being unapplied and
                        # the unapply parameter type
                        pt.instantiate(targs).asInstanceOf[MethodType]
                    case _:
                        val locked = ctx.typerState.ownedVars
                        val tvars = constrained(pt)
                        val mt = pt.instantiate(tvars).asInstanceOf[MethodType]
                        val unapplyArgType = mt.paramInfos.head
                        scrutineeTp <:< unapplyArgType
                        # force type inference to infer a narrower type: could be singleton
                        # see tests/patmat/i4227.scala
                        unapplyArgType <:< scrutineeTp
                        maximizeType(unapplyArgType, Spans.NoSpan)
                        if not (ctx.typerState.ownedVars -- locked).isEmpty:
                            # constraining can create type vars out of wildcard types
                            # (in legalBound, by using a LevelAvoidMap)
                            # maximise will only do one pass at maximising the type vars in the target type
                            # which means we can maximise to types that include other type vars
                            # this fails TreeChecker's "non-empty constraint at end of $fusedPhase" check
                            # e.g. run-macros/string-context-implicits
                            # I can't prove that a second call won't also create type vars,
                            # but I'd rather have an unassigned new-new type var, than an infinite loop.
                            # After all, there's nothing strictly "wrong" with unassigned type vars,
                            # it just fails TreeChecker's linting.
                            maximizeType(unapplyArgType, Spans.NoSpan)
                        # `gc()` here keeps the constraint from growing by one binder per pattern, each
                        # of which makes every later lookup linear in their number - so a file full of
                        # such patterns goes quadratic (i27301).
                        ctx.typerState.gc()
                        mt

            # Case unapply:
            # 1. return types of constructor fields if the extractor is synthesized for Scala2 case classes & length match
            # 2. return Nil if unapply returns Boolean  (boolean pattern)
            # 3. return product selector types if unapply returns a product type (product pattern)
            # 4. return product selectors of `T` where `def get: T` is a member of the return type of unapply & length match (named-based pattern)
            # 5. otherwise, return `T` where `def get: T` is a member of the return type of unapply
            #
            # Case unapplySeq:
            # 1. return the type `List[T]` where `T` is the element type of the unapplySeq return type `Seq[T]`

            val resTp =
                var resTp0 := mt.resultType
                if mt.isResultDependent:
                    resTp0 := ctx.typeAssigner.safeSubstParam(resTp0, mt.paramRefs.head, scrutineeTp)
                wildApprox(resTp0.finalResultType.stripNamedTuple)

            val sig =
                if (resTp.isRef(defn.BooleanClass)): List()
                else:
                    val isUnapplySeq = unappSym.name == nme.unapplySeq
                    if (isUnapplySeq):
                        val (arity, elemTp, resultTp) = unapplySeqInfo(resTp, unappSym.srcPos)
                        if (elemTp.exists): defn.ListType.appliedTo(elemTp) :: Nil
                        else:
                            val sels = productSeqSelectors(resultTp, arity, unappSym.srcPos)
                            sels.init :+ defn.ListType.appliedTo(sels.last)
                    else:
                        val arity = productArity(resTp, unappSym.srcPos)
                        if (arity > 0): productSelectorTypes(resTp, unappSym.srcPos)
                        else:
                            val getTp = extractorMemberType(resTp, nme.get, unappSym.srcPos).stripNamedTuple
                            if (argLen == 1): getTp :: Nil else: productSelectorTypes(getTp, unappSym.srcPos)

            sig.map:
                case (tp: WildcardType): tp.bounds.hi
                case tp: tp

    def covers(unapp: TermRef, scrutineeTp: Type, argLen: Int)(using Context): Boolean =
        """ Whether the extractor covers the given type"""
        trace(i"covers({unapp}, {scrutineeTp}, {argLen})"):
            SpaceEngine.isIrrefutable(unapp, argLen) or unapp.symbol == defn.TypeTest_unapply and:
                val AppliedType(_, _ :: tp :: Nil) = (unapp.prefix.widen.dealias: @unchecked)
                scrutineeTp <:< tp
            or unapp.symbol == defn.ClassTagClass_unapply and:
                val AppliedType(_, tp :: Nil) = (unapp.prefix.widen.dealias: @unchecked)
                scrutineeTp <:< tp

    def decompose(tp: Type)(using Context): List[Type] =
        """ Decompose a type into subspaces -- assume the type can be decomposed"""
        trace(i"decompose({tp})"):
            def rec(tp: Type, mixins: List[Type]): List[Type] =
                match tp.dealias:
                case AndType(tp1, tp2):
                    var tpB := tp2
                    var parts := rec(tp1, tp2 :: mixins)
                    if parts == ListOfNoType:
                        tpB := tp1
                        parts := rec(tp2, tp1 :: mixins)
                    if parts == ListOfNoType: ListOfNoType
                    else:
                        parts.collect:
                            case tp if tp <:< tpB: tp
                            case tp if tpB <:< tp: tpB
                            case tp if not TypeComparer.provablyDisjoint(tp, tpB): AndType(tp, tpB)
                case OrType(tp1, tp2): List(tp1, tp2)
                case tp if tp.isRef(defn.BooleanClass):
                    List(ConstantType(Constant(True)), ConstantType(Constant(False)))
                case tp if tp.isRef(defn.UnitClass): ConstantType(Constant(())) :: Nil
                case NamedType(Parts(parts), _) as tp:
                    if parts.exists(_ `eq` tp): ListOfNoType else: parts.map(tp.derivedSelect)
                case (_: SingletonType): ListOfNoType
                case tp if tp.classSymbol.isAllOf(JavaEnum): tp.classSymbol.children.map(_.termRef)
                # the class of a java enum value is the enum class, so this must follow SingletonType to not loop infinitely

                case Childless(AppliedType(Parts(parts), targs) as tp):
                    # It might not obvious that it's OK to apply the type arguments of a parent type to child types.
                    # But this is guarded by `tp.classSymbol.children.isEmpty`,
                    # meaning we'll decompose to the same class, just not the same type.
                    # For instance, from i15029, `decompose((X | Y).Field[T]) = [X.Field[T], Y.Field[T]]`.
                    parts.map(tp.derivedAppliedType(_, targs))
                case tpOriginal if tpOriginal.isDecomposableToChildren:
                    # isDecomposableToChildren uses .classSymbol.is(Sealed)
                    # But that classSymbol could be from an AppliedType
                    # where the type constructor is a non-class type
                    # E.g. t11620 where `?1.AA[X]` returns as "sealed"
                    # but using that we're not going to infer A1[X] and A2[X]
                    # but end up with A1[<?>] and A2[<?>].
                    # So we widen (like AppliedType superType does) away
                    # non-class type constructors.
                    #
                    # Can't use `tpOriginal.baseType(cls)` because it causes
                    # i15893 to return exhaustivity warnings, because instead of:
                    #    <== refineUsingParent(N, class Succ, []) = Succ[<? <: NatT>]
                    #    <== isSub(Succ[<? <: NatT>] <:< Succ[Succ[<?>]]) = true
                    # we get
                    #    <== refineUsingParent(NatT, class Succ, []) = Succ[NatT]
                    #    <== isSub(Succ[NatT] <:< Succ[Succ[<?>]]) = false
                    def getAppliedClass(tp: Type): Type =
                        match tp:
                        case AppliedType(_: HKTypeLambda, _) as tp: tp
                        case AppliedType(tycon: TypeRef, _) as tp if tycon.symbol.isClass: tp
                        case AppliedType(tycon: TypeProxy, _) as tp:
                            getAppliedClass(tycon.superType.applyIfParameterized(tp.args))
                        case tp: tp

                    val tp = getAppliedClass(tpOriginal)

                    def getChildren(sym: Symbol): List[Symbol] =  # i3145: sealed trait Baz, val x = new Baz {}, Baz.children returns Baz...  # TupleN and TupleXXL classes are used for Tuple, but they aren't Tuple's children
                        sym.children.flatMap: child =>
                            if child `eq` sym: List(sym)
                            else if tp.classSymbol == defn.TupleClass or tp.classSymbol == defn.NonEmptyTupleClass: List(child)
                            else if child.`is`(Sealed) and child.isOneOf(AbstractOrTrait): getChildren(child)
                            else: List(child)

                    val children = trace(i"getChildren({tp})")(getChildren(tp.classSymbol))

                    val parts =
                        children.map: sym =>
                            val sym1 = if (sym.`is`(ModuleClass)): sym.sourceModule else: sym

                            val refined =
                                trace(i"refineUsingParent({tp}, {sym1}, {mixins})")(TypeOps.refineUsingParent(tp, sym1, mixins))

                            def containsUninhabitedField(tp: Type): Boolean =
                                not sym.`is`(JavaDefined) and not tp.typeSymbol.`is`(ModuleClass)
                                and tp.fields.exists(field => not field.symbol.flags.`is`(Lazy) and field.info.dealias.isBottomType)

                            def inhabited(tp: Type): Boolean =
                                match tp.dealias:
                                case AndType(tp1, tp2): not TypeComparer.provablyDisjoint(tp1, tp2)
                                case OrType(tp1, tp2): inhabited(tp1) or inhabited(tp2)
                                case (tp: RefinedType): inhabited(tp.parent)
                                case (tp: TypeRef): not containsUninhabitedField(tp) and inhabited(tp.prefix)
                                case (tp: AppliedType): not containsUninhabitedField(tp) and inhabited(tp.tycon)
                                case _: not containsUninhabitedField(tp)

                            if inhabited(refined): refined else: NoType
                        .filter(_.exists)

                    parts
                case (tref: TypeRef) if tref.isUpperBoundedAbstract: rec(tref.info.hiBound, mixins)
                case _: ListOfNoType
            end rec

            rec(tp, Nil)

    extension (tp: Type):
        def isDecomposableToChildren(using Context): Boolean =
            val cls = tp.classSymbol  # e.g. Foo[List[Int]] = class List
            tp.hasSimpleKind and cls.`is`(Sealed) and cls.isOneOf(AbstractOrTrait) and not cls.hasAnonymousChild and cls.children.nonEmpty  # can't decompose higher-kinded types  # ignore sealed non-abstract classes  # can't name anonymous classes as counter-examples  # can't decompose without children
            and cls != defn.PairClass
            # `*:` children are Tuple1..Tuple22, not TupleXXL

    extension (tref: TypeRef):
        def isUpperBoundedAbstract(using Context): Boolean =
            tref.symbol.isAbstractOrAliasType and not tref.info.hiBound.isNothingType

    val ListOfNoType = List(NoType)
    val ListOfTypNoType = ListOfNoType.map(Typ(_, decomposed = True))

    object Parts:
        def unapply(tp: Type)(using Context): PartsExtractor = PartsExtractor(decompose(tp))

    class PartsExtractor(val get: List[Type]) extends AnyVal:
        def isEmpty: Boolean = get == ListOfNoType

    object Childless:
        def unapply(tp: Type)(using Context): Result =
            Result(if tp.classSymbol.children.isEmpty: tp else: NoType)

        class Result(val get: Type) extends AnyVal:
            def isEmpty: Boolean = not get.exists

    private class LocalPrinter(_ctx: Context) extends RefinedPrinter(_ctx):
        """ Show friendly type name with current scope in mind

            E.g.    C.this.B     -->  B     if current owner is C
                    C.this.x.T   -->  x.T   if current owner is C
                    C            -->  C     if current owner is C !!!
        """
        val enclosingCls = ctx.owner.enclosingClass

        override def isOmittablePrefix(sym: Symbol) =
            super.isOmittablePrefix(sym) or sym == enclosingCls or sym == enclosingCls.sourceModule

    def satisfiable(sp: Space)(using Context): Boolean =
        """ Whether the counterexample is satisfiable. The space is flattened and non-empty."""
        def impossible: Nothing = raise new AssertionError("`satisfiable` only accepts flattened space.")

        def getLeaves(sp: Space): List[Type] =
            match sp:
            case Prod(_, _, ss): ss.flatMap(getLeaves)
            case (t: Typ): List(t.tp)
            case _: impossible

        def genConstraint(space: Space): List[(Type, Type)] =
            match space:
            case Prod(tp, unappTp, ss):
                val tps = signature(unappTp, tp, ss.length)
                ss.zip(tps).flatMap:
                    case (sp: Prod, tp): (sp.tp, tp) :: genConstraint(sp)
                    case (Typ(tp1, _), tp2): (tp1, tp2) :: Nil
                    case _: impossible
            case Typ(_, _): Nil
            case _: impossible

        def checkConstraint(constrs: List[(Type, Type)], leaves: List[Type])(using Context): Boolean =
            val tvarMap = collection.mutable.Map.empty[Symbol, TypeVar]

            val typeParamMap =
                new TypeMap():
                    override def apply(tp: Type): Type =
                        match tp:
                        case (tref: TypeRef) if tref.symbol.`is`(TypeParam):
                            tvarMap.getOrElseUpdate(tref.symbol, newTypeVar(tref.underlying.bounds))
                        case tp: mapOver(tp)

            constrs.forall:
                case (tp1, tp2): typeParamMap(tp1) <:< typeParamMap(tp2)
            and:
                val constraint = ctx.typerState.constraint

                val instantiateTVars =
                    new TypeMap:
                        override def apply(tp: Type): Type =
                            match tp:
                            case (tvar: TypeVar):
                                val inst = tvar.instanceOpt
                                if inst.exists: inst
                                else if constraint.entry(tvar.origin).exists:
                                    val bounds = TypeComparer.fullBounds(tvar.origin)
                                    if bounds.lo =:= bounds.hi: bounds.lo else: tvar
                                else: tvar
                            case tp: mapOver(tp)

                leaves.forall: leaf =>
                    val inst = instantiateTVars(typeParamMap(leaf))
                    inst.existsPart(_.isInstanceOf[TypeVar]) or simplify(Typ(inst, decomposed = False)) != Empty

        checkConstraint(genConstraint(sp), getLeaves(sp))(using ctx.fresh.setNewTyperState())

    def display(s: Space)(using Context): String =
        """ Display spaces.  Used for printing uncovered spaces in the in-exhaustive error message."""
        inContext(ctx.fresh.setPrinterFn(LocalPrinter(_))):
            def params(tp: Type): List[Type] = tp.classSymbol.primaryConstructor.info.firstParamTypes

            def hasCustomUnapply(sym: Symbol): Boolean =
                """ does the companion object of the given symbol have custom unapply"""
                val companion = sym.companionModule
                companion.findMember(nme.unapply, NoPrefix, required = EmptyFlags, excluded = Synthetic).exists
                or companion.findMember(nme.unapplySeq, NoPrefix, required = EmptyFlags, excluded = Synthetic).exists

            def doShow(s: Space, flattenList: Boolean = False): String =
                match s:
                case Empty: "empty"
                case Typ(c: ConstantType, _): c.value.show
                case Typ(tp: TermRef, _): if (flattenList and tp <:< defn.NilType): "" else: tp.symbol.showName
                case Typ(tp, decomposed):
                    val cls = tp.classSymbol
                    if ctx.definitions.isTupleNType(tp.stripNamedTuple):
                        params(tp.stripNamedTuple).map(_ => "_").mkString("(", ", ", ")")
                    else if defn.ListType.isRef(cls): if flattenList: "_*" else: "_: List"
                    else if (defn.ConsType.isRef(cls)): if flattenList: "_, _*" else: "List(_, _*)"
                    else if cls.hasAnonymousChild: s"_: {tp.typeConstructor.show} (anonymous)"
                    else if cls.`is`(CaseClass) and not hasCustomUnapply(cls):
                        # use constructor syntax for case class
                        tp.typeConstructor.show + params(tp).map(_ => "_").mkString("(", ", ", ")")
                    else if not decomposed: "_"
                    else: "_: " + tp.show
                case Prod(tp, fun, params):
                    if ctx.definitions.isTupleNType(tp): "(" + params.map(doShow(_)).mkString(", ") + ")"
                    else if tp.isRef(defn.ConsType.symbol):
                        val body = params.map(doShow(_, flattenList = True)).filter(_.nonEmpty).mkString(", ")
                        if flattenList: body else: s"List({body})"
                    else if tp.classSymbol.isJavaRecord:
                        tp.typeConstructor.show + params.map(doShow(_)).mkString("(", ", ", ")")
                    else:
                        val isUnapplySeq = fun.symbol.name `eq` nme.unapplySeq
                        val paramsStr = params.map(doShow(_, flattenList = isUnapplySeq)).mkString("(", ", ", ")")

                        val prefix =
                            match fun.prefix:
                            case (pre: TermRef): pre.symbol.typeRef
                            case pre: pre

                        prefix.typeConstructor.show + paramsStr
                case Or(ss): ss.map(doShow(_, flattenList)).mkString(" | ")

            doShow(s)

    extension (_self_ : Type):
        private def stripUnsafeNulls()(using Context): Type =
            if Nullables.unsafeNullsEnabled: _self_.stripNull() else: _self_

    private def exhaustivityCheckable(sel: Tree)(using Context): Boolean =
        trace(i"exhaustivityCheckable({sel} {sel.className})"):
            # Possible to check everything, but be compatible with scalac by default
            def isCheckable(tp: Type): Boolean =
                trace(i"isCheckable({tp} {tp.className})"):
                    val tpw = tp.widen.dealias.stripUnsafeNulls()
                    val classSym = tpw.classSymbol
                    # requires an unknown number of changes to make work
                    classSym.`is`(Sealed) and not tpw.isLargeGenericTuple or #[ exclude large generic tuples from exhaustivity ]# tpw.isInstanceOf[OrType] or:
                        tpw.isInstanceOf[AndType] and:
                            val `and` = tpw.asInstanceOf[AndType]
                            isCheckable(`and`.tp1) or isCheckable(`and`.tp2)
                    or tpw.isRef(defn.BooleanClass) or classSym.isAllOf(JavaEnum) or classSym.`is`(Case) or classSym.isJavaRecord or tpw.isNamedTupleType or:
                        tpw.isInstanceOf[TypeRef] and:
                            val tref = tpw.asInstanceOf[TypeRef]
                            tref.isUpperBoundedAbstract and isCheckable(tref.info.hiBound)

            not sel.tpe.hasAnnotation(defn.UncheckedAnnot) and not sel.tpe.hasAnnotation(defn.RuntimeCheckedAnnot)
            and (ctx.settings.YcheckAllPatmat.value or isCheckable(sel.tpe))

    private def shouldCheckExamples(tp: Type)(using Context): Boolean =
        """ Whether counter-examples should be further checked? True for GADTs."""
        new TypeAccumulator[Boolean]:
            override def apply(b: Boolean, tp: Type): Boolean =
                match tp:
                case (tref: TypeRef) if tref.symbol.`is`(TypeParam) and variance != 1: True
                case tp: b or foldOver(b, tp)
        .apply(False, tp)

    def toUnderlying(tp: Type)(using Context): Type =
        """ Return the underlying type of non-module, non-constant, non-enum case singleton types.
            Also widen ExprType to its result type, and rewrap any annotation wrappers.
            For example, with `val opt = None`, widen `opt.type` to `None.type`.
        """
        trace(i"toUnderlying({tp} {tp.className})"):
            match tp:
            case (_: ConstantType): tp
            case (tp: TermRef) if tp.symbol.`is`(Module): tp
            case (tp: TermRef) if tp.symbol.isAllOf(EnumCase): tp
            case (tp: SingletonType): toUnderlying(tp.underlying)
            case (tp: ExprType): toUnderlying(tp.resultType)
            case AnnotatedType(tp, annot): AnnotatedType(toUnderlying(tp), annot)
            case FlexibleType(hi) as tp: tp.derivedFlexibleType(toUnderlying(hi))
            case _: tp

    private object SelectorBoundVar:
        """ Check if the SubMatch selector references the variable bound by the outer pattern.

            case x @ _ if x match
                 ^ pat    ^ selector
        """
        def unapply(args: (Tree, Tree))(using Context): Boolean =
            val (selector, pat) = args
            match pat:
            case (b: Bind): selector.symbol == b.symbol
            case _: False

    private object SelectorParamIndex:
        """ Find the index of the parameter in an outer UnApply pattern that directly binds the selector symbol.

            case Wrapper(c) if c match
                         ^ returns Some(0)
        """
        def unapply(args: (Tree, Tree))(using Context): Option[Int] =
            val (selector, pat) = args
            match unbind(pat):
            case UnApply(_, _, pats):
                val idx =
                    pats.indexWhere:
                        case (b: Bind): b.symbol == selector.symbol
                        case _: False

                Option.when(idx >= 0)(idx)
            case _: `None`

    private object SelectorFieldIndex:
        """ Find the constructor parameter index corresponding to a field access on the outer pattern's bound var.

            case x if x.version match     -- returns Some(1) for Document(title, version)
                      ^^^^^^^^^ selector
        """
        def unapply(args: (Tree, Tree))(using Context): Option[Int] =
            match args:
            case (Select(qual, fieldName), b: Bind) if b.symbol == qual.symbol:
                val cls = toUnderlying(qual.tpe).classSymbol
                if cls.`is`(CaseClass) and not cls.isOneOf(AbstractOrTrait):
                    val idx = cls.caseAccessors.indexWhere(_.name == fieldName)
                    Option.when(idx >= 0)(idx)
                else: `None`
            case _: `None`

    private def narrowProdParam(patSpace: Space, idx: Int, subSpace: Space)(using Context): Option[Space] =
        def narrow(prod: Prod): Option[Space] =
            val Prod(tp, unappTp, params) = prod
            if idx >= params.length: `None`
            else:
                val narrowedParam = simplify(intersect(params(idx), subSpace))
                Some(simplify(Prod(tp, unappTp, params.updated(idx, narrowedParam))))

        match patSpace:
        case Prod(tp, unappTp1, _) as prod:
            match expandCaseClass(tp):
            case None: `None`
            case Prod(_, unappTp2, _) if isSameUnapply(unappTp1, unappTp2): narrow(prod)
            case _: `None`
        case Typ(tp, _):
            match expandCaseClass(tp):
            case None: `None`
            case prod: narrow(prod)
        case _: `None`

    private def projectSubMatch(pat: Tree, sm: SubMatch)(using Context): Option[Space] =
        val Match(selector, cases) = sm
        val subSpace = Or(cases.map(projectCaseDef))
        if simplify(subSpace) == Empty: return `None`  # all sub-cases are guarded or empty; treat outer case as partial
        def selTyp = toUnderlying(selector.tpe)
        def patSpace = project(pat)
        match (selector, pat):
        case SelectorBoundVar(): Some(simplify(intersect(patSpace, subSpace)))
        case SelectorParamIndex(idx): narrowProdParam(patSpace, idx, subSpace)
        case SelectorFieldIndex(idx): narrowProdParam(patSpace, idx, subSpace)
        case _ if simplify(minus(project(selTyp), subSpace)) == Empty: Some(patSpace)
        case _: `None`

    private def resolveCaseDef(c: CaseDef, projectPat: Tree => Space)(using Context): (Space, Boolean) =
        """ Resolve the space covered by a case and whether it may be partial.
            @return (space, maybePartial) where maybePartial is true when the case
                    may not fully cover its pattern space (due to a guard or unresolvable SubMatch).
        """
        def patSpace = projectPat(c.pat)
        if not c.guard.isEmpty: (patSpace, True)
        else:
            match c.body:
            case (sm: SubMatch):
                match projectSubMatch(c.pat, sm):
                case Some(space): (space, False)
                case `None`: (patSpace, True)
            case _: (patSpace, False)

    private def projectCaseDef(c: CaseDef)(using Context): Space =
        """ Project a single CaseDef to the space it definitely covers"""
        val (space, maybePartial) = resolveCaseDef(c, project)
        if maybePartial: Empty else: space

    def checkExhaustivity(m: Match)(using Context): Boolean =
        trace(i"checkExhaustivity({m})"):
            val selTyp = toUnderlying(m.selector.tpe.stripUnsafeNulls()).dealias
            val targetSpace = trace(i"targetSpace({selTyp})")(project(selTyp))

            val patternSpace =
                Or:
                    m.cases.foldLeft(List.empty[Space]): (acc, x) =>
                        val space = trace(i"projectCaseDef({x.pat})")(projectCaseDef(x))
                        space :: acc

            val checkGADTSAT = shouldCheckExamples(selTyp)

            val uncovered =
                flatten(simplify(minus(targetSpace, patternSpace))).filter: s =>
                    s != Empty and (not checkGADTSAT or satisfiable(s))

            if uncovered.nonEmpty:
                val deduped = dedup(uncovered)
                report.warning(PatternMatchExhaustivity(deduped, m), m.selector)
                False
            else: True

    private def reachabilityCheckable(sel: Tree)(using Context): Boolean =
        # Ignore Expr[T] and Type[T] for unreachability as a special case.
        # Quote patterns produce repeated calls to the same unapply method, but with different implicit parameters.
        # Since we assume that repeated calls to the same unapply method overlap
        # and implicit parameters cannot normally differ between two patterns in one `match`,
        # the easiest solution is just to ignore Expr[T] and Type[T].
        not sel.tpe.hasAnnotation(defn.UncheckedAnnot) and not sel.tpe.widen.isRef(defn.QuotedExprClass) and not sel.tpe.widen.isRef(defn.QuotedTypeClass)
        and tpd.enclosingInlineds.isEmpty
        # Skip reachability on inlined code (eg i19157/i22212)

    def checkReachability(m: Match)(using Context): Unit =
        trace(i"checkReachability({m})"):
            val selTyp = toUnderlying(m.selector.tpe).dealias
            val isNullable = FlexibleType.isInstance(selTyp) or selTyp.classSymbol.isNullableClass

            val targetSpace =
                trace(i"targetSpace({selTyp})"):
                    if isNullable and not ctx.mode.`is`(Mode.SafeNulls):
                        project(OrType(selTyp, ConstantType(Constant(None)), soft = False))
                    else: project(selTyp)

            var hadNullOnly := False

            def projectPat(pat: Tree): Space =
                # Project toplevel wildcard pattern to nullable
                if isNullable and isWildcardArg(pat): Or(project(pat) :: nullSpace :: Nil) else: project(pat)

            @tailrec def recur(cases: List[CaseDef], prevs: List[Space], deferred: List[Tree]): Unit =
                match cases:
                case Nil: ()
                case (CaseDef(pat, _, _) as c) :: rest:
                    val (curr, maybePartial) = resolveCaseDef(c, projectPat)
                    val covered = trace("covered")(simplify(intersect(curr, targetSpace)))
                    val prev = trace("prev")(simplify(Or(prevs)))
                    if prev == Empty and covered == Empty: #[ defer until a case is reachable ]# recur(rest, prevs, pat :: deferred)
                    else:
                        for deferral in deferred.reverseIterator: report.warning(MatchCaseUnreachable(), deferral.srcPos)
                        if pat != EmptyTree and not pat.symbol.isAllOf(SyntheticCase, butNot = Method):  # rethrow case of catch uses EmptyTree  # ExpandSAMs default cases use SyntheticCase
                            if isSubspace(covered, prev): report.warning(MatchCaseUnreachable(), pat.srcPos)
                            else if isNullable and (not ctx.mode.`is`(Mode.SafeNulls) or FlexibleType.isInstance(selTyp)) and isWildcardArg(pat) and isSubspace(covered, Or(prev :: nullSpace :: Nil)) and not hadNullOnly:
                                # Issue OnlyNull warning only if:
                                # 0. Explicit nulls are disabled or the type of the selector is a flexible type;
                                # 1. The target space is nullable;
                                # 2. OnlyNull warning has not been issued before;
                                # 3. The pattern is a wildcard pattern;
                                # 4. The pattern is not covered by the previous cases,
                                #    but covered by the previous cases with null.
                                hadNullOnly := True
                                report.warning(MatchCaseOnlyNullWarning(), pat.srcPos)
                        # in redundancy check, take guard as false for a sound approximation
                        val newPrev = if maybePartial: prevs else: covered :: prevs
                        recur(rest, newPrev, Nil)

            recur(m.cases, Nil, Nil)
    end checkReachability

    def checkMatch(m: Match)(using Context): Boolean =
        """ Returns `true` if the match is definitely exhaustive."""
        # `maximizeType` adds pattern-bound symbols to the GADT state of its context:
        # keep them local to this match rather than the phase (and run) context.
        inContext(ctx.fresh.setFreshGADTBounds.setProperty(IsSubspaceCacheKey, mutable.Map.empty)):
            val isExhaustive =
                exhaustivityCheckable(m.selector)
                and inContext(ctx.withProperty(ExpandingCaseClassesKey, Some(mutable.Set.empty)))(checkExhaustivity(m))

            if reachabilityCheckable(m.selector): checkReachability(m)
            isExhaustive
