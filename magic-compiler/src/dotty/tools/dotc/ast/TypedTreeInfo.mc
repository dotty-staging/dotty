# package dotty.tools
# package dotc
# package ast
from .core import *
from .Flags import *
from .Trees import *
from .Types import *
from .Contexts import *
from .Names import *
from .StdNames import *
from .NameOps import *
from .Symbols import *
from .Annotations import Annotation
from .NameKinds import ContextBoundParamName
from .typer import ConstFold
from .reporting import trace
from .config import Feature
from .util import SrcPos
from .Decorators import *
from .Constants import Constant
from scala.collection import mutable
from scala.annotation import tailrec

trait TypedTreeInfo extends TreeInfo[Type]:
    val self: Trees.Instance[Type]
    private val _self_ : {self} = self
    from .TreeInfo import *
    from .tpd import cpy as _, *

    open def statPurity(tree: Tree)(using Context): PurityLevel =
        """ The purity level of this statement.
            @return   Pure        if statement has no side effects
                      Idempotent  if running the statement a second time has no side effects
                      Impure      otherwise
        """
        match unsplice(tree):
        case EmptyTree | TypeDef(_, _) | Import(_, _) | DefDef(_, _, _, _): Pure
        case ValDef(_, _, _) as vdef:
            if vdef.symbol.flags.`is`(Mutable): Impure else: exprPurity(vdef.rhs) `min` Pure
        case _: Impure
        # TODO: It seem like this should be exprPurity(tree)
        # But if we do that the repl/vars test break. Need to figure out why that's the case.

    open def exprPurity(tree: Tree)(using Context): PurityLevel =
        """ The purity level of this expression. See docs for PurityLevel for what that means

            Note that purity and idempotency are treated differently.
            References to modules and lazy vals are impure (side-effecting) both because
            side-effecting code may be executed and because the first reference
            takes a different code path than all to follow; but they are idempotent
            because running the expression a second time gives the cached result.
        """
        match unsplice(tree):
        case EmptyTree | This(_) | Super(_, _) | Literal(_): PurePath
        case Ident(_): refPurity(tree)
        case Select(qual, _):
            if (tree.symbol.`is`(Erased)): Pure else: refPurity(tree) `min` exprPurity(qual)
        case New(_) | Closure(_, _, _): Pure
        case TypeApply(fn, _):
            sym = fn.symbol
            if tree.tpe.isInstanceOf[MethodOrPoly]: exprPurity(fn)
            else if sym == defn.QuotedTypeModule_of or sym == defn.Predef_classOf or sym == defn.Compiletime_erasedValue and tree.tpe.dealias.isInstanceOf[ConstantType] or defn.capsErasedValueMethods.contains(sym):
                Pure
            else: Impure
        case Apply(fn, args):
            factorPurity = minOf(exprPurity(fn), args.map(exprPurity))
            if tree.tpe.isInstanceOf[MethodOrPoly]: #[ no evaluation ]# factorPurity `min` Pure
            else if isPureApply(tree, fn): factorPurity `min` Pure
            else if fn.symbol.isStableMember #[ && fn.symbol.is(Lazy) ]#: factorPurity `min` Idempotent
            else: Impure
        case Typed(expr, _): exprPurity(expr)
        case Block(stats, expr): minOf(exprPurity(expr), stats.map(statPurity))
        case Inlined(_, bindings, expr): minOf(exprPurity(expr), bindings.map(statPurity))
        case NamedArg(_, expr): exprPurity(expr)
        case Assign(v, rhs): exprPurity(v) `min` exprPurity(rhs)
        case _: Impure

    private def minOf(l0: PurityLevel, ls: List[PurityLevel]) = ls.foldLeft(l0)(_ `min` _)

    open def isPurePath(tree: Tree)(using Context): Boolean =
        match tree.tpe:
        case (tpe: ConstantType): exprPurity(tree) >= Pure
        case _: exprPurity(tree) == PurePath

    open def isPureExpr(tree: Tree)(using Context): Boolean = exprPurity(tree) >= Pure

    open def isIdempotentPath(tree: Tree)(using Context): Boolean =
        match tree.tpe:
        case (tpe: ConstantType): exprPurity(tree) >= Idempotent
        case _: exprPurity(tree) >= IdempotentPath

    open def isIdempotentExpr(tree: Tree)(using Context): Boolean = exprPurity(tree) >= Idempotent
    open def isPureBinding(tree: Tree)(using Context): Boolean = statPurity(tree) >= Pure

    open def isPureSyntheticCaseApply(sym: Symbol)(using Context): Boolean =
        sym.isAllOf(SyntheticMethod) and sym.name == nme.apply and sym.owner.`is`(Module) and:
            cls = sym.owner.companionClass
            cls.`is`(Case) and cls.isNoInitsRealClass

    open def isKnownPureOp(sym: Symbol)(using Context): Boolean =
        """ True for operations known not to observe their arguments, such as primitive arithmetic."""
        sym.owner.isPrimitiveValueClass or sym.owner == defn.StringClass or defn.pureMethods.contains(sym)

    open def isPureApply(tree: Tree, fn: Tree)(using Context): Boolean =  # A constant expression with pure arguments is pure.  # constructors of no-inits classes are stable
        """ Is the application `tree` with function part `fn` known to be pure?
            Function value and arguments can still be impure.
        """
        tree.tpe.isInstanceOf[ConstantType] and tree.symbol != NoSymbol and isKnownPureOp(tree.symbol) or fn.symbol.isStableMember and fn.symbol.isConstructor
        or isPureSyntheticCaseApply(fn.symbol)

    open def refPurity(tree: Tree)(using Context): PurityLevel =
        """ The purity level of this reference.
            @return
              PurePath        if reference is (nonlazy and stable)
                              or to a parameterized function
                              or its type is a constant type
              IdempotentPath  if reference is lazy and stable
              Impure          otherwise
        """
        sym = tree.symbol
        if (not tree.hasType): Impure
        else if not tree.tpe.widen.isParameterless: PurePath
        else if sym.`is`(Erased): PurePath
        else if tree.tpe.isInstanceOf[ConstantType]: PurePath
        else if (not sym.isStableMember): Impure
        else if (sym.`is`(Module)):
            if sym.moduleClass.isNoInitsRealClass or sym.`is`(Package) or sym.moduleClass.isJavaStaticsClass:
                PurePath
            else: IdempotentPath
        else if (sym.`is`(Lazy)): IdempotentPath
        else if sym.isAllOf(InlineParam): Impure
        else: PurePath

    open def isPureRef(tree: Tree)(using Context): Boolean = refPurity(tree) == PurePath
    open def isIdempotentRef(tree: Tree)(using Context): Boolean = refPurity(tree) >= IdempotentPath

    open def constToLiteral(tree: Tree)(using Context): Tree =
        """ (1) If `tree` is a constant expression, its value as a Literal,
            or `tree` itself otherwise.

            Note: Demanding idempotency instead of purity in literalize is strictly speaking too loose.
            Example

              object O { final val x = 42; println("43") }
              O.x

            Strictly speaking we can't replace `O.x` with `42`.  But this would make
            most expressions non-constant. Maybe we can change the spec to accept this
            kind of eliding behavior. Or else enforce true purity in the compiler.
            The choice will be affected by what we will do with `inline` and with
            Singleton type bounds (see SIP 23). Presumably

               object O1 { val x: Singleton = 42; println("43") }
               object O2 { inline val x = 42; println("43") }

            should behave differently.

               O1.x  should have the same effect as   { println("43"); 42 }

            whereas

               O2.x = 42

            Revisit this issue once we have standardized on `inline`. Then we can demand
            purity of the prefix unless the selection goes to a inline val.

            Note: This method should be applied to all term tree nodes that are not literals,
                  that can be idempotent, and that can have constant types. So far, only nodes
                  of the following classes qualify:

                  Ident
                  Select
                  TypeApply

            (2) A primitive unary operator expression `pre.op` where `op` is one of `+`, `-`, `~`, `!`
            that has a constant type `ConstantType(v)` but that is not a constant expression
            (i.e. `pre` has side-effects) is translated to

               { pre; v }

            (3) An expression `pre.getClass[..]()` that has a constant type `ConstantType(v)` but where
            `pre` has side-effects is translated to:

               { pre; v }

            This avoids the situation where we have a Select node that does not have a symbol.
        """
        assert(not tree.isType)
        tree1 = ConstFold(tree)
        match tree1.tpe.widenTermRefExpr.dealias.normalized:
        case ConstantType(Constant(_: Type)) if tree.isInstanceOf[Block]:
            # We can't rewrite `{ class A; classOf[A] }` to `classOf[A]`, so we leave
            # blocks returning a class literal alone, even if they're idempotent.
            tree1
        case ConstantType(value):
            def dropOp(t: Tree): Tree =
                match t:
                case Select(pre, _) if t.tpe.isInstanceOf[ConstantType]:
                    # it's a primitive unary operator
                    pre
                case Apply(TypeApply(Select(pre, nme.getClass_), _), Nil): pre
                case _: tree1

            countsAsPure = if dropOp(tree1).symbol.isInlineVal: isIdempotentExpr(tree1) else: isPureExpr(tree1)
            if countsAsPure: Literal(value).withSpan(tree.span)
            else:
                pre = dropOp(tree1)
                if pre `eq` tree1: tree1
                else:
                    # it's a primitive unary operator or getClass call;
                    # Simplify `pre.op` to `{ pre; v }` where `v` is the value of `pre.op`
                    Block(pre :: Nil, Literal(value)).withSpan(tree.span)
        case _: tree1

    open def isExtMethodApply(tree: Tree)(using Context): Boolean =
        match methPart(tree):
        case Inlined(call, _, _): isExtMethodApply(call)
        case Select(qual, nme.apply) as tree: tree.symbol.`is`(ExtensionMethod) or isExtMethodApply(qual)
        case tree: tree.symbol.`is`(ExtensionMethod)

    open def isSpuriousApply(fn: Tree, args: List[Trees.Tree[?]])(using Context): Boolean =
        """ Is `fn()` as spurious type application? This is the case if `fn` is a parameterless function,
            the list of arguents `args` is empty, and `fn` overrides a Java method (which would
            be a zero-parameter method). We accept such applications when unpickling and when
            retyping during inlining.
        """
        fn.tpe.widenSingleton.isInstanceOf[ExprType] and args.isEmpty
        and fn.symbol.allOverriddenSymbols.exists(sym => sym.`is`(JavaDefined) or sym.owner == defn.AnyClass)
    # include Any_toString and Any_hashCode

    open def mayBeVarGetter(sym: Symbol)(using Context): Boolean =
        """ Is symbol potentially a getter of a mutable variable?"""
        def maybeGetterType(tpe: Type): Boolean =
            match tpe:
            case (_: ExprType): True
            case (tpe: MethodType): tpe.isImplicitMethod
            case (tpe: PolyType): maybeGetterType(tpe.resultType)
            case _: False

        sym.owner.isClass and not sym.isStableMember and maybeGetterType(sym.info)

    open def isVariableOrGetter(tree: Tree)(using Context): Boolean =
        """ Is tree a reference to a mutable variable, or to a potential getter
            that has a setter in the same class?
        """
        def sym = tree.symbol
        def isVar = sym.isMutableVarOrAccessor
        def isGetter = mayBeVarGetter(sym) and sym.owner.info.member(sym.name.asTermName.setterName).exists
        match unsplice(tree):
        case Ident(_): isVar
        case Select(_, _): isVar or isGetter
        case Apply(_, _):
            match methPart(tree):
            case Select(qual, nme.apply): qual.tpe.member(nme.update).exists
            case _: False
        case _: False

    open def isSelf(tree: Tree, enclClass: Symbol)(using Context): Boolean =
        """ Is tree a `this` node which belongs to `enclClass`?"""
        match unsplice(tree):
        case This(_): tree.symbol == enclClass
        case _: False

    open def stripCast(tree: Tree)(using Context): Tree =
        """ Strips layers of `.asInstanceOf[T]` / `_.$asInstanceOf[T]()` from an expression"""
        def isCast(sel: Tree) = sel.symbol.isTypeCast
        match unsplice(tree):
        case TypeApply(Select(inner, _) as sel, _) if isCast(sel): stripCast(inner)
        case Apply(TypeApply(Select(inner, _) as sel, _), Nil) if isCast(sel): stripCast(inner)
        case t: t

    open def allArgss(tree: Tree): List[List[Tree]] =
        """ The type and term arguments of a possibly curried call, in the order they are given"""
        @tailrec def loop(tree: Tree, argss: List[List[Tree]]): List[List[Tree]] =
            match tree:
            case (tree: GenericApply): loop(tree.fun, tree.args :: argss)
            case _: argss

        loop(tree, Nil)

    open def funPart(tree: Tree): Tree =
        """ The function part of a possibly curried call. Unlike `methPart` this one does
            not decompose blocks
        """
        match tree:
        case (tree: GenericApply): funPart(tree.fun)
        case tree: tree

    open def decomposeTemplateBody(body: List[Tree])(using Context): (List[Tree], List[Tree]) =
        """ Decompose a template body into parameters and other statements"""
        body.partition:
            case (stat: TypeDef): stat.symbol.`is`(Flags.Param)
            case (stat: ValOrDefDef): stat.symbol.`is`(Flags.ParamAccessor) and not stat.symbol.isSetter
            case _: False

    object closure:
        """ An extractor for closures, possibly typed, and possibly including the
            definition of the anonymous def.
        """
        def unapply(tree: Tree)(using Context): Option[(List[Tree], Tree, Tree)] =
            match tree:
            case Block((meth: DefDef) :: Nil, closure: Closure) if meth.symbol == closure.meth.symbol:
                unapply(closure)
            case Block(Nil, expr): unapply(expr)
            case Closure(env, meth, tpt): Some(env, meth, tpt)
            case Typed(expr, _): unapply(expr)
            case _: `None`

    object blockEndingInClosure:
        """ An extractor for a closure or a block ending in one. This was
            previously `closure` before that one was tightened.
        """
        def unapply(tree: Tree)(using Context): Option[(List[Tree], Tree, Tree)] =
            match tree:
            case Block(_, expr): unapply(expr)
            case _: closure.unapply(tree)

    object closureDef:
        """ An extractor for def of a closure contained the block of the closure."""
        def unapply(tree: Tree)(using Context): Option[DefDef] =
            match tree:
            case Block((meth: DefDef) :: Nil, closure: Closure) if meth.symbol == closure.meth.symbol:
                Some(meth)
            case Block(Nil, expr): unapply(expr)
            case _: `None`

    object possiblyTypedClosureDef:
        """ An extractor for the method of a closure contained the block of the closure,
            possibly with type ascriptions.
        """
        def unapply(tree: Tree)(using Context): Option[DefDef] =
            match tree:
            case Typed(expr, _): unapply(expr)
            case _: closureDef.unapply(tree)

    open def closureBody(tree: Tree)(using Context): Tree =
        """ If tree is a closure, its body, otherwise tree itself"""
        match tree:
        case closureDef(meth): meth.rhs
        case _: tree

    open def isEtaExpansion(mdef: DefDef)(using Context): Boolean =
        """ Is `mdef` an eta-expansion of a method reference? To recognize this, we use
            the following criterion: A method definition is an eta expansion, if
            it contains at least one term paramter, the parameter has a zero extent span,
            and the right hand side is either an application or a closure with'
            an anonymous method that's itself characterized as an eta expansion.
        """
        not rhsOfEtaExpansion(mdef).isEmpty

    open def rhsOfEtaExpansion(mdef: DefDef)(using Context): Tree =
        match mdef.paramss:
        case (param :: _) :: _ if param.asInstanceOf[Tree].span.isZeroExtent:
            match mdef.rhs:
            case (rhs: Apply): rhs
            case closureDef(mdef1): rhsOfEtaExpansion(mdef1)
            case _: EmptyTree
        case _: EmptyTree

    open def patVars(tree: Tree)(using Context): List[Symbol] =
        """ The variables defined by a pattern, in reverse order of their appearance."""
        acc =
            new TreeAccumulator[List[Symbol]]:
                private val outer: {self} = self

                def apply(syms: List[Symbol], tree: Tree)(using Context) =
                    match tree:
                    case Bind(_, body): apply(tree.symbol :: syms, body)
                    case Annotated(tree, Ident(tpnme.BOUNDTYPE_ANNOT) as id): apply(id.symbol :: syms, tree)
                    case QuotePattern(bindings, body, _): quotePatVars(bindings.map(_.symbol) ::: syms, body)
                    case _: foldOver(syms, tree)

                private object quotePatVars extends TreeAccumulator[List[Symbol]]:
                    def apply(syms: List[Symbol], tree: Tree)(using Context) =
                        match tree:
                        case SplicePattern(pat, _, _): outer.apply(syms, pat)
                        case _: foldOver(syms, tree)

        acc(Nil, tree)

    open def isCatchCase(cdef: CaseDef)(using Context): Boolean =
        """ Is this pattern node a catch-all or type-test pattern?"""
        match cdef:
        case CaseDef(Typed(Ident(nme.WILDCARD), tpt), EmptyTree, _): isSimpleThrowable(tpt.tpe)
        case CaseDef(Bind(_, Typed(Ident(nme.WILDCARD), tpt)), EmptyTree, _): isSimpleThrowable(tpt.tpe)
        case _: isDefaultCase(cdef)

    private def isSimpleThrowable(tp: Type)(using Context): Boolean =
        match tp:
        case TypeRef(pre, _) as tp:
            (pre == NoPrefix or pre.typeSymbol.isStatic) and tp.symbol.derivesFrom(defn.ThrowableClass)
            and not tp.symbol.`is`(Trait)
        case _: False

    open def localSyms(stats: List[Tree])(using Context): List[Symbol] =
        """ The symbols defined locally in a statement list"""
        if stats.isEmpty: Nil
        else:
            locals = new mutable.ListBuffer[Symbol]
            for stat in stats:
                if stat.isDef:
                    sym = stat.symbol
                    if sym.exists: locals += sym
            locals.toList

    open def definedSym(tree: Tree)(using Context): Symbol =
        """ If `tree` is a DefTree, the symbol defined by it, otherwise NoSymbol"""
        if (tree.isDef): tree.symbol else: NoSymbol

    open def defPath(sym: Symbol, root: Tree)(using Context): List[Tree] =
        """ Going from child to parent, the path of tree nodes that starts
            with a definition of symbol `sym` and ends with `root`, or Nil
            if no such path exists.
            Pre: `sym` must have a position.
        """
        trace.onDebug(s"defpath({sym} with position {sym.span}, {root.show})"):
            require(sym.span.exists, sym)

            object accum extends TreeAccumulator[List[Tree]]:
                def apply(x: List[Tree], tree: Tree)(using Context): List[Tree] =
                    if (tree.span.contains(sym.span)):
                        if (definedSym(tree) == sym): tree :: x
                        else:
                            x1 = foldOver(x, tree)
                            if (x1 `ne` x): tree :: x1 else: x1
                    else: x

            accum(Nil, root)

    open def topLevelClasses(tree: Tree)(using Context): List[ClassSymbol] =
        """ The top level classes in this tree, including only those module classes that
            are not a linked class of some other class in the result.
        """
        match tree:
        case PackageDef(_, stats): stats.flatMap(topLevelClasses)
        case (tdef: TypeDef) if tdef.symbol.isClass: tdef.symbol.asClass :: Nil
        case _: Nil

    open def sliceTopLevel(tree: Tree, cls: ClassSymbol)(using Context): List[Tree] =
        """ The tree containing only the top-level classes and objects matching either `cls` or its companion object"""
        match tree:
        case PackageDef(pid, stats):
            slicedStats = stats.flatMap(sliceTopLevel(_, cls))
            isEffectivelyEmpty = slicedStats.forall(_.isInstanceOf[Import])
            if isEffectivelyEmpty: Nil else: cpy.PackageDef(tree)(pid, slicedStats) :: Nil
        case (tdef: TypeDef):
            sym = tdef.symbol
            assert(sym.isClass or ctx.tolerateErrorsForBestEffort)
            if (cls == sym or cls == sym.linkedClass): tdef :: Nil else: Nil
        case (vdef: ValDef):
            sym = vdef.symbol
            assert(sym.`is`(Module) or ctx.tolerateErrorsForBestEffort)
            if (cls == sym.companionClass or cls == sym.moduleClass): vdef :: Nil else: Nil
        case tree: tree :: Nil

    open def definingStats(sym: Symbol)(using Context): List[Tree] =
        """ The statement sequence that contains a definition of `sym`, or Nil
            if none was found.
            For a tree to be found, The symbol must have a position and its definition
            tree must be reachable from come tree stored in an enclosing context.
        """
        if (not sym.span.exists or (ctx `eq` NoContext) or (ctx.compilationUnit `eq` NoCompilationUnit)):
            Nil
        else:
            match defPath(sym, ctx.compilationUnit.tpdTree):
            case defn :: encl :: _:
                def verify(stats: List[Tree]) = if (stats `exists` (definedSym(_) == sym)): stats else: Nil
                match encl:
                case Block(stats, _): verify(stats)
                case (encl: Template): verify(encl.body)
                case PackageDef(_, stats): verify(stats)
                case _: Nil
            case nil: Nil

    open def tupleArgs(tree: Tree)(using Context): List[Tree] =
        """ If `tree` is an instance of `TupleN[...](e1, ..., eN)`, the arguments `e1, ..., eN`
            otherwise the empty list.
        """
        match tree:
        case Block(Nil, expr): tupleArgs(expr)
        case Inlined(_, Nil, expr): tupleArgs(expr)
        case Apply(fn: NameTree, args) if fn.name == nme.apply and fn.symbol.owner.`is`(Module) and defn.isTupleClass(fn.symbol.owner.companionClass):
            args
        case _: Nil

    open def qualifier(tree: Tree)(using Context): Tree =
        """ The qualifier part of a Select or Ident.
            For an Ident, this is the `This` of the current class.
        """
        match tree:
        case Select(qual, _): qual
        case (tree: Ident): desugarIdentPrefix(tree)
        case _: This(ctx.owner.enclosingClass.asClass)

    open def isStructuralTermSelectOrApply(tree: Tree)(using Context): Boolean =
        """ Is this a (potentially applied) selection of a member of a structural type
            that is not a member of an underlying class or trait?
        """
        def isStructuralTermSelect(tree: Select) =
            def hasRefinement(qualtpe: Type): Boolean =
                match qualtpe.dealias:
                case defn.FunctionTypeOfMethod(_): False
                case (tp: MatchType): hasRefinement(tp.tryNormalize)
                case RefinedType(parent, rname, rinfo): rname == tree.name or hasRefinement(parent)
                case (tp: TypeProxy): hasRefinement(tp.superType)
                case (tp: AndType): hasRefinement(tp.tp1) or hasRefinement(tp.tp2)
                case (tp: OrType): hasRefinement(tp.tp1) or hasRefinement(tp.tp2)
                case _: False

            def isDynamicMethod(name: Name): Boolean =
                name == nme.applyDynamic or name == nme.selectDynamic or name == nme.updateDynamic
                or name == nme.applyDynamicNamed

            not tree.symbol.exists and tree.isTerm and not isDynamicMethod(tree.name)  # Don't treat dynamic method calls as structural (prevents infinite recursion)
            and hasRefinement(tree.qualifier.tpe)

        match funPart(tree):
        case (tree: Select): isStructuralTermSelect(tree)
        case _: False

    def splitAtSuper(constrStats: List[Tree])(using ctx: Context): (List[Tree], List[Tree]) =
        """ Return a pair consisting of (supercall, rest)

            - supercall: the superclass call, excluding trait constr calls

            The supercall is always the first statement (if it exists)
        """
        match constrStats.toList:
        case (sc: Apply) :: rest if sc.symbol.isConstructor: (sc :: Nil, rest)
        case (Block(_, sc: Apply) as block) :: rest if sc.symbol.isConstructor: (block :: Nil, rest)
        case stats: (Nil, stats)

    extension (t1: Tree):
        open def ===(t2: Tree)(using Context): Boolean =
            """ Structural tree comparison (since == on trees is reference equality).
                For the moment, only Ident, Select, Literal, Apply and TypeApply are supported
            """
            match (t1, t2):
            case (t1: Ident, t2: Ident): t1.symbol == t2.symbol
            case (Select(q1, _) as t1, Select(q2, _) as t2): t1.symbol == t2.symbol and q1 === q2
            case (Literal(c1), Literal(c2)): c1 == c2
            case (Apply(f1, as1), Apply(f2, as2)): f1 === f2 and as1.corresponds(as2)(_ === _)
            case (TypeApply(f1, ts1), TypeApply(f2, ts2)): f1 === f2 and ts1.tpes.corresponds(ts2.tpes)(_ =:= _)
            case _: False

        open def hash(using Context): Int =
            """ Structural tree comparison (since == on trees is reference equality).
                For the moment, only Ident, Select, Literal, Apply and TypeApply are supported
            """
            t1.getClass.hashCode * 37 + t1.matchWith:
                case (t1: Ident): t1.symbol.hashCode
                case Select(q1, _) as t1: t1.symbol.hashCode * 41 + q1.hash
                case Literal(c1): c1.hashCode
                case Apply(f1, as1): as1.foldLeft(f1.hash)((h, arg) => h * 41 + arg.hash)
                case TypeApply(f1, ts1): ts1.foldLeft(f1.hash)((h, arg) => h * 41 + arg.tpe.hash)
                case _: t1.hashCode

    open def assertAllPositioned(tree: Tree)(using Context): Unit =
        tree.foreachSubTree:
            case (t: WithoutTypeOrPos[_]): ()
            case t: assert(t.span.exists, i"{t}")

    object QuotedTypeOf:
        def unapply(tree: tpd.Apply)(using Context): Option[tpd.Tree] =
            """ Extracts the content of a quoted tree.
                The result can be the contents of a term or type quote, which
                will return a term or type tree respectively.
            """
            if tree.symbol == defn.QuotedTypeModule_of:
                # quoted.Type.of[<body>](quotes)
                val TypeApply(_, body :: _) = (tree.fun: @unchecked)
                Some(body)
            else: `None`

    object SplicedType:
        """ Extractors for type splices"""
        def unapply(tree: tpd.Select)(using Context): Option[tpd.Tree] =
            """ Extracts the content of a spliced type tree.
                The result can be the contents of a type splice, which
                will return a type tree.
            """
            if tree.symbol.isTypeSplice: Some(tree.qualifier) else: `None`

    extension (tree: tpd.Quote):
        open def bodyType(using Context): Type =
            """ Type of the quoted expression as seen from outside the quote"""
            quoteType = tree.tpe  # `Quotes ?=> Expr[T]` or `Quotes ?=> Type[T]`
            exprType = quoteType.argInfos.last  # `Expr[T]` or `Type[T]`
            exprType.argInfos.head  # T

    extension (tree: tpd.QuotePattern):
        open def bodyType(using Context): Type =
            """ Type of the quoted pattern"""
            quoteType = tree.tpe  # `Expr[T]` or `Type[T]`
            quoteType.argInfos.head  # T

    object AssertNotNull:
        """ Extractor for not-null assertions.
            A not-null assertion for reference `x` has the form `x.$asInstanceOf$[x.type & T]`.
        """
        def apply(tree: tpd.Tree, tpnn: Type)(using Context): tpd.Tree =
            tree.select(defn.Any_typeCast).appliedToType(AndType(tree.tpe, tpnn))

        def unapply(tree: tpd.TypeApply)(using Context): Option[tpd.Tree] =
            match tree:
            case TypeApply(Select(qual: RefTree, nme.asInstanceOfPM), arg :: Nil):
                match arg.tpe:
                case AndType(ref, nn1) if qual.tpe `eq` ref:
                    match qual.tpe.widen:
                    case OrNull(nn2) if nn1 `eq` nn2: Some(qual)
                    case _: `None`
                case _: `None`
            case _: `None`
    end AssertNotNull

    object ConstantValue:
        def unapply(tree: Tree)(using Context): Option[Any] =
            match tree:
            case Typed(expr, _): unapply(expr)
            case Inlined(_, Nil, expr): unapply(expr)
            case Block(Nil, expr): unapply(expr)
            case _:
                match tree.tpe.widenTermRefExpr.dealias.normalized:
                case ConstantType(Constant(x)): Some(x)
                case _: `None`
