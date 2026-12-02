# package dotty.tools
# package dotc
# package typer
from .core import *
from .ast import Trees, untpd, tpd
from .Contexts import *
from .Types import *
from .Flags import *
from .Symbols import *
from .Names import *
from .NameKinds import UniqueName
from .util.Spans import *
from .collection import mutable
from .Trees import *

trait Lifter:
    """ A class that handles argument lifting. Argument lifting is needed in the following
        scenarios:
         - eta expansion
         - applications with default arguments
         - applications with out-of-order named arguments
        Lifting generally lifts impure expressions only, except in the case of possible
        default arguments, where we lift also complex pure expressions, since in that case
        arguments can be duplicated as arguments to default argument methods.
    """
    from .tpd import *

    def noLift(expr: Tree)(using Context): Boolean
    """ Test indicating `expr` does not need lifting"""

    #[protected]# open def exprLifter: Lifter = NoLift
    """ The corresponding lifter for pass-by-name arguments"""

    private def lifterFor(paramType: Type): Lifter =
        if paramType.isInstanceOf[ExprType]: exprLifter else: self

    open def wouldLift(arg: tpd.Tree, paramType: Type)(using Context): Boolean =
        """ Returns true if the argument would be lifted for the given parameter type."""
        not paramType.hasAnnotation(defn.InlineParamAnnot) and not lifterFor(paramType).noLift(arg)

    #[protected]# open def liftedFlags: FlagSet = EmptyFlags
    """ The flags of a lifted definition"""

    #[protected]# open def liftedDef(sym: TermSymbol, rhs: Tree)(using Context): MemberDef =
        """ The tree of a lifted definition"""
        # Mark the type of lifted definitions as inferred
        ValDef(sym, rhs, inferred = True)

    #[protected]# open def liftedExprType(expr: Tree)(using Context): Type =
        """ Type assigned to a lifted temporary symbol."""
        tp = expr.tpe.deskolemized
        if tp.isStable: tp else: tp.widen

    #[protected]# open def onLiftedDef(tree: Tree)(using Context): Unit = ()
    """ Hook for lifters that need to record or mark freshly created lifted defs."""

    #[protected]# open def liftedRef(lifted: TermSymbol, liftedType: Type, expr: Tree)(using Context): Tree =
        ref(lifted.termRef)

    private def lift(defs: mutable.ListBuffer[Tree], expr: Tree, prefix: TermName = EmptyTermName)(using Context): Tree =
        if (noLift(expr)): expr
        else:
            name = UniqueName.fresh(prefix)
            # don't instantiate here, as the type params could be further constrained, see tests/pos/pickleinf.scala
            var liftedType := liftedExprType(expr)
            if (liftedFlags.`is`(Method)): liftedType := ExprType(liftedType)

            # Lifted definitions will be added to a local block, so they need to be
            # at a higher nesting level to prevent leaks. See tests/pos/i15174.scala
            lifted =
                newSymbol(
                    ctx.owner,
                    name,
                    liftedFlags | Synthetic,
                    liftedType,
                    coord = spanCoord(expr.span),
                    nestingLevel = ctx.nestingLevel + 1
                )

            liftedTree = liftedDef(lifted, expr).withSpan(expr.span).changeNonLocalOwners(lifted).setDefTree
            onLiftedDef(liftedTree)
            defs += liftedTree
            liftedRef(lifted, liftedType, expr).withSpan(expr.span.focus)

    open def liftAssigned(defs: mutable.ListBuffer[Tree], tree: Tree)(using Context): Tree =
        """ Lift out common part of lhs tree taking part in an operator assignment such as

               lhs += expr
        """
        match tree:
        case Apply(MaybePoly(Select(pre, name) as fn, targs), args):
            cpy.Apply(tree)(
                cpy.Select(fn)(lift(defs, pre), name).appliedToTypeTrees(targs),
                liftArgs(defs, fn.tpe, args)
            )
        case Select(pre, name): cpy.Select(tree)(lift(defs, pre), name)
        case _: tree

    private def liftArg(defs: mutable.ListBuffer[Tree], arg: Tree, prefix: TermName = EmptyTermName)(using Context): Tree =
        """ Lift a function argument, stripping any NamedArg wrapper and repeated Typed trees"""
        match arg:
        case NamedArg(name, arg1) as arg: cpy.NamedArg(arg)(name, lift(defs, arg1, prefix))
        case Typed(arg1, tpt) as arg if tpt.typeOpt.isRepeatedParam:
            cpy.Typed(arg)(lift(defs, arg1, prefix), tpt)
        case arg: lift(defs, arg, prefix)

    open def liftArgs(defs: mutable.ListBuffer[Tree], methRef: Type, args: List[Tree])(using Context): List[Tree] =
        """ Lift arguments that are not-idempotent into ValDefs in buffer `defs`
            and replace by the idents of so created ValDefs.
        """
        match methRef.widen:
        case (mt: MethodType):
            args.lazyZip(mt.paramNames).lazyZip(mt.paramInfos).map: (arg, name, tp) =>
                if tp.hasAnnotation(defn.InlineParamAnnot): arg
                else: lifterFor(tp).liftArg(defs, arg, if name.firstPart.contains(c'$'): EmptyTermName else: name)
        case _: args.mapConserve(liftArg(defs, _))

    open def liftApp(defs: mutable.ListBuffer[Tree], tree: Tree)(using Context): Tree =
        """ Lift out function prefix and all arguments from application

               pre.f(arg1, ..., argN)   becomes

               val x0 = pre
               val x1 = arg1
               ...
               val xN = argN
               x0.f(x1, ..., xN)

            But leave pure expressions alone.
        """
        match tree:
        case Apply(fn, args):
            fn1 = liftApp(defs, fn)
            args1 = liftArgs(defs, fn.tpe, args)
            cpy.Apply(tree)(fn1, args1)
        case TypeApply(fn, targs): cpy.TypeApply(tree)(liftApp(defs, fn), targs)
        case Select(pre, name) if isPureRef(tree):
            liftedPrefix =
                if tree.symbol.`is`(HasDefaultParams): liftPrefix(defs, pre)
                else: liftNonIdempotentPrefix(defs, pre)

            cpy.Select(tree)(liftedPrefix, name)
        case Block(stats, expr): liftApp(defs ++= stats, expr)
        case New(tpt): tree
        case _: lift(defs, tree)

    private def liftNonIdempotentPrefix(defs: mutable.ListBuffer[Tree], tree: Tree)(using Context): Tree =
        """ Lift prefix `pre` of an application `pre.f(...)` to

               val x0 = pre
               x0.f(...)

            unless `pre` is idempotent.
        """
        if (isIdempotentExpr(tree)): tree else: lift(defs, tree)

    private def liftPrefix(defs: mutable.ListBuffer[Tree], tree: Tree)(using Context): Tree =
        """ Lift prefix `pre` of an application `pre.f(...)` to

               val x0 = pre
               x0.f(...)

            unless `pre` is idempotent reference, a `this` reference, a literal value, or the prefix of an `init` (`New` tree).

            Note that default arguments will refer to the prefix, we do not want
            to re-evaluate a complex expression each time we access a getter.
        """
        match tree:
        case (tree: Literal): tree
        case (tree: This): tree
        case (tree: New): tree  # prefix of <init> call
        case (tree: RefTree) if isIdempotentExpr(tree): tree
        case _: lift(defs, tree)

object NoLift extends Lifter:
    """ No lifting at all"""
    def noLift(expr: tpd.Tree)(using Context): Boolean = True

open class LiftImpure extends Lifter:
    """ Lift all impure arguments"""
    open def noLift(expr: tpd.Tree)(using Context): Boolean = tpd.isPureExpr(expr)

object LiftImpure extends LiftImpure

open class LiftComplex extends Lifter:
    """ Lift all impure or complex arguments"""
    open def noLift(expr: tpd.Tree)(using Context): Boolean = tpd.isPurePath(expr)

object LiftComplex extends LiftComplex

object EtaExpansion extends LiftImpure:
    """ Lifter for eta expansion"""
    from .tpd import *

    def etaExpand(tree: Tree, mt: MethodType, xarity: Int)(using Context): untpd.Tree =
        """ Eta-expanding a tree means converting a method reference to a function value.
            @param    tree       The tree to expand
            @param    mt         The type of the method reference
            @param    xarity     The arity of the expected function type
            and assume the lifted application of `tree` (@see liftApp) is

                   { val xs = es; expr }

            The result of the eta-expansion is either (1)

                   { val xs = es; (x1, ..., xn) => expr(x1, ..., xn) }

            or (2)

                   { val xs = es; (x1: T1, ..., xn: Tn) => expr(x1, ..., xn) }

            or (3)

                   { val xs = es; (x1: T1, ..., xn: Tn) => expr(x1, ..., xn) _ }

            where `T1, ..., Tn` are the parameter types of the expanded method.
            If `expr` has implicit function type, the arguments are passed with `given`.
            E.g. for (1):

                { val xs = es; (x1, ..., xn) => expr(using x1, ..., xn) }

            Case (3) applies if the method is curried, i.e. its result type is again a method
            type. Case (2) applies if the expected arity of the function type `xarity` differs
            from the number of parameters in `mt`. Case (1) applies if `mt` is uncurried
            and its number of parameters equals `xarity`. In this case we can always infer
            the parameter types later from the callee even if parameter types could not be
            inferred from the expected type. Hence, we lose nothing by omitting parameter types
            in the eta expansion. On the other hand omitting these parameters keeps the possibility
            open that different parameters are inferred from the expected type, so we keep
            more options open.

            In each case, the result is an untyped tree, with `es` and `expr` as typed splices.

              ```
              F[V](x) ==> (x => F[X])
              ```

            Note: We allow eta expanding a method with a call by name parameter like

              def m(x: => T): T

            to a value of type (=> T) => T. This type cannot be written in source, since
            by-name types => T are not legal argument types.

            It would be simpler to not allow to eta expand by-name methods. That was the rule
            initially, but at some point, the rule was dropped. Enforcing the restriction again
            now would break existing code. Allowing by-name parameters in function types seems to
            be OK. After elimByName they are all converted to regular function types anyway.
            But see comment on the `ExprType` case in function `prune` in class `ConstraintHandling`.
        """
        from .untpd import *
        assert(not ctx.isAfterTyper or (ctx.phase `eq` ctx.base.inliningPhase), ctx.phase)
        defs = new mutable.ListBuffer[tpd.Tree]
        val lifted: Tree = TypedSplice(liftApp(defs, tree))

        isLastApplication =
            match mt.resultType:
            case (rt: MethodType): rt.isImplicitMethod
            case _: True

        val paramTypes: List[Tree] =
            if (isLastApplication and mt.paramInfos.length == xarity): mt.paramInfos.map(_ => TypeTree())
            else: mt.paramInfos.map(TypeTree)

        var paramFlag := SyntheticParam
        if (mt.isContextualMethod): paramFlag |= Given
        else if (mt.isImplicitMethod): paramFlag |= Implicit

        params =
            mt.paramNames.lazyZip(paramTypes).lazyZip(mt.paramInfos).map: (name, tpe, pinfo) =>
                erased = if pinfo.hasAnnotation(defn.ErasedParamAnnot): Erased else: EmptyFlags
                ValDef(name, tpe, EmptyTree).withFlags(paramFlag | erased).withSpan(tree.span.startPos)

        var ids: List[Tree] := mt.paramNames.map(name => Ident(name).withSpan(tree.span.startPos))
        if (mt.paramInfos.nonEmpty and mt.paramInfos.last.isRepeatedParam):
            ids := ids.init :+ repeated(ids.last)
        body = Apply(lifted, ids)
        if (mt.isContextualMethod): body.setApplyKind(ApplyKind.Using)

        fn =
            if (mt.isContextualMethod): new untpd.FunctionWithMods(params, body, Modifiers(Given))
            else if (mt.isImplicitMethod): new untpd.FunctionWithMods(params, body, Modifiers(Implicit))
            else: untpd.Function(params, body)

        if (defs.nonEmpty): untpd.Block(defs.toList `map` (untpd.TypedSplice(_)), fn) else: fn
