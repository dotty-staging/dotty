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

abstract class Lifter:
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
