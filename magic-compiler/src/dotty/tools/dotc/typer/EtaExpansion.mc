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
