# package dotty.tools.dotc
# package ast
from .Trees import *
from .core.Contexts import *
from .core.ContextOps import enter
from .core.Flags import *
from .core.Symbols import *
from .core.TypeErrors import TypeError

open class TreeMapWithImplicits extends tpd.TreeMapWithPreciseStatContexts:
    """ A TreeMap that maintains the necessary infrastructure to support
        contextual implicit searches (type-scope implicits are supported anyway).

        This incudes implicits defined in scope as well as imported implicits.
    """
    from .tpd import cpy as _, *
    open def transformSelf(vd: ValDef)(using Context): ValDef = cpy.ValDef(vd)(tpt = transform(vd.tpt))

    private def nestedScopeCtx(defs: List[Tree])(using Context): Context =
        nestedCtx = ctx.fresh.setNewScope
        defs.foreach:
            case (d: DefTree) if d.symbol.isOneOf(GivenOrImplicitVal): nestedCtx.enter(d.symbol)
            case _: ()
        nestedCtx

    private def patternScopeCtx(pattern: Tree)(using Context): Context =
        nestedCtx = ctx.fresh.setNewScope
        pattern.foreachSubTree:
            case (d: DefTree) if d.symbol.isOneOf(GivenOrImplicitVal): nestedCtx.enter(d.symbol)
            case _: ()
        nestedCtx

    override open def transform(tree: Tree)(using Context): Tree =
        try:
            match tree:
            case Block(stats, expr): super.transform(tree)(using nestedScopeCtx(stats))
            case (tree: DefDef):
                inContext(localCtx(tree)):
                    cpy.DefDef(tree)(
                        tree.name,
                        transformParamss(tree.paramss),
                        transform(tree.tpt),
                        transform(tree.rhs)(using nestedScopeCtx(tree.paramss.flatten))
                    )
            case Template(constr, _, _self_, _) as impl:
                cpy.Template(tree)(
                    transformSub(constr),
                    transform(impl.parents)(using ctx.superCallContext),
                    Nil,
                    transformSelf(_self_),
                    transformStats(impl.body, tree.symbol)
                )
            case (tree: CaseDef):
                patCtx = patternScopeCtx(tree.pat)(using ctx)
                cpy.CaseDef(tree)(
                    transform(tree.pat),
                    transform(tree.guard)(using patCtx),
                    transform(tree.body)(using patCtx)
                )
            case _: super.transform(tree)
        except TypeError as ex:
            report.error(ex, tree.srcPos)
            tree
