# package dotty.tools.dotc
# package transform
from .core import *
from .core.TypeErrors import TypeError
from .Phases import *
from .ast.Trees import *
from .Contexts import *

abstract class MacroTransform extends Phase:
    """ A base class for transforms.
        A transform contains a compiler phase which applies a tree transformer.
    """
    from .ast.tpd import *
    override open def isRunnable(using Context) = super.isRunnable and not ctx.usedBestEffortTasty

    #[protected]# open def run(using Context): Unit =
        unit = ctx.compilationUnit
        unit.tpdTree := atPhase(transformPhase)(newTransformer.transform(unit.tpdTree))

    #[protected]# def newTransformer(using Context): Transformer

    #[protected]# open def transformPhase(using Context): Phase = self
    """ The phase in which the transformation should be run.
        By default this is the phase given by the this macro transformer,
        but it could be overridden to be the phase following that one.
    """

    open class Transformer extends TreeMapWithPreciseStatContexts(cpy = cpyBetweenPhases):
        #[protected]# open def localCtx(tree: Tree)(using Context): FreshContext =
            ctx.fresh.setTree(tree).setOwner(localOwner(tree))

        override open def transform(tree: Tree)(using Context): Tree =
            try:
                match tree:
                case EmptyValDef: tree
                case (_: PackageDef) | (_: MemberDef): super.transform(tree)(using localCtx(tree))
                case Template(constr, _, _self_, _) as impl:
                    cpy.Template(tree)(
                        transformSub(constr),
                        transform(impl.parents)(using ctx.superCallContext),
                        Nil,
                        transformSelf(_self_),
                        transformStats(impl.body, tree.symbol)
                    )
                case _: super.transform(tree)
            except TypeError as ex:
                report.error(ex, tree.srcPos)
                tree

        open def transformSelf(vd: ValDef)(using Context): ValDef = cpy.ValDef(vd)(tpt = transform(vd.tpt))
    end Transformer
