# package dotty.tools.dotc
# package transform
from .core import *
from .DenotTransformers import SymTransformer
from .Contexts import *
from .Flags import *
from .SymDenotations import SymDenotation
from .collection import mutable
from .MegaPhase import MiniPhase
from .util import Store
from scala.compiletime import uninitialized

open class Flatten extends MiniPhase, SymTransformer:
    """ Lift nested classes to toplevel"""
    from .ast.tpd import *
    override open def phaseName: String = Flatten.name
    override open def description: String = Flatten.description
    # private[this] and protected[this] modifiers must be dropped
    # before classes are lifted. Getters drop these modifiers.
    override open def runsAfter: Set[String] = Set(Getters.name)
    override open def changesMembers: Boolean = True  # the phase removes inner classes
    private var LiftedDefs: Store.Location[mutable.ListBuffer[Tree] | Null] := uninitialized
    private def liftedDefs(using Context) = ctx.store(LiftedDefs)

    override open def initContext(ctx: FreshContext): Unit =
        LiftedDefs := ctx.addLocation[mutable.ListBuffer[Tree] | Null](None)

    open def transformSym(ref: SymDenotation)(using Context): SymDenotation =
        if (ref.isClass and not ref.`is`(Package) and not ref.owner.`is`(Package)):
            ref.copySymDenotation(name = ref.flatName, owner = ref.enclosingPackageClass)
        else: ref

    override open def prepareForPackageDef(tree: PackageDef)(using Context): FreshContext =
        ctx.fresh.updateStore(LiftedDefs, new mutable.ListBuffer[Tree])

    private def liftIfNested(tree: Tree)(using Context) =
        if (ctx.owner.`is`(Package)): tree
        else:
            transformFollowing(tree).foreachInThicket(t => liftedDefs.nn += t)
            EmptyTree

    override open def transformStats(stats: List[Tree])(using Context): List[Tree] =
        if ctx.owner.`is`(Package):
            defs = liftedDefs
            if defs != None:
                liftedStats = stats ++ defs
                defs.clear()
                liftedStats
            else: stats
        else: stats

    override open def transformTypeDef(tree: TypeDef)(using Context): Tree = liftIfNested(tree)

object Flatten:
    val name: String = "flatten"
    val description: String = "lift all inner classes to package scope"
