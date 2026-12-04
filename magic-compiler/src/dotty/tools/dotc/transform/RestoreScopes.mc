# package dotty.tools.dotc
# package transform
from .core import *
from .DenotTransformers import IdentityDenotTransformer
from .Contexts import *
from .Symbols import *
from .Scopes import *
from .MegaPhase import MiniPhase

open class RestoreScopes extends MiniPhase, IdentityDenotTransformer:
    """ The preceding lambda lift and flatten phases move symbols to different scopes
        and rename them. This miniphase cleans up afterwards and makes sure that all
        class scopes contain the symbols defined in them.
    """
    private val thisPhase: {self} = self
    from .ast.tpd import *
    override open def phaseName: String = RestoreScopes.name
    override open def description: String = RestoreScopes.description
    override open def changesMembers: Boolean = True  # the phase affects scopes, applying tree transformations of previous phases

    #[ Note: We need to wait until we see a package definition because
     * DropEmptyConstructors changes template members when analyzing the
     * enclosing package definitions. So by the time RestoreScopes gets to
     * see a typedef or template, it still might be changed by DropEmptyConstructors.
    ]#
    override open def transformPackageDef(pdef: PackageDef)(using Context): PackageDef =
        pdef.stats.foreach(restoreScope)
        pdef

    private def restoreScope(tree: Tree)(using Context) =
        match tree:
        case TypeDef(_, impl: Template):
            restoredDecls = newScope
            for stat in impl.constr :: impl.body:
                if (stat.isInstanceOf[MemberDef] and stat.symbol.exists): restoredDecls.enter(stat.symbol)
            # Enter class in enclosing package scope, in case it was an inner class before flatten.
            # For top-level classes this does nothing.
            cls = tree.symbol.asClass
            pkg = cls.owner.asClass
            pkg.enter(cls)
            tree.symbol.copySymDenotation(info = cls.classInfo.derivedClassInfo(decls = restoredDecls: Scope)).installAfter:
                thisPhase
            tree
        case tree: tree

object RestoreScopes:
    val name: String = "restoreScopes"
    val description: String = "repair rendered invalid scopes"
