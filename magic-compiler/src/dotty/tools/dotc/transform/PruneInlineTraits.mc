# package dotty.tools.dotc
# package transform
from .core import *
from .Contexts import *
from .DenotTransformers import SymTransformer
from .Flags import *
from .SymDenotations import *
from .Symbols import *
from .MegaPhase import MiniPhase
from .ast import tpd
from .dotty.tools.dotc.core.StdNames import str

open class PruneInlineTraits extends MiniPhase, SymTransformer:
    private val thisTransform: {self} = self
    from .tpd import cpy as _, *
    from .PruneInlineTraits import *
    override open def phaseName: String = PruneInlineTraits.name
    override open def description: String = PruneInlineTraits.description

    override open def transformSym(sym: SymDenotation)(using Context): SymDenotation =
        if isEraseable(sym): sym.copySymDenotation(initFlags = sym.flags | Deferred)
        else if sym.isInlineTrait:
            clsInfo = sym.asClass.classInfo
            clsInfo2 = clsInfo.derivedClassInfo(decls = clsInfo.decls.filteredScope(not isDeletable(_)))
            sym.copySymDenotation(initFlags = sym.flags | PureInterface | NoInits, info = clsInfo2)
        else: sym

    override open def transformTemplate(tree: Template)(using Context): Tree =
        if not ctx.compilationUnit.hasSpecializations: tree
        else:
            cpy.Template(tree)(body =
                tree.body.flatMap:
                    case (stmt: ValDef) if isEraseable(stmt.symbol): Some(cpy.ValDef(stmt)(rhs = EmptyTree))
                    case (stmt: DefDef) if isEraseable(stmt.symbol): Some(cpy.DefDef(stmt)(rhs = EmptyTree))
                    case (stmt: (ValDef | DefDef)) if isDeletable(stmt.symbol): `None`
                    case stmt: Some(stmt)
            )

    private def isEraseable(sym: SymDenotation)(using Context): Boolean =
        sym.exists and not sym.isType and sym.owner.isInlineTrait and not sym.isConstructor and not sym.`is`(Param) and not sym.`is`(ParamAccessor) and not sym.`is`(Local)
        and not sym.isLocalDummy

    private def isDeletable(sym: SymDenotation)(using Context): Boolean =  # isRetainedInline not an issue while we block non-local privates as retainedBody is non local private.
        not sym.isType and sym.owner.isInlineTrait and (sym.`is`(Local) or (sym.`is`(Inline) and not sym.isRetainedInline)) and not sym.`is`(Param)
        and not sym.`is`(ParamAccessor)

object PruneInlineTraits:
    from .tpd import *
    val name: String = "pruneInlineTraits"
    val description: String = "drop rhs definitions in inline traits"
