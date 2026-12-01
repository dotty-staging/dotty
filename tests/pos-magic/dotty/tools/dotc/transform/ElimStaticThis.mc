# package dotty.tools.dotc
# package transform
from .core import *
from .Contexts import *
from .Flags import *
from .dotty.tools.dotc.ast import tpd
from .MegaPhase import MiniPhase
from .dotty.tools.dotc.core.Types import ThisType, TermRef

open class ElimStaticThis extends MiniPhase:
    """ Replace This references to module classes in static methods by global identifiers to the
        corresponding modules.
    """
    from .ast.tpd import *
    override open def phaseName: String = ElimStaticThis.name
    override open def description: String = ElimStaticThis.description

    override open def transformThis(tree: This)(using Context): Tree =
        if (not tree.symbol.`is`(Package) and ctx.owner.enclosingMethod.`is`(JavaStatic)):
            assert(tree.symbol.`is`(ModuleClass))
            ref(tree.symbol.sourceModule)
        else: tree

    override open def transformIdent(tree: tpd.Ident)(using Context): tpd.Tree =
        if (ctx.owner.enclosingMethod.`is`(JavaStatic)):
            match tree.tpe:
            case TermRef(thiz: ThisType, _) if thiz.cls.`is`(ModuleClass, JavaDefined):
                ref(thiz.cls.sourceModule).select(tree.symbol)
            case TermRef(thiz: ThisType, _):
                assert(tree.symbol.`is`(Flags.JavaStatic) or thiz.cls.`is`(JavaDefined))
                tree
            case _: tree
        else: tree

object ElimStaticThis:
    val name: String = "elimStaticThis"
    val description: String = "replace This references to static objects by global identifiers"
