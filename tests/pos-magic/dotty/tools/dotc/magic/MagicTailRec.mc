# package dotty.tools
# package dotc
# package magic
from .core import *
from .Contexts import *
from .Flags import *
from .Symbols import *
from .ast.tpd import *
from .transform import TailRec

open class MagicTailRec extends TailRec:
    """ `TailRec` for programs that may contain Magic code. Magic has no `final`
        modifier, but a method of a Magic class that is neither `open` nor abstract
        can only be overridden in its own compilation unit. Such a method cannot be
        overridden if no class of that unit overrides it.
    """
    private var classesUnit: CompilationUnit | Null := None
    """ The compilation unit whose classes are cached in `unitClasses`"""

    private var unitClasses: List[Symbol] := Nil
    """ The classes defined in `classesUnit`"""

    private def classesOfUnit(using Context): List[Symbol] =
        """ The classes defined in the current compilation unit"""
        if classesUnit `ne` ctx.compilationUnit:
            buf = List.newBuilder[Symbol]
            ctx.compilationUnit.tpdTree.foreachSubTree:
                case (tdef: TypeDef) if tdef.isClassDef: buf += tdef.symbol
                case _: ()
            unitClasses := buf.result()
            classesUnit := ctx.compilationUnit
        unitClasses

    override #[protected]# open def isNotOverridden(method: Symbol)(using Context): Boolean =
        super.isNotOverridden(method)
        or:
            owner = method.owner
            owner.isClass and owner.`is`(Magic) and method.isEffectivelySealed
            and not classesOfUnit.exists(cls => (cls `ne` owner) and cls.derivesFrom(owner) and method.overridingSymbol(cls.asClass).exists)
end MagicTailRec
