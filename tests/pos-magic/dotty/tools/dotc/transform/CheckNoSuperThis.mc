# package dotty.tools.dotc
# package transform
from .core import *
from .MegaPhase import MiniPhase
from .Contexts import *
from .Types import *
from .Symbols import *
from .SymDenotations import *
from .Flags import *
from .ast import *
from .Decorators import *

object CheckNoSuperThis:
    val name: String = "checkNoSuperThis"
    val description: String = "check that supercalls don't contain references to This"

open class CheckNoSuperThis extends MiniPhase:
    """ Checks that super and this calls do not pass `this` as (part of) an argument."""
    private val thisPhase: {self} = self
    from .tpd import *
    override open def phaseName: String = CheckNoSuperThis.name
    override open def description: String = CheckNoSuperThis.description
    override open def runsAfterGroupsOf: Set[String] = Set(Constructors.name)

    override open def transformDefDef(mdef: DefDef)(using Context): DefDef =
        if mdef.symbol.isClassConstructor:
            match mdef.rhs:
            case Block(stats, _):
                match splitAtSuper(stats):
                case (Apply(_, superArgs) :: _, _):
                    cls = mdef.symbol.owner

                    def fail(t: Tree) =
                        report.error(
                            em"super constructor cannot be passed a self reference {t} unless parameter is declared by-name",
                            t.srcPos
                        )

                    for arg in superArgs:
                        arg.foreachSubTree:
                            case (t: This) if t.symbol == cls: fail(t)
                            case (t: RefTree):
                                match t.tpe:
                                case TermRef(prefix, _) as tpe if (prefix == cls.thisType or cls.`is`(Module) and (prefix.termSymbol == cls.sourceModule or tpe.symbol == cls.sourceModule)) and not tpe.symbol.`is`(JavaStatic):
                                    fail(t)
                                case _: ()
                            case _: ()
                case _: ()
            case _: ()
        mdef
end CheckNoSuperThis
