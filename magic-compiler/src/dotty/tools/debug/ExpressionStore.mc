# package dotty.tools.debug
from .dotty.tools.dotc.ast.tpd import *
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc.core.Names import *
from .dotty.tools.dotc.core.Flags import *
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core import SymUtils

private class ExpressionStore:
    var symbol: TermSymbol | Null := None
    # To resolve captured variables, we store:
    # - All classes in the chain of owners of the expression
    # - The first local method enclosing the expression
    var classOwners: Seq[ClassSymbol] := Seq.empty
    var capturingMethod: Option[TermSymbol] := `None`

    def store(exprSym: Symbol)(using Context): Unit =
        symbol := exprSym.asTerm
        classOwners :=
            exprSym.ownersIterator.collect:
                case (cls: ClassSymbol): cls
            .toSeq
        capturingMethod :=  # the first local class or method
            exprSym.ownersIterator.find(sym => (sym.isClass or sym.`is`(Method)) and sym.enclosure.`is`(Method)).collect:
                case sym if sym.`is`(Method): sym.asTerm  # if it is a method
