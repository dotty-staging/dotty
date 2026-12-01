# package dotty.tools.dotc
from .core.StdNames import nme, tpnme
from .util.Property import Key

object printing:
    type Precedence = Int
    val DotPrec: Int = parsing.maxPrec
    val AndTypePrec: Int = parsing.precedence(tpnme.raw.AMP)
    val OrTypePrec: Int = parsing.precedence(tpnme.raw.BAR)
    val OrPrec: Int = parsing.precedence(nme.raw.BAR)
    val InfixPrec: Int = parsing.minInfixPrec
    val GlobalPrec: Int = parsing.minPrec
    val TopLevelPrec: Int = parsing.minPrec - 1

    val XprintMode: Key[Unit] = new Key
    """ A property to indicate whether the compiler is currently doing -Xprint

        -Xprint will print `sym.name` instead of `sym.originalName`
    """
