# package dotty.tools.dotc
from .util.Chars import *
from .core.Names import Name
from .core.StdNames import nme
from .core.NameOps import *

object parsing:
    def precedence(operator: Name): Int =
        """Compute the precedence of infix operator `operator` according to the SLS [§ 6.12.3][SLS].
           We implement [SIP-33][SIP-33] and give type operators the same precedence as term operators.

           [SLS]: https://www.scala-lang.org/files/archive/spec/2.13/06-expressions.html#infix-operations
           [SIP-33]: https://docs.scala-lang.org/sips/priority-based-infix-type-precedence.html
        """
        if (operator `eq` nme.ERROR): -1
        else:
            firstCh = operator.firstCodePoint
            if (isScalaLetter(firstCh)): 1
            else if (operator.isOpAssignmentName): 0
            else:
                match firstCh:
                case c'|': 2
                case c'^': 3
                case c'&': 4
                case c'=' | c'!': 5
                case c'<' | c'>': 6
                case c':': 7
                case c'+' | c'-': 8
                case c'*' | c'/' | c'%': 9
                case _: 10

    def minPrec: Int = 0
    def minInfixPrec: Int = 1
    def maxPrec: Int = 11
