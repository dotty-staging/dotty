# License header
# second line

# package foo.bar
from scala.collection import mutable  # for buffers

#[ A block comment
 * spanning lines
]#
open class C(x: Int #[ the x ]#, y: Int):  # C's body
    # before f
    open def f = x + 1  # trailing f

    open def g(z: Int): Int =
        """ Doc of g"""
        # inside g
        a = z * 2  # double
        a + 1
        # end of g's block

    open def h(n: Int) =
        match n:
        # first case
        case 0: "zero"  # zero
        # second case
        case _: "other"

    # [bracket] comment
    open val v = 1  #[ inline block ]#
    # end of C
# after C

object O:
    def k = 1  # one
    def m(a: Int, #[ the a ]# b: Int) = a + b  # the b
    def n = m(1 #[ one ]#, 2)
    def t = #[ a string ]# "first\nsecond"
# trailing in O

# end of file
