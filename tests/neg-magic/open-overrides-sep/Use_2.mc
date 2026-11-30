from .C_1 import C

class D extends C:
    override def f(x: Int) = x + 2       # ok
    override def g() = ()                # error
    override val v = 3                   # error
    override val w = 4                   # ok
