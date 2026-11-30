class D extends C(1, 2):
    override def f(x: Int) = x + 2       # ok
    override def g() = ()                # error
    override val v = 3                   # error
    override val w = 4                   # ok
    override lazy val lv = 5             # error
    override lazy val lw = 6             # ok

class D1(override val p: Int) extends C(p, 2)   # error
class D2(override val q: Int) extends C(1, q)   # ok

class E extends T:
    override def t = 2                   # error
    override def u = 3                   # ok
    def abs = 0                          # ok
    override val tv = 2                  # error
    override val tw = 3                  # ok
    val absv = 4                         # ok

class B2 extends B:
    override def f(x: Int) = x + 4       # error

class B3 extends B1:
    override def f(x: Int) = x + 4       # ok

object O extends C(1, 2):
    override def g() = ()                # error

def local =
    new C(1, 2):
        override def g() = ()            # error

# Overrides in the same file need no `open`
open class S:
    def s = 1
    val sv = 1

class S1 extends S:
    override def s = 2                   # ok
    override val sv = 2                  # ok
