class C(val x: Int)

trait D:
    type T
    def trans(other: T): T

def f(x: Int)(using c: C)(y: Int) = x + c.x + y
def g(x: Int)(using d: D)(y: d.T): d.T = d.trans(y)

@main def Test =
    witness object given_C extends C(1)
    x = f
    assert(x(2)(3) == 6)

    witness object given_D extends D:
        type T = Int
        def trans(other: T) = 2 * other

    y = g
    assert(y(2)(3) == 6)
