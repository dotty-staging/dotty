class MultiApply extends (Int => Int), ((Int, Int) => Int):
    def apply(x: Int): Int = x + x
    def apply(x: Int, y: Int): Int = x * y

@main def Test =
    fun = new MultiApply
    assert(fun(2) == 4)
    assert(fun(2, 3) == 6)
