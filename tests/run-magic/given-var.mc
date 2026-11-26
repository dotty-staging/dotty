# Demonstrates that monomorphic givens are cached
object a:
    private var x := 1
    witness val given_Int: Int = x
    def init(x: Int) = self.x := x
    def cur = summon[Int]

@main def Test =
    a.init(1)
    assert(a.cur == 1)
    a.init(2)
    assert(a.cur == 1)
