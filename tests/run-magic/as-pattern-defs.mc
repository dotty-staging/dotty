# Variables bound with `as` in pattern definitions are defined

val (a as Up, b) = (1, 2)
val (_ as C, d) = (3, 4)

@main def Test =
    assert(a == 1 and Up == 1 and b == 2)
    assert(C == 3 and d == 4)
    val (e, _ as F) = (5, 6)
    assert(e == 5 and F == 6)
    val Some((x as X, _) as p) = Some((7, 8))
    assert(x == 7 and X == 7 and p == (7, 8))
