object O:
    val _ = 1
    val _ = 2
    val _ = 3
    val _ = 4
    def x = 2

@main def Test =
    assert(O.x == 2)
    val _ = 1
    val _ = 2
    val _ = 3
    val _ = 4
