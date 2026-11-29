@main def Test: Unit =
    val n: Long = (0xffffffff: Int)
    assert(n == (-1: Long))
