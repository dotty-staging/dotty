# A whole number literal that does not fit in an Int is a Long

@main def Test: Unit =
    val a = 4294967296
    val b: Long = a
    assert(b == 4294967296)
    val c: Any = -4294967296
    assert(c.isInstanceOf[Long])
    val d: Any = 2147483647
    assert(d.isInstanceOf[Int])
    val e = 0xFFFFFFFF00000001
    assert(e == -4294967295)
