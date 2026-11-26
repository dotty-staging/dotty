@main def Test =
    assert((0x7FFFFFFF: Float) == (2.14748365E9: Float))
    assert((0x7FFFFFFF: Double) == 2.147483647E9)
