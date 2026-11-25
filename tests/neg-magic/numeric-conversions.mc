def f(x: Int) =
    val y: Double = x # ok
    val z: BigInt = x  # ok
    val _: BigDecimal = x   # ok

    val x: Int = y # error
