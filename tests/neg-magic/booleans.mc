def f(x: Int) =
    val y = not x   # error

    x or (y and 1)  # error # error

    x is x // ok
