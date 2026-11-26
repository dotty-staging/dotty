@main def Test: Unit =
    xs = (1, 2).toList
    a1 = xs.toArray
    println((1, 2).toList.toArray)
    a2 = (1, 2).toList.toArray
