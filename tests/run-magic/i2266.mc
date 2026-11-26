object Test extends App:
    lazy val x: {True} =
        println("X")
        True

    println(x)

    object Inner:
        println("Y")  # not printed
        inline val y = 1

    println(Inner.y)
    inline val MV = Int.MaxValue
