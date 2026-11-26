#> using options -language:experimental.inlineTraits
inline trait A:
    val x: Int = 1

class B extends A:
    override val x = 2

@main def Test =
    b = B()
    println(b.x)
