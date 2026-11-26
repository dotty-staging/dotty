#> using options -language:experimental.inlineTraits
inline trait A:
    var x := 1

class B extends A:
    def f =
        old = x
        x += 1
        old

@main def Test =
    b = B()
    println(b.f)
    println(b.f)
    println(b.f)
    println(b.f)
