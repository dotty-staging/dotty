#> using options -language:experimental.inlineTraits
inline trait A(i: Int):
    val x = i
    val y = i

class B(i: Int) extends A(i)

@main def Test =
    var c := 0
    for _ in 0 `until` 3:
        new B(local:
            for i in 0 `to` c: println(i)
            c += 1
            c
        )
