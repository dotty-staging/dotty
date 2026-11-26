#> using options -Ystop-after:parser

def m =
    val x: Int # error
    var y: Int # error
    def f: Int # error
    extension (x: Int):
        def g: Int # error
    1

type T^[A] = A # error

val z = a foo_+ b # error
