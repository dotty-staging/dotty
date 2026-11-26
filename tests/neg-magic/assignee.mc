#> using options -Ystop-after:parser

def f(x: Int) =
    -x := 1 # error
    _ := 1 # error
    x? := 1 # error
    x := 1
    a.b := 1
    a(1) := 2
