#> using options -Ystop-after:parser

def f() =
    1 := 2          # error
    (a, b) += 1     # ok
    g(1)
