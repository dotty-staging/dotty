#> using options -Ystop-after:parser

def f(x: Any) =
    match x:
    case (Foo: Bar): 1 # error
    case _: 2
