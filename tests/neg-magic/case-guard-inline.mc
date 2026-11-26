#> using options -Ystop-after:parser

def f(x: Int) =
    match x:
    case z if inline match z: # error
        case 1: 1
