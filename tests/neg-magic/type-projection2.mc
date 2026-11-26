#> using options -Ystop-after:parser


type Bad2 =
    match A:
    case (x: (_ <: String: A).B): C # error # error

