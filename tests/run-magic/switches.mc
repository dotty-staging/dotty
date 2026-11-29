from .annotation import switch

object Test extends App:
    val x = 3
    inline val Y = 3

    val x1 =
        match x:
        case 0: 0
        case 1: 1
        case 2: 2
        case Y: 3

    val x2 =
        match (x: @switch):
        case 0: 0
        case 1 | 2: 2
        case Y: 3
        case _: 4

    val x3 =
        match x:
        case 48 if x > 0: 0  # "0"
        case 49: 1  # "1"
        case 50: 2  # "2"
        case 51: 3  # "3"
        case x: 4

    assert(x1 == 3)
    assert(x2 == 3)
    assert(x3 == 4)
