def atPhase[T](p: Int)(op: => T): T = op

def g(x: Any) =
    match x:
    case (x: String) if:
        atPhase(1):
            val y = x.length
            y > 0
    :
        println(x)
        x
    case (x: Int) if:
        val y = x + 1
        y > 2
    : x
    case _: 0
