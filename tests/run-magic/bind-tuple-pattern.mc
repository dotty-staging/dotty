from .annotation import experimental
def getNamedTuple: (x: Int, y: String) = (x = 42, y = "Hello")

@main def Test =
    match getNamedTuple:
    case (x, y): assert(x == 42 and y == "Hello")
    match getNamedTuple:
    case (x = a, y = b) as t:
        # t binds to a named tuple pattern
        # t: (x: Int, y: String)
        assert(a == t.x and b == t.y)
    match getNamedTuple:
    case (a, b) as t:
        # t binds to a regular tuple pattern
        # t: (Int, String)
        assert(t._1 == a and t._2 == b)
