from .language.experimental import multiSpreads
def use[T](xs: *T) = println(xs)
def useInt(xs: *Int) = ???

@main def Test() =
    val arr: Array[Int] = Array(1, 2, 3, 4, 5, 6)
    lst = List(1, 2, 3, 4, 5, 6)
    match lst:
    case List(1, *xs, 2, 3, 4, 5, 6): assert(xs.isEmpty)
    match lst:
    case List(1, 2, *xs, 6): println(xs)
    match arr:
    case Array(1, 2, *xs, 7): assert(False)
    case Array(1, 2, 3, *xs): println(xs)
    match arr:
    case Array(*xs, 1, 2): assert(False)
    case Array(*xs, 4, 5, 6): println(xs)
    match arr:
    case Array(1, 2, *xs): println(xs)
    match lst:
    case List(1, 2, 3, 4, 5, 6, *xs): assert(xs.isEmpty)
    match lst:
    case Seq(*xs, 1, 2, 3, 4, 5, 6): assert(xs.isEmpty)
