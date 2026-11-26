@main def Test: Unit =
    val tup0: Tuple = Tuple()
    val tup1: Tuple = 1 *: Tuple()
    val tup2: Tuple = 1 *: 2 *: Tuple()
    match tup0:
    case head *: tail: assert(False)
    case Tuple(): ()  # ok
    match tup1:
    case Tuple(): assert(False)
    case (x): ()  # ok
    match tup2:
    case Tuple(): assert(False)
    case (1, 2): ()  # ok
