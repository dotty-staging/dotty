object A:
    def unapply(s: String): String *: EmptyTuple = Tuple1(s)

object B:
    def unapply(s: String): String *: Int *: EmptyTuple = Tuple2(s, 10)

@main def Test =
    match "hello":
    case A(x): println(x)
    match "hello":
    case B(x, y): println(s"{x} and {y}")
