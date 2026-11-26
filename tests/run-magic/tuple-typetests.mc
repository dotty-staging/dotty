object Test extends App:
    def nonEmpty(x: Any) =
        match x:
        case (_: (h *: t)): True
        case (_: EmptyTuple): False

    println(nonEmpty(Tuple()))
    println(nonEmpty(1, 2, 3))
