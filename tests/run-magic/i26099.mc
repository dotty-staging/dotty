object types:
    opaque type TupleGiven[T <: Tuple] <: T = T

    object TupleGiven:
        witness val emptyTuple: TupleGiven[EmptyTuple] = EmptyTuple
        witness def tupleN[H, T <: Tuple](using h: H, t: TupleGiven[T]): TupleGiven[H *: T] = h *: t

witness val i: Int = 1
witness val s: String = "s"
val t = summon[types.TupleGiven[(Int, String)]]

@main def Test =
    assert(t._1 == 1)
    assert(t._2 == "s")
    assert((t: (Int, String))._1 == 1)
