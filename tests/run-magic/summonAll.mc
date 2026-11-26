from .compiletime import summonAll

@main def Test =
    witness val given_Int: Int = 10
    witness val given_String: String = "foo"
    witness val given_Double: Double = 1.2
    println(summonAll[Int *: String *: Double *: EmptyTuple])
