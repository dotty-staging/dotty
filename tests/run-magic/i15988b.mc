from scala.compiletime import summonAll

@main def Test: Unit =
    assert(summonAll[EmptyTuple] == EmptyTuple)
    assert(summonAll[({5}, {5}, {5})] == (5, 5, 5))
    assert:
        summonAll[({5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5}, {5})] == (5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5)

witness val given_ : {5} = 5
