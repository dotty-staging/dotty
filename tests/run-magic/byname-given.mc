@main def Test =
    var x: Int := 0
    witness def given_Int: Int = x
    assert(summon[Int] == 0)
    x += 1
    assert(summon[Int] == 1)
