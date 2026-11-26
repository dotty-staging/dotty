inline def failme1() = compiletime.error("fail")
transparent inline def failme2() = compiletime.error("fail")

@main def Test: Unit =
    assert(not compiletime.testing.typeChecks("failme1()"))
    assert(not compiletime.testing.typeChecks("failme2()"))
    assert(not compiletime.testing.typeChecks("a b c"))
    assert(not compiletime.testing.typeChecks("true: Int"))
