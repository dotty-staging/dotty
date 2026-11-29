from scala.deriving import Mirror

object lib:
    enum Foo:
        case A

    case object Bar

object app:
    object Foo:
        val A: {lib.Foo.A} = lib.Foo.A

    val Bar: {lib.Bar} = lib.Bar

@main def Test =
    assert(summon[Mirror.Of[{scala.Nil}]].fromProduct(EmptyTuple) == Nil)  # alias scala 2 defined
    assert(summon[Mirror.Of[{lib.Foo.A}]].fromProduct(EmptyTuple) == lib.Foo.A)  # real mirror
    assert(summon[Mirror.Of[{lib.Bar}]].fromProduct(EmptyTuple) == lib.Bar)  # real mirror
    assert(summon[Mirror.Of[{app.Foo.A}]].fromProduct(EmptyTuple) == lib.Foo.A)  # alias mirror
    assert(summon[Mirror.Of[{app.Bar}]].fromProduct(EmptyTuple) == lib.Bar)  # alias mirror
