object Foo:
    override def equals(that: Any) =
        match that:
        case (_: {self}): True
        case _: False

@main def Test =
    println(Foo.equals(Foo))
    println:
        Foo.equals:
            new AnyRef:
                pass
    println(Foo.equals(0))
