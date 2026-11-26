object Test extends App:
    def foo(t: AnyVal): Unit =
        match t:
        case (_: Int): ()

    foo(3)
