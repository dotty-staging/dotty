case class Foo()

object Test:
    def main(args: Array[String]): Unit =
        assert(Foo.unapply(Foo()) == True)
        # unapply generate by scalac are `_ != null`,
        # dotty returns true in all cases
        assert(Foo.unapply(None) == True)
        match Foo():
        case Foo(): ()
        case _: ???
        match Foo():
        case (_: Foo): ()
        case _: ???
        match (Foo(): Any):
        case Foo(): ()
        case _: ???
