object O:
    def foo[T](t: T) = 0
    def foo(s: String)(using i: DummyImplicit = None) = 1

object Test extends App:
    assert(O.foo("") == 1)
