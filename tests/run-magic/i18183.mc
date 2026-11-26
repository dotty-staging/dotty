case class Foo(n: Int)

class Bar(n: Int):
    witness val foo: Foo = new Foo(n)

class InMethod:
    def wild(bar: Bar): Unit =
        from .bar import *
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` implicitly[Foo])

    def named(bar: Bar): Unit =
        from .bar import foo
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` implicitly[Foo])

    def namedWild(bar: Bar, bar2: Bar): Unit =
        from .bar import foo
        from .bar2 import *
        assert(bar.foo `eq` implicitly[Foo])

    def wildNamed(bar: Bar, bar2: Bar): Unit =
        from .bar2 import *
        from .bar import foo
        assert(bar.foo `eq` implicitly[Foo])

class InClassWild(bar: Bar):
    from .bar import *
    witness val foo: Foo = new Foo(2)
    assert(foo `eq` implicitly[Foo])

class InClassNamed(bar: Bar):
    from .bar import foo
    witness val foo: Foo = new Foo(2)
    assert(foo `eq` implicitly[Foo])

object Test:
    def main(args: Array[String]): Unit =
        bar = new Bar(1)
        bar2 = new Bar(2)
        (new InMethod).wild(bar)  # was: error
        (new InMethod).named(bar)  # was: error
        (new InMethod).namedWild(bar, bar2)  # was: error
        (new InMethod).wildNamed(bar, bar2)
        new InClassWild(bar)  # was: error
        new InClassNamed(bar)  # was: error
