case class Foo(n: Int)

class Bar(n: Int):
    witness val foo: Foo = new Foo(n)

class InMethod:
    def wild(bar: Bar): Unit =
        from .bar import *
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` summon[Foo])

    def givenWild(bar: Bar): Unit =
        from .bar import *
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` summon[Foo])

    def givn(bar: Bar): Unit =
        from .bar import *
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` summon[Foo])

    def givenFoo(bar: Bar): Unit =
        from .bar import *
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` summon[Foo])

    def named(bar: Bar): Unit =
        from .bar import foo
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` summon[Foo])

    def namedGivenWild(bar: Bar, bar2: Bar): Unit =
        from .bar import foo
        from .bar2 import *
        assert(bar.foo `eq` summon[Foo])

    def givenWildNamed(bar: Bar, bar2: Bar): Unit =
        from .bar2 import *
        from .bar import foo
        assert(bar.foo `eq` summon[Foo])

    def namedWild(bar: Bar, bar2: Bar): Unit =
        from .bar import foo
        from .bar2 import *
        assert(bar.foo `eq` summon[Foo])

    def wildNamed(bar: Bar, bar2: Bar): Unit =
        from .bar2 import *
        from .bar import foo
        assert(bar.foo `eq` summon[Foo])

class InClassWild(bar: Bar):
    from .bar import *
    witness val foo: Foo = new Foo(2)
    assert(foo `eq` summon[Foo])

class InClassGivenWild(bar: Bar):
    from .bar import *
    witness val foo: Foo = new Foo(2)
    assert(foo `eq` summon[Foo])

class InClassGiven(bar: Bar):
    from .bar import *
    witness val foo: Foo = new Foo(2)
    assert(foo `eq` summon[Foo])

class InClassGivenFoo(bar: Bar):
    from .bar import *
    witness val foo: Foo = new Foo(2)
    assert(foo `eq` summon[Foo])

class InClassNamed(bar: Bar):
    from .bar import foo
    witness val foo: Foo = new Foo(2)
    assert(foo `eq` summon[Foo])

object Test:
    def main(args: Array[String]): Unit =
        bar = new Bar(1)
        bar2 = new Bar(2)
        (new InMethod).wild(bar)
        (new InMethod).givenWild(bar)  # was: error
        (new InMethod).givn(bar)  # was: error
        (new InMethod).givenFoo(bar)  # was: error
        (new InMethod).named(bar)  # was: error
        (new InMethod).namedWild(bar, bar2)
        (new InMethod).wildNamed(bar, bar2)
        (new InMethod).namedGivenWild(bar, bar2)  # was: error
        (new InMethod).givenWildNamed(bar, bar2)
        new InClassWild(bar)
        new InClassGivenWild(bar)  # was: error
        new InClassGiven(bar)  # was: error
        new InClassGivenFoo(bar)  # was: error
        new InClassNamed(bar)  # was: error
