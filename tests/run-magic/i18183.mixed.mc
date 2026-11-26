case class Foo(n: Int)

class OldBar(n: Int):
    witness val foo: Foo = new Foo(n)

class NewBar(n: Int):
    witness val foo: Foo = new Foo(n)

class OldInMethod:
    def wild(bar: OldBar): Unit =
        from .bar import *
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` summon[Foo])

    def named(bar: OldBar): Unit =
        from .bar import foo
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` summon[Foo])

    def namedWild(bar: OldBar, bar2: NewBar): Unit =
        from .bar import foo
        from .bar2 import *
        assert(bar.foo `eq` summon[Foo])

    def wildNamed(bar: OldBar, bar2: NewBar): Unit =
        from .bar2 import *
        from .bar import foo
        assert(bar.foo `eq` summon[Foo])

    def namedGivenWild(bar: OldBar, bar2: NewBar): Unit =
        from .bar import foo
        from .bar2 import *
        assert(bar.foo `eq` summon[Foo])

    def givenWildNamed(bar: OldBar, bar2: NewBar): Unit =
        from .bar2 import *
        from .bar import foo
        assert(bar.foo `eq` summon[Foo])

class OldInClassWild(bar: OldBar):
    from .bar import *
    witness val foo: Foo = new Foo(2)
    assert(foo `eq` summon[Foo])

class OldInClassNamed(bar: OldBar):
    from .bar import foo
    witness val foo: Foo = new Foo(2)
    assert(foo `eq` summon[Foo])

class NewInMethod:
    def givenWild(bar: NewBar): Unit =
        from .bar import *
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` summon[Foo])

    def wild(bar: NewBar): Unit =
        from .bar import *
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` summon[Foo])

    def givn(bar: NewBar): Unit =
        from .bar import *
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` summon[Foo])

    def givenFoo(bar: NewBar): Unit =
        from .bar import *
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` summon[Foo])

    def named(bar: NewBar): Unit =
        from .bar import foo
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` summon[Foo])

    def namedWild(bar: NewBar, bar2: OldBar): Unit =
        from .bar import foo
        from .bar2 import *
        assert(bar.foo `eq` summon[Foo])

    def wildNamed(bar: NewBar, bar2: OldBar): Unit =
        from .bar2 import *
        from .bar import foo
        assert(bar.foo `eq` summon[Foo])

class NewInClassGivenWild(bar: NewBar):
    from .bar import *
    witness val foo: Foo = new Foo(2)
    assert(foo `eq` summon[Foo])

class NewInClassWild(bar: NewBar):
    from .bar import *
    witness val foo: Foo = new Foo(2)
    assert(foo `eq` summon[Foo])

class NewInClassGiven(bar: NewBar):
    from .bar import *
    witness val foo: Foo = new Foo(2)
    assert(foo `eq` summon[Foo])

class NewInClassGivenFoo(bar: NewBar):
    from .bar import *
    witness val foo: Foo = new Foo(2)
    assert(foo `eq` summon[Foo])

class NewInClassNamed(bar: NewBar):
    from .bar import foo
    witness val foo: Foo = new Foo(2)
    assert(foo `eq` summon[Foo])

object Test:
    def main(args: Array[String]): Unit =
        oldBar = new OldBar(1)
        newBar = new NewBar(1)
        oldBar2 = new OldBar(2)
        newBar2 = new NewBar(2)
        (new OldInMethod).wild(oldBar)  # was: error
        (new OldInMethod).named(oldBar)  # was: error
        (new OldInMethod).namedWild(oldBar, newBar2)
        (new OldInMethod).wildNamed(oldBar, newBar2)
        (new OldInMethod).namedGivenWild(oldBar, newBar2)  # was: error
        (new OldInMethod).givenWildNamed(oldBar, newBar2)
        new OldInClassWild(oldBar)  # was: error
        new OldInClassNamed(oldBar)  # was: error
        (new NewInMethod).wild(newBar)
        (new NewInMethod).givenWild(newBar)  # was: error
        (new NewInMethod).givn(newBar)  # was: error
        (new NewInMethod).givenFoo(newBar)  # was: error
        (new NewInMethod).named(newBar)  # was: error
        (new NewInMethod).namedWild(newBar, oldBar2)  # was: error
        (new NewInMethod).wildNamed(newBar, oldBar2)
        new NewInClassWild(newBar)
        new NewInClassGivenWild(newBar)  # was: error
        new NewInClassGiven(newBar)  # was: error
        new NewInClassGivenFoo(newBar)  # was: error
        new NewInClassNamed(newBar)  # was: error
