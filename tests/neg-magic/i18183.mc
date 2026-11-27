# Unlike in Scala, a definition does not shadow a named import of the same
# name in the same scope. The two are ambiguous. Extracted from tests/run/i18183.scala.

case class Foo(n: Int)

class Bar(n: Int):
    witness val foo: Foo = new Foo(n)

class InMethod:
    def wild(bar: Bar): Unit =
        from .bar import *
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` summon[Foo]) # ok, a definition is more explicit than a wildcard import

    def named(bar: Bar): Unit =
        from .bar import foo
        witness val foo: Foo = new Foo(2)
        assert(foo `eq` summon[Foo]) # error

class InClassNamed(bar: Bar):
    from .bar import foo
    witness val foo: Foo = new Foo(2)
    assert(foo `eq` summon[Foo]) # error
