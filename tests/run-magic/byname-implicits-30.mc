object Test:
    class Foo(val bar: Bar)

    class Bar(baz0: => Baz):
        lazy val baz = baz0

    class Baz(val foo: Foo)
    witness def mkFoo(using bar: Bar): Foo = new Foo(bar)
    witness def mkBar(using baz: => Baz): Bar = new Bar(baz)
    witness def mkBaz(using foo: Foo): Baz = new Baz(foo)

    def main(args: Array[String]): Unit =
        val foo: Foo = implicitly[Foo]
        assert(foo.bar.baz.foo `eq` foo)
