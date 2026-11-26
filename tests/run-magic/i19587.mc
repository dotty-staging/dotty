case class Foo(bar: String, baz: Int)

object Foo:
    def withDefaults(bar: String = "", baz: Int = 42) = Foo(bar, baz)

object Test1:
    from Foo export withDefaults

object Test2:
    from Foo export withDefaults as fooWithDefaults

class Bar:
    #[infix]# def bar(other: Bar) = 42

object Baz:
    val b = Bar()
    from b export bar
    from b export bar as baz

@main def Test =
    # this works
    assert(Test1.withDefaults("test1") == Foo("test1", 42))
    # this doesn't work
    assert(Test2.fooWithDefaults("test2") == Foo("test2", 42))
    b = Bar()
    println(b `bar` Bar())
    println(Baz `bar` Bar())
    println(Baz `baz` Bar())
