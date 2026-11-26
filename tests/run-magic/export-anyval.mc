class Foo(val x: String)

class Bar(val y: Foo) extends AnyVal:
    from y export *
    def foo: String = x
end Bar

@main def Test =
    a = Bar(Foo("Hello from export"))
    println(a.foo)
