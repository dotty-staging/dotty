#> using options -preview

object a:
    object b:
        class Foo:
            println("Foo was created")

        def foo() = Foo()
    end b

    def test =
        bb = b
        bb.foo()
        new bb.Foo
end a

@main def Test =
    a.test
    val ab: {a.b} = a.b
    ab.foo()
    new ab.Foo
