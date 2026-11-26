#> using options -language:experimental.specializedTraits

object MySpecializedStuff:
    inline trait Foo[T: Specialized]:
        def bar = "Bar"

    def foo =
        new Foo[Int]:
            pass

@main def Test = MySpecializedStuff.foo.bar
