#> using options -language:experimental.inlineTraits
inline trait A:
    def foo: Unit = raise Exception("I should not be run!")

class B extends A:
    override def foo: Unit = ()

@main def Test =
    b = B()
    b.foo
