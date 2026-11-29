#> using options -language:experimental.specializedTraits
@main def Test =
    b = package1.B()
    c = package1.C()
    assert(b.foo(10) == "Package 1!")
    assert(c.foo("Hello World") == "Package 1!")

    d =
        new package1.Outer.Inner.A[Int]():
            pass

    assert(d.bar == "package1$Outer$Inner$$A$impl$scala$Int")
