#> using options -language:experimental.specializedTraits

@main def Test =
    b = package1.B()
    c = package2.C()
    assert(b.foo(10) == "Package 1!")
    assert(c.foo("Hello World") == "Package 2!")

    d =
        new package1.A[Int]():
            pass

    e =
        new package2.A[Int]():
            pass

    assert(d.bar == "package1$$A$impl$scala$Int")
    assert(e.bar == "package2$$A$impl$scala$Int")
