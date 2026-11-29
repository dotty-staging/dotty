#> using options -language:experimental.specializedTraits
@main def Test =
    b = owner.package1.B()
    c = owner.package2.C()
    assert(b.foo(10) == "Package 1!")
    assert(c.foo("Hello World") == "Package 2!")

    d =
        new owner.package1.A[Int]():
            pass

    e =
        new owner.package2.A[Int]():
            pass

    assert(d.bar == "owner$package1$$A$impl$scala$Int")
    assert(e.bar == "owner$package2$$A$impl$scala$Int")
