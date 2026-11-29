#> using options -language:experimental.specializedTraits
def bar(xs: List[Foo[Int]]) = xs.head

@main def Test =
    myList =
        List(new Foo[Int]():
            pass
        , new Foo[Int]():
            pass
        )

    assert(bar(myList).foo == "Foo$impl$scala$Int")
