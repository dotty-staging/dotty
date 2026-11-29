#> using options -language:experimental.inlineTraits

@main def Test =
    baz = Baz()
    assert(baz.problem == "Baz")
