#> using options -language:experimental.inlineTraits
inline trait A:
    lazy val x =
        raise new Exception
        1

class B extends A

@main def Test: Unit =
    b = B()
