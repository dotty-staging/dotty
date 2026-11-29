#> using options -language:experimental.specializedTraits

inline trait T2[B: Specialized]:
    def foo(x: T1[B]) = "bungle"
