#> using options -language:experimental.specializedTraits

inline def myMethod1 =
    new A[Int]():
        pass

inline def myMethod2 = myMethod1
inline def myMethod3 = myMethod2

@main def Test =
    v = myMethod3
    v.foo()
