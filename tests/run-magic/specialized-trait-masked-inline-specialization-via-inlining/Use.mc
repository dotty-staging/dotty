#> using options -language:experimental.specializedTraits

inline def myMethod0[T: Specialized] =
    new A[T]():
        pass

inline def myMethod1 = myMethod0[Int]
inline def myMethod2 = myMethod1
inline def myMethod3 = myMethod2

@main def Test =
    v = myMethod3
    v.foo()
