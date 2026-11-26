#> using options -language:experimental.specializedTraits
inline trait Trait[T: Specialized]:
    def do_something() = println("Good morning")

inline trait A[T: Specialized]:
    val t =
        new Trait[T]:
            pass

@main def Test =
    b =
        new A[Int]():
            pass

    b.t.do_something()
