#> using options -language:experimental.specializedTraits -language:experimental.genericNumberLiterals

inline trait A[T: Specialized, S: Numeric](val x: T)(val y: T)(val z: S)(p: S):
    def getArgs = (x, y, z, p)

inline def foo[P: Specialized](x: P)[Q: (Specialized, Numeric)](y: P, z: Q, p: Q) =
    new A[P, Q](x)(y)(z)(p):
        pass

inline trait B[T: Specialized](val w: T):
    inline def foo[P: Specialized](x: P, z: P)[Q: Specialized](y: Q, f: P) =
        b =
            new B[P](x):
                pass

        c =
            new B[Q](y):
                pass

        c

@main def Test =
    a =
        foo[String]("Good evening")[Long](
            "Good morning",
            (1000000000000000: Long),
            (1000000000000001: Long)
        )

    assert:
        a.getArgs == ("Good evening", "Good morning", (1000000000000000: Long), (1000000000000001: Long))

    b =
        new B[Boolean](True):
            pass

    assert(b.foo[Float](1.1, 2.2)[Short](1, 3.3).w == 1)
