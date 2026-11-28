#> using options -language:experimental.specializedTraits
#> using scala 3.9.0-RC1-bin-SNAPSHOT-nonbootstrapped

from .math.Numeric.Implicits import infixNumericOps
from .math.Ordering.Implicits import infixOrderingOps

inline trait Foo[T: (Specialized, Numeric)]:
    inline def foo[S: Specialized](inline x: Int, inline y: Int, inline w: T, inline z: S): S =
        inline if x < y: z
        else:
            println(w)
            foo(x - 1, y, w - summon[Numeric[T]].one, z)

@main def Test =
    x =
        new Foo[Short]:
            pass

    println(x.foo(10, 6, 5, "Lift Off!"))
