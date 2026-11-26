from .Nat import *
from .compiletime import *
from .compiletime.ops.int import *

enum Nat:
    case Zero
    case Succ[N <: Nat.Refract](n: N)

object Nat:
    type Refract = {Zero} | Succ[?]

inline def toIntTypeLevel[N <: Nat]: Int =
    inline match erasedValue[N]:
    case (_: {Zero}): 0
    case (_: Succ[n]): toIntTypeLevel[n] + 1

inline def toInt[N <: Nat.Refract](inline nat: N): Int =
    inline match nat:
    case (nat: {Zero}): 0
    case (nat: Succ[n]): toInt(nat.n) + 1

inline def toIntUnapply[N <: Nat.Refract](inline nat: N): Int =
    inline match nat:
    case Zero: 0
    case Succ(n): toIntUnapply(n) + 1

inline def toIntTypeTailRec[N <: Nat, Acc <: Int]: Int =
    inline match erasedValue[N]:
    case (_: {Zero}): constValue[Acc]
    case (_: Succ[n]): toIntTypeTailRec[n, S[Acc]]

inline def toIntErased[N <: Nat.Refract](inline nat: N): Int = toIntTypeTailRec[N, {0}]

@main def Test: Unit =
    println("erased value:")
    assert(toIntTypeLevel[Succ[Succ[Succ[{Zero}]]]] == 3)
    println("type test:")
    assert(toInt(Succ(Succ(Succ(Zero)))) == 3)
    println("unapply:")
    assert(toIntUnapply(Succ(Succ(Succ(Zero)))) == 3)
    println("infer erased:")
    assert(toIntErased(Succ(Succ(Succ(Zero)))) == 3)
