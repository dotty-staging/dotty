type Decode[S <: String] =
    match S:
    case {"S"}: String
    case {"B"}: Boolean

type Elem[X] <: Any = match X:
    case List[t]: t
    case _: X

def flip: (x: {0} | {1}) =>
    match {x}:
    case {0}: {1}
    case {1}: {0}
= ???

def elem[X](x: X): match X:
    case List[t]: t
    case _: X
=
    val y = x
    ???

val ResultType = 0
def apply(x: Int) = x

self:
    ResultType
