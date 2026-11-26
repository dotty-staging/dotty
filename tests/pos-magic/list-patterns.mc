def onAny(x: Any) = match x:
    case [a, *rest]: rest
    case _: Nil

def onList(xs: List[Int]): Seq[Int] = match xs:
    case [a, *rest]: rest
    case _: Nil

def nested(xs: List[List[Int]]) = match xs:
    case [[a, b], *_]: a + b
    case _: 0
