class X

object X:
    extension (x: List[X]) def isNull = x.head == None

@main def Test =
    assert(List(None: X).isNull)
    assert(List((None: X)).isNull)
