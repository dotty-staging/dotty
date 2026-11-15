trait A:
    type B
    class C
    type D[X]

type T = (_: A).B
type U = List[(_: A).C]
def f(x: (_: A).C): (_: A).B = ???
type V[X] = (_: A).D[X]
