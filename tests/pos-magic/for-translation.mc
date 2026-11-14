from scala.collection import Iterator
from .Iterator import single, empty

def p(x: Int) = x > 0
def q(x: Int) = x % 2 == 0
def f(x: Int) = -x
def g(x: Int, y: Int): List[Int] = List(x, x + y)
def h(x: Int, y: Int, z: Int) = x + y * z



def xs: Iterator[Int] = Iterator(1, 2, 3)
val ys = xs.flatMap: x =>
    if p(x):
        y = f(x)
        g(x, y).flatMap: z =>
            if q(z):
                single(h(x, y, z))
            else: empty
    else: empty

val zs =
    [ h(x, y, z)
    for x in xs
    if p(x)
    for y = f(x)
    for z in g(x, y)
    if q(z)
    ]

@main def Test =
  println(ys.toList)
  println(zs.toList)
