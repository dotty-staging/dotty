import collection.Iterator
import Iterator.{single, empty}

def p(x: Int) = x > 0
def q(x: Int) = x % 2 == 0
def f(x: Int) = -x
def g(x: Int, y: Int): List[Int] = List(x, x + y)
def h(x: Int, y: Int, z: Int) = x + y * z



def xs: Iterator[Int] = Iterator(1, 2, 3)
val ys = xs.flatMap: x =>
  if p(x) then
    val y = f(x)
    g(x, y).flatMap: z =>
      if q(z) then
        single(h(x, y, z))
      else
        empty
  else
    empty

val zs =
  for x <- xs
    if p(x)
    y = f(x)
    z <- g(x, y)
    if q(z)
  yield h(x, y, z)

@main def Test =
  println(ys.toList)
  println(zs.toList)
