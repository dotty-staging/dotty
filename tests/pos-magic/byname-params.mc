#> using options -Ystop-after:typer
# Does not work with capture checking yet.
# By name parameters in closures are currently not supported in Scala.
type T = (x: => Int) => Int
type U = (=> Int) => Int
val f = (x: => Int) => x
val g = (x: Int, y: => Int) => x
val h = (x: -> Int) => x
val i = (x: Int, erased y: Int) => x
val i2: (x: Int, erased y: Int) => Int = (_, erased _) => 1
val j = (_: Int) => 1
val k = [A <: Int] => (x: A) => x

def erased(x: Int) = x
val l = (erased(1)) + 1
val m = (erased, 2)
