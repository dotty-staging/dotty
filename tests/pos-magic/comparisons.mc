val x = 1
val y = 2
val z = 3
val xs: List[Int] = [1, 2, 3]
val o: Option[Int] = None
extension (x: Int):
    def =:=(y: Int) = x == y

val a = x < y
val b = x < y <= z
val c = x == y and not y != z
val d = x in xs
val e = x not in xs
val f = o is not None
val g = x + y == z * x
val h = x =:= y
