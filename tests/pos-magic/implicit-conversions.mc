from scala.Conversion import into

trait C:
    type T
    val f: T

class D extends C:
    type T = Int
    val f = 42

witness object C2T extends ImplicitConversion:
    def apply(c: C): c.T = c.f

val x: into[Int] = D()
