class A:
    type M

val x0: A = new A
val x1: A = new A()
val x2: A = new
val x3: A = new()

class B[T](x: T)
type C = B[Int]
val y0: B[Int] = new B[Int](1)
val y1: B[Int] = new (1)
val y2: C = new C(1)
val y3: C = new (1)
val y4: B[Int] = new B(1)

abstract class D
val z0: D = new D:
    pass

val xx2: {_: A with type M = Int} = new:  # ok
    pass

