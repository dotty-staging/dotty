class A:
    type M

val x: A = new

val x1: {_: A with type M = Int} = new  # error

val x2: {_: A with type M = Int} = new:  # ok
    pass

val x3: {_: A with type M = Int} = new () # error

class B(x: Int)
val y: B = new(2)

val y2: B = new(2):
    pass

abstract class C:
    def f(): Int

val z: C = new:    # ok
    def f() = 1

