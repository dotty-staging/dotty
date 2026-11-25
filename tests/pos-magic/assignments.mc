class Y:
    var z: Int := 0
class A:
    var b: Int := 0

def f() =
    var x: Int := 0
    val y = Y()
    val a = A()
    x += 1
    y.z *= 2
    x := 2
    a.b := 3
