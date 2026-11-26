from .Function import *

object Test extends App:
    var xyz: (Int, String, Boolean) := compiletime.uninitialized
    xyz := (1, "abc", True)
    Console.println(xyz)
    match xyz:
    case (1, "abc", True): Console.println("OK")
    case _: ???

    def func(x: Int, y: String, z: Double): Unit =
        Console.println("x = " + x + "; y = " + y + "; z = " + z)

    def params = (2, "xxx", 3.14159)  # (*****)
    tupled(func)(params)  # call the function with all the params at once
    func(2, "xxx", 3.14159)  # the same call
    (func).apply(2, "xxx", 3.14159)  # the same call
    # Composing a tuple
    def t = (1, "Hello", False)
    # Decomposing a tuple
    val (i, s, b) = t
    # all the assertions are passed
    assert(i == 1)
    assert(s == "Hello")
    assert(b == False)
