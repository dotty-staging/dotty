#[ Errors for `new` without a class type that the typer reports. The class
 * cannot be taken from the expected type, because there is none, because it is
 * not a class type, because its class cannot be instantiated, or because it is
 * final and the `new` defines a subclass.
 * `new-without-type.mc` has the errors that are reported after typing.
]#

class Pair(x: Int, y: Int)
class Box[X](val elem: X)

object Test:
    val a = new(1, 2)  # error
    val b = (new(1, 2)).toString  # error
    val c = new:  # error
        def f = 1
    def take[X](x: X) = x
    val d = take(new(1, 2))  # error
    val e: Pair | Box[Int] = new(1, 2)  # error
    val f: String = new:  # error
        pass
    val g: String = new("abc"):  # error
        pass
    val h: Int = new(1)  # error
    val i: Boolean = new  # error
    val j: Any = new(1)  # error
    val k: AnyVal = new(1)  # error

    # a wildcard argument is inferred from the constructor arguments, which
    # must conform to its bounds
    val l: Box[? <: String] = new(1)  # error
