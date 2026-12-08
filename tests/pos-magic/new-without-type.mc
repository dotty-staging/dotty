#[ `new` with an explicit class type, and without one, in which case the class
 * is taken from the expected type.
]#

class C
class D(x: Int, y: Int):
    def sum = x + y
class E[X](x: X)(y: X)
class P[X, Y](x: X, y: Y)
class F(using n: Int):
    def get = n
class G(x: Int = 1):
    def get = x
trait T:
    def f: Int
abstract class A(val n: Int):
    type M
    def f: Int
object O:
    class Inner(x: Int)

type DAlias = D

object Explicit:
    val c = new C
    val d = new D(1, 2)
    val e1 = new E[Int](1)(2)
    val e2 = new E(1)(2)
    val i = new O.Inner(1)
    val t = new T:
        def f = 1
    val a = new A(1):
        def f = n

object Inferred:
    val c: C = new
    val d1: D = new(1, 2)
    val d2: D = new(y = 2, x = 1)
    val d3: D = new(
        1,
        2)
    val d4: DAlias = new(1, 2)
    val e: E[Int] = new(1)(2)
    val i: O.Inner = new(1)
    val t: T = new:
        def f = 1
    val a: A = new(1):
        def f = n
    val ar: {_: A with type M = Int} = new(1):
        def f = n

    # `| Null` is dropped from the expected type, and a final class can be
    # instantiated, as long as no subclass is defined
    val dn: D | Null = new(1, 2)
    val s: String = new("abc")

    # a type parameter bounded by a class is instantiated to that class
    def bounded[X <: D](x: X): X = x
    val d0 = bounded(new(1, 2))

    # wildcard arguments of the expected type are inferred from the
    # constructor arguments
    val ew: E[?] = new(1)(2)
    val eb: E[? <: AnyVal] = new(1)(2)
    val el: E[? >: String] = new("a")("b")
    val pw: P[Int, ?] = new(1, "x")
    val ewn: E[?] | Null = new(1)(2)
    def takeE[X](e: E[X]): E[X] = e
    val ei = takeE(new(1)(2))

    witness val num: Int = 42
    val f: F = new
    val g1: G = new
    val g2: G = new()

    # `new` at the end of a line ends the statement
    def mkC(): C =
        val x: C = new
        x

    # the expected type comes from a parameter, a result type, an element type,
    # a branch of a conditional or a variable
    def take(d: D) = d
    val d5 = take(new(1, 2))
    def mk(): D = new(1, 2)
    val ds: List[D] = List(new(1, 2), new(3, 4))
    val d6: D = if d1.sum > 0: new(1, 2) else: new(3, 4)
    def assign(): Int =
        var v: D := new(1, 1)
        v := new(2, 2)
        v.sum
