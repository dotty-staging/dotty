#[ `new` without a class type creates an instance of the class of the expected
 * type, not of some other class.
]#

open class Point(val x: Int, val y: Int):
    override def toString = s"Point({x}, {y})"

class Point3(x: Int, y: Int, val z: Int) extends Point(x, y):
    override def toString = s"Point3({x}, {y}, {z})"

class Counter(start: Int = 10):
    var count: Int := start
    def next(): Int =
        count := count + 1
        count

class Config(using val verbose: Boolean)

trait Greeter:
    def greet(name: String): String

open class Box[X](val elem: X)

abstract class Named(val name: String):
    def greeting: String

object Test:
    def origin(): Point = new(0, 0)
    def describe(p: Point): String = s"{p} at {p.x + p.y}"

    def main(args: Array[String]): Unit =
        val p: Point = new(1, 2)
        println(p)
        val q: Point3 = new(1, 2, 3)
        println(q)
        println(origin())
        println(describe(new(3, 4)))

        val c1: Counter = new
        val c2: Counter = new(0)
        c1.next()
        c2.next()
        println(s"{c1.count} {c2.count}")

        witness val verbose: Boolean = True
        val cfg: Config = new
        println(cfg.verbose)

        val g: Greeter = new:
            def greet(name: String) = s"Hello, {name}"
        println(g.greet("Magic"))

        val n: Named = new("Ada"):
            def greeting = s"Hi, {name}"
        println(n.greeting)

        val s: String = new("final")
        println(s)

        val pn: Point | Null = new(7, 8)
        println(pn)

        val b: Box[String] = new("boxed")
        println(b.elem)

        val bw: Box[?] = new(42)
        println(bw.elem)

        val bs: Box[? <: AnyVal] = new(1.5)
        println(bs.elem)

        val bn: Box[?] = new("anon"):
            override def toString = s"Box({elem})"
        println(bn)

        val ps: List[Point] = List(new(1, 1), new(2, 2))
        println(ps)

        var cur: Point := new(5, 5)
        cur := new(6, 6)
        println(cur)

        val a: Point = new(1, 2)
        val b2: Point = new(1, 2)
        println(a is b2)
