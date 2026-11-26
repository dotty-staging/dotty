object L extends Enumeration:
    val One = Value
    val Two = Value
    val Three = Value

class Foo:
    def foo(xs: List[L.Value]): Unit =
        from scala.util.control.Breaks import `break`, breakable
        println("START for " + xs)
        breakable:
            for x in xs:
                match x:
                case L.One:
                    println("ONE")
                    return
                case L.Two: println("TWO")
                case L.Three:
                    println("THREE")
                    `break`
        println("FINISH")

object Test:
    def main(args: Array[String]): Unit =
        f = new Foo
        l = List(L.Two, L.Two, L.One, L.Three)
        f.foo(l)
