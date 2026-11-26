class Outer:
    sealed trait Inner
    case class Inner1(foo: Int) extends Inner
    val inner: (_: Outer).Inner = Inner1(0)

    def bar =
        match inner:
        case Inner1(i): i

object Test:
    def main(args: Array[String]): Unit =
        s = (new Outer).bar
        assert(s == 0)
