class Outer:
    case class Inner()
    val inner: Inner = new Inner
    def checkInstance(o: Outer) = o.inner.isInstanceOf[Inner]

    def checkPattern1(i: Any) =
        match i:
        case (_: Inner): True
        case _: False

    def checkPattern2(i: Any) =
        match i:
        case Inner(): True
        case _: False

    def checkEquals(o: Outer) = o.inner == inner

object Test:
    def main(args: Array[String]) =
        o1 = new Outer
        o2 = new Outer
        assert(o1.checkInstance(o2))  # ok
        assert(not o1.checkPattern1(o2.inner))  # ok under scalac, fails for dotc-compiled code
        assert(not o1.checkPattern2(o2.inner))  # ok under scalac, fails for dotc-compiled code
        assert(not o1.checkEquals(o2))  # ok under scalac, fails for dotc-compiled code
