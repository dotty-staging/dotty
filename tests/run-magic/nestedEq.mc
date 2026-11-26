class Outer:
    case class Inner()
    case class Inner2()
    val inner: Inner = new Inner
    val inner2 = new Inner2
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
        println(o1.inner.hashCode)
        println(o2.inner.hashCode)
        println(o2.inner2.hashCode)
        assert(o1.checkInstance(o2))
        assert(not o1.checkPattern1(o2.inner))
        assert(not o1.checkPattern2(o2.inner))
        assert(not o1.checkEquals(o2))
