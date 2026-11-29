from scala.annotation import threadUnsafe

class LazyNotNullable:
    private val a = ord("A")  # not nullable type
    @threadUnsafe lazy val l0 = a
    private val b = new VCInt(ord("B"))  # not nullable type
    @threadUnsafe lazy val l1 = b
    private val c = new VCString("C")  # should be nullable but is not??
    @threadUnsafe lazy val l2 = c
    @threadUnsafe private lazy val d = "D"  # not nullable because lazy
    @threadUnsafe lazy val l3 = d
    private val f = "F"  # not nullable because used in mutiple @threadUnsafe lazy vals
    @threadUnsafe lazy val l5 = f
    @threadUnsafe lazy val l6 = f
    private val g = "G"  # not nullable because used outside a @threadUnsafe lazy val initializer
    def foo = g
    @threadUnsafe lazy val l7 = g
    private val h = "H"  # not nullable because field and @threadUnsafe lazy val not defined in the same class

    class Inner:
        @threadUnsafe lazy val l8 = h
