class LazyNotNullable:
    private val a = ord("A")  # not nullable type
    lazy val l0 = a
    private val b = new VCInt(ord("B"))  # not nullable type
    lazy val l1 = b
    private val c = new VCString("C")  # should be nullable but is not??
    lazy val l2 = c
    private lazy val d = "D"  # not nullable because lazy
    lazy val l3 = d
    private val f = "F"  # not nullable because used in mutiple lazy vals
    lazy val l5 = f
    lazy val l6 = f
    private val g = "G"  # not nullable because used outside a lazy val initializer
    def foo = g
    lazy val l7 = g
    private val h = "H"  # not nullable because field and lazy val not defined in the same class

    class Inner:
        lazy val l8 = h
