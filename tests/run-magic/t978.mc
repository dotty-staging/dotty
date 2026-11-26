class Foo(val n: Int):
    override def hashCode = n % 2  # pretty bad hash

    override def equals(other: Any): Boolean =
        match other:
        case (f: Foo): f.n == n
        case _: False

    override def toString = "" + n

object Test extends App:
    val set = new collection.mutable.HashSet[Foo]
    #  val set = new collection.jcl.HashSet[Foo]

    val max = 200
    for x in 1 `to` max: set += new Foo(x)
    testRemove(2)
    testExists(2)

    def testRemove(m: Int): Unit =
        for x in 1 `to` max:
            if x % m == 0:
                f = new Foo(x)
                set -= f
                assert(not (set `contains` f))
                testExists(m)

    def testExists(m: Int): Unit =
        for x in 1 `to` max:
            if x % m == 1:
                f = new Foo(x)
                assert(set `contains` f, "For element: " + f + " set: " + set)
