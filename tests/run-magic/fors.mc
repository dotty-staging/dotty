#############################################################################
# for-comprehensions (old and new syntax)
#############################################################################

#############################################################################

from .annotation import tailrec

@scala.annotation.experimental object Test extends App:
    val xs = List(1, 2, 3)
    val ys = List(Symbol("a"), Symbol("b"), Symbol("c"))
    def it = 0 `until` 10
    val ar = "abc".toCharArray

    #///////////////// old syntax ///////////////////

    def testOld(): Unit =
        println("\ntestOld")
        # lists
        for x in xs: print(x + " ")
        println()
        for x in xs:
            if x % 2 == 0: print(x + " ")
        println()
        for x in xs:
            if x % 2 == 0: print(x + " ")
        println()
        var n := 0
        for _ in xs: n += 1
        println(n)
        for (x, y) in xs `zip` ys: print(x + " ")
        println()
        for (x, y) as p in xs `zip` ys: print(p._1 + " ")
        println()
        # iterators
        for x in it: print(x + " ")
        println()
        for x in it:
            if x % 2 == 0: print(x + " ")
        println()
        for x in it:
            if x % 2 == 0: print(x + " ")
        println()
        # arrays
        for x in ar: print(x + " ")
        println()
        for x in ar:
            if x.toInt > 97: print(x + " ")
        println()
        for x in ar:
            if x.toInt > 97: print(x + " ")
        println()

    #///////////////// new syntax ///////////////////

    def testNew(): Unit =
        println("\ntestNew")
        # lists
        var n := 0
        for _ in xs: n += 1
        println(n)
        for (x, y) in xs `zip` ys: print(x + " ")
        println()
        for (x, y) as p in xs `zip` ys: print(p._1 + " ")
        println()
        # iterators
        for x in it: print(x + " ")
        println()
        for x in it:
            if x % 2 == 0: print(x + " ")
        println()
        for x in it:
            if x % 2 == 0: print(x + " ")
        println()
        for x in it:
            if x % 2 == 0: print(x + " ")
        println()
        for x in it:
            if x % 2 == 0: print(x + " ")
        println()
        for x in it:
            if x % 2 == 0: print(x + " ")
        println()
        for x in it:
            val y = 2
            if x % y == 0: print(x + " ")
        println()
        for x in it:
            val y = 2
            if x % y == 0: print(x + " ")
        println()
        # arrays
        for x in ar: print(x + " ")
        println()

    #///////////////// filtering with case ///////////////////

    def testFiltering(): Unit =
        println("\ntestFiltering")
        val xs: List[Any] = List((1, 2), "hello", (3, 4), "", "world")
        for case (x: String) in xs: print(s"{x} ")
        println()
        for case (x: String) in xs: print(s"{x} ")
        println()
        for case (x: String) as y in xs: print(s"{y} ")
        println()
        for case (x, y) in xs: print(s"{x}~{y} ")
        println()
        for case (x: String) in xs:
            if x.isEmpty: print("(empty)")
        println()
        for case (x: String) in xs:
            val y = x
            print(s"{y} ")
        println()
        for case (x: String) in xs:
            for case (y, z) in xs: print(s"{x}/{y}~{z} ")
        println()
        for case (x, y) in xs: print(s"{(y, x)} ")
        println()
        for case (x: String) in xs: print(s"{x} ")
        println()
        for case (x: String) in xs: print(s"{x} ")
        println()
        for case (x: String) as y in xs: print(s"{y} ")
        println()
        for case (x, y) in xs: print(s"{x}~{y} ")
        println()
        for case (x: String) in xs:
            if x.isEmpty: print("(empty)")
        println()
        for case (x: String) in xs:
            val y = x
            print(s"{y} ")
        println()
        for case (x: String) in xs:
            for case (y, z) in xs: print(s"{x}/{y}~{z} ")
        println()
        for case (x, y) in xs: print(s"{(y, x)} ")
        println()

    #///////////////// elimination of map ///////////////////

    @tailrec def pair[B](xs: List[Int], ys: List[B], n: Int): List[(Int, B)] =
        if n == 0: xs.zip(ys) else: [(x, y) for (x, y) in pair(xs.map(_ + 1), ys, n - 1)]

    def testTailrec() =
        println("\ntestTailrec")
        println(pair(xs, ys, 3))

    def testGivens(): Unit =
        println("\ntestGivens")
        # bound given that is summoned in subsequent bind
        for a in List(123):
            witness val given_Int: Int = a
            val b = summon[Int]
            println(b)
        # generated given that is summoned in subsequent bind
        for (witness _: Int) in List(456):
            val x = summon[Int]
            println(x)
        # pick the correct given
        for a in List(789):
            witness val given_Int: Int = a
            for (witness _: Int) in List(0):
                val x = summon[Int]
                println(x)

    #//////////////////////////////////////////////////

    testOld()
    testNew()
    testFiltering()
    testTailrec()
    testGivens()
