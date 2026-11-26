from .collection.immutable import HashMap

object Test:
    def main(args: Array[String]): Unit =
        resolveDefault()
        resolveFirst()
        resolveSecond()
        resolveMany()

    def resolveDefault(): Unit =
        a = HashMap((1, "1"))
        b = HashMap((1, "2"))
        r = a.merged(b)(None)
        println(r)
        println(r(1))

    def resolveFirst(): Unit =
        a = HashMap((1, "1"))
        b = HashMap((1, "2"))

        def collision(a: (Int, String), b: (Int, String)) =
            println(a)
            a

        r = a.merged(b)(collision)
        println(r)
        println(r(1))

    def resolveSecond(): Unit =
        a = HashMap((1, "1"))
        b = HashMap((1, "2"))

        def collision(a: (Int, String), b: (Int, String)) =
            println(b)
            b

        r = a.merged(b)(collision)
        println(r)
        println(r(1))

    def resolveMany(): Unit =
        a = HashMap(*((0 `until` 100) `zip` (0 `until` 100)))
        b = HashMap(*((0 `until` 100) `zip` (100 `until` 200)))
        def collision(a: (Int, Int), b: (Int, Int)) = (a._1, a._2 + b._2)
        r = a.merged(b)(collision)
        for (k, v) in r: assert(v == 100 + 2 * k, (k, v))
