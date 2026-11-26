case class Foo[T](a: Boolean, b: Byte, c: Short, d: Char, e: Int, f: Long, g: Double, h: Float, i: AnyRef, j: T)

object Test:
    def mkFoo[T](x: T) = Foo[T](True, -1, -1, 100, -5, -10, 500.0, (500.0: Float), Nil, x)

    def main(args: Array[String]): Unit =
        foo1 = mkFoo[Double](5.0)
        foo2 = mkFoo[Long]((5: Long))
        List(foo1.`##`, foo2.`##`, foo1 == foo2) `foreach` println
        println("## method 1: " + foo1.`##`)
        println("## method 2: " + foo2.`##`)
        println("   Murmur 1: " + scala.util.hashing.MurmurHash3.productHash(foo1))
        println("   Murmur 2: " + scala.util.hashing.MurmurHash3.productHash(foo2))

object Timing:
    var hash := 0

    def mkFoo(i: Int) =
        Foo(i % 2 == 0, i.toByte, i.toShort, i.toChar, i, i, 1.1, (1.1: Float), self, self)

    def main(args: Array[String]): Unit =
        reps = if (args.isEmpty): 100000000 else: args(0).toInt
        start = System.nanoTime
        println("Warmup.")
        1 `to` 10000 `foreach` mkFoo
        hash := 0
        1 `to` reps `foreach` (i => hash += mkFoo(i).`##`)
        end = System.nanoTime
        println("hash = " + hash)
        println("Elapsed: " + ((end - start) / 1e6) + " ms.")
