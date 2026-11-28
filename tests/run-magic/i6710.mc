object Test:
    def main(args: Array[String]): Unit =
        # constant fold will fail for non-bootstrapped Dotty
        assert(not (Float.NaN > 0.0))
        assert(not (Float.NaN < 0.0))
        assert(not (Double.NaN > 0.0))
        assert(not (Double.NaN < 0.0))
        val f: Float = Float.NaN
        val d: Double = Double.NaN
        assert(not (f > (0.0: Float)))
        assert(not (f < (0.0: Float)))
        assert(not (d > 0.0))
        assert(not (d < 0.0))
        # loop forever before the fix
        var x := Double.NaN
        while (x < 10.0):
            x := x + 1
            println(x)
        while (x > 10.0):
            x := x + 1
            println(x)
        while:
            x := x + 1
            println(x)
            x < 10.0
        : ()
        while:
            x := x + 1
            println(x)
            x > 10.0
        : ()
        # tests from https://github.com/scala/scala/pull/5207
        local:
            n = Double.NaN
            def ne(x: Double, y: Double) = x != y

            val fs: List[(Double, Double) => Boolean] =
                List(_ < _, _ <= _, _ > _, _ >= _, _ == _, (x, y) => not ne(x, y))

            vs = List[Double](n, 1, -1, 0)
            for f in fs:
                for v in vs:
                    for (x, y) in List((n, v), (v, n)): assert(not f(x, y))
        local:
            n = Float.NaN
            def ne(x: Float, y: Float) = x != y

            val fs: List[(Float, Float) => Boolean] =
                List(_ < _, _ <= _, _ > _, _ >= _, _ == _, (x, y) => not ne(x, y))

            vs = List[Float](n, 1, -1, 0)
            for f in fs:
                for v in vs:
                    for (x, y) in List((n, v), (v, n)): assert(not f(x, y))
        local:
            def a[T](x: T, y: T) = x == y
            def b[T](x: T, y: T) = x != y
            n = Double.NaN
            (a(n, n) :: a(n, 0) :: a(0, n) :: (not b(n, n)) :: (not b(n, 0)) :: (not b(0, n)) :: Nil).foreach: b =>
                assert(not b)
        local:
            def a[T](x: T, y: T) = x == y
            def b[T](x: T, y: T) = x != y
            n = Float.NaN
            (a(n, n) :: a(n, 0) :: a(0, n) :: (not b(n, n)) :: (not b(n, 0)) :: (not b(0, n)) :: Nil).foreach: b =>
                assert(not b)
