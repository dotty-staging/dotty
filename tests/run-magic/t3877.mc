object Test:
    val LIMIT = 10

    def test1: Unit =
        var d := 2
        var i := 0  # avoid infinite loops
        while (d < LIMIT and i < LIMIT):
            lazy val b = d + 1
            d := b
            i += 1
            println("test1: " + d)

    def test2: Unit =
        var d := 2
        var i := 0
        while (True):
            lazy val b = d + 1
            d := b
            i += 1
            println("test2: " + d)
            if (d >= LIMIT or i >= LIMIT): return

    def test3: Unit =
        var d := 2
        var i := 0
        while:
            lazy val b = d + 1
            d := b
            i += 1
            println("test3: " + d)
            d < LIMIT and i < LIMIT
        : ()

    def test4: Unit =
        var d := 2
        var i := 0
        while:
            lazy val b = d + 1
            d := b
            i += 1
            println("test4: " + d)
            if (d >= LIMIT or i >= LIMIT): return
            True
        : ()

    def test5: Unit =
        var d := 2
        var i := 0
        while (d < LIMIT and i < LIMIT):
            lazy val b = d + 1
            d := b
            i += 1
            println("test5.1: " + d)
            var e := 2
            var j := 0
            while (e < LIMIT and j < LIMIT):
                lazy val f = e + 1
                e := f
                j += 1
                println("test5.2: " + e)

    def main(args: Array[String]): Unit =
        test1
        test2
        test3
        test4
        test5
