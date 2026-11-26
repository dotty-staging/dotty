object Test:
    def main(args: Array[String]): Unit =
        t = new Test
        t.inner.foo()

class Test:
    class Inner:
        def foo(): Unit =
            println(bar)
            bar := False
            println(bar)

    val inner = new Inner
    private var bar := True
