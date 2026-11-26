object O:
    trait T:
        private val c: Int = 42
        def f = (x: Int) => c

object Test:
    def main(args: Array[String]): Unit =
        assert:
            new O.T:
                pass
            .f(0) == 42
