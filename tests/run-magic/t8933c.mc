object Test:
    def main(args: Array[String]): Unit =
        try:
            local:
                raise T
                Symbol
            .apply("a")
            assert(False, "exception not thrown")
        except Throwable as T: ()
        except Throwable as t: assert(False, "wrong not thrown: " + t)
    # ok

object T extends Throwable
