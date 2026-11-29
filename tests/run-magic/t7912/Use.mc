object Test:
    def foo: Int =
        match (A: Any):
        case 0: 0

    def main(args: Array[String]): Unit =
        try:
            foo
            sys.error("no exception")
        except MatchError as me: assert(me.getMessage == "an instance of class A$", me.getMessage)
        except Throwable as ex: sys.error("not a match error: " + ex.getClass)
