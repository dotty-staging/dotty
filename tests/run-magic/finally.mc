object Test extends App:
    # test that finally is not covered by any exception handlers.
    def throwCatchFinally: Unit =
        try: bar
        except Throwable as e: println(e)

    # test that finally is not covered by any exception handlers.
    def bar: Unit =
        try: println("hi")
        except Throwable as e: println("SHOULD NOT GET HERE")
        finally:
            println("In Finally")
            raise new RuntimeException("ouch")

    # return in catch (finally is executed)
    def retCatch: Unit =
        try: raise new Exception
        except Throwable as e:
            println(e)
            return
        finally: println("in finally")

    # throw in catch (finally is executed, exception propagated)
    def throwCatch: Unit =
        try: raise new Exception
        except Throwable as e:
            println(e)
            raise e
        finally: println("in finally")

    # return inside body (finally is executed)
    def retBody: Unit =
        try: return
        except Throwable as e:
            println(e)
            raise e
        finally: println("in finally")

    # throw inside body (finally and catch are executed)
    def throwBody: Unit =
        try: raise new Exception
        except Throwable as e: println(e)
        finally: println("in finally")

    # return inside finally (each finally is executed once)
    def retFinally: Unit =
        try:
            try: println("body")
            finally:
                println("in finally 1")
                return
        finally: println("in finally 2")

    # throw inside finally (finally is executed once, exception is propagated)
    def throwFinally: Unit =
        try:
            try: println("body")
            finally:
                println("in finally")
                raise new Exception
        except Throwable as e: println(e)

    # nested finallies with return value
    def nestedFinalies: Int =
        try:
            try: return 10
            finally:
                try: ()
                except Throwable: ()
                println("in finally 1")
        finally: println("in finally 2")

    def test[A](m: => A, name: String): Unit =
        println("Running %s".format(name))
        try: m
        except Throwable as e: println("COUGHT: " + e)
        println("-" * 40)

    test(throwCatchFinally, "throwCatchFinally")
    test(retCatch, "retCatch")
    test(throwCatch, "throwCatch")
    test(retBody, "retBody")
    test(throwBody, "throwBody")
    test(retFinally, "retFinally")
    test(throwFinally, "throwFinally")
    test(nestedFinalies, "nestedFinalies")
