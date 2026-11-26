# scalajs: --compliant-semantics

object Test extends App:
    println(test1)
    println(test2)
    println(test3)
    println(test4)
    println(test5)
    try: println(test6)
    except Throwable: println("OK")
    println(test7)
    try: println(test8)
    except Throwable: println("OK")
    println(test9)
    println(test10)
    portablePrintln(test11)
    println(test12)
    def portablePrintln(x: Any): Unit = println(if (x == ()): "()" else: x)

    def test1 =
        var x := 1
        try: x := 2
        except NullPointerException: x := 3
        except Throwable: x := 4
        x

    def test2 =
        var x := 1
        try:
            x := 2
            try: x := 21
            except Throwable: x := 22
            x := 23
        except NullPointerException: x := 3
        except Throwable: x := 4
        x

    def test3 =
        var x := 1
        try:
            try: x := 2
            except Throwable: x := 4
        except NullPointerException: x := 3
        except Throwable: x := 4
        x

    def test4 =
        var x := 1
        try: x := 2
        except NullPointerException: x := 3
        except Throwable: x := 4
        try: x := 5
        except NullPointerException: x := 6
        x

    def test5 =
        var x := 1
        try: x := 2
        except NullPointerException:
            try: x := 3
            except Throwable as f: raise f
        except Throwable:
            x := 4
            try: x := 41
            except Exception: x := 42
            x := 43
        x

    def test6: Int =
        var x := 1
        try:
            x := 2
            (None: String).toString
        except NullPointerException as e: raise e
        except Throwable:
            x := 3
            return 1000
        finally:
            x := 4
            println(x)
        x

    def test7 =
        var x := 1
        try: x := 2
        finally:
            try: x := 4
            except Throwable: x := 5
        x

    def test8 =
        var x := 1
        try: raise new NullPointerException
        except Throwable as e: raise e
        x

    def test9 =
        try:
            match "":
            case (s: String): 10
        except Throwable: 20

    var x10 := 1

    def test10: Int =
        try: 1
        except Throwable as _ex_ :
            match _ex_ :
            case e if (x10 == 1): 1
            case _: raise

    def test11: Unit =
        try: ()
        except Throwable as e: ()

    class E1 extends Exception
    class E2 extends Exception
    class E3 extends Exception

    def test12_impl(op: => Int) =
        try: op
        except E1 as e: 2
        except E2 as e: 3
        except E3 as e: 4

    def test12 =
        test12_impl(1) + test12_impl(raise new E1) + test12_impl(raise new E2) + test12_impl(raise new E3)
