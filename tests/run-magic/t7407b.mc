object Test:
    def main(args: Array[String]): Unit =
        println(foo(True))
        println(foo(False))

    def foo(b: Boolean): String =
        try: if (b): return "Hello" else: "abc"
        finally:
            match 10:
            case x: ()
