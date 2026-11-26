# SI-7407
object Test:
    def main(args: Array[String]): Unit = println(foo)

    def foo: String =
        try: return "Hello"
        finally:
            match 10:
            case x: ()
