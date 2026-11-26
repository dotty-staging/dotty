object Test:
    def f1 =
        match None:
        case (x: AnyRef): 1
        case _: -1

    def f2(x: Any) =
        match x:
        case 52: 1
        case None: -1
        case _: 0

    def f3(x: AnyRef) =
        match x:
        case (x: String): 1
        case List(_): 0
        case None: -1
        case _: -2

    def main(args: Array[String]): Unit =
        println(f1)
        println(f2(None))
        println(f3(None))
