object Test:
    lazy val (a, _, b) =
        (local:
            println("a")
            1
        , local:
            println("c")
            3
        , local:
            println("b")
            2
        )

    def main(args: Array[String]): Unit =
        println(a)
        println(b)
        println(a)
        println(b)
