object Test:
    val a: Array[Long] = Array((1: Long))

    def test(x: Any) =
        match x:
        case Array(i: Long): println("Success!")
        case _: println("Failure!")

    def main(args: Array[String]): Unit = test(a)
