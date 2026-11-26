object Test:
    def main(args: Array[String]): Unit =
        mixedList = List(1, (1, 2), 4, (3, 1), (5, 4), 6)
        val `as` = [a for case (a, b) in mixedList]
        println(`as`.mkString(", "))
