object Test:
    def main(args: Array[String]): Unit =
        array = Array("one", "two", "three")
        val firstTwo: Array[String] = array.slice(0, 2)
        for x in firstTwo: Console.println(x)
