object Test extends App:
    def testTakeWhile =
        numbers = Iterator.range(0, 50)

        zeroTo9 =
            numbers.takeWhile: x =>
                println("p(" + x + ")")
                x < 10

        zeroTo9.foreach(println)

        zeroTo1 =
            Iterator.range(0, 20).takeWhile: x =>
                println("p(" + x + ")")
                x < 2

        println(zeroTo1.hasNext)
        println(zeroTo1.hasNext)
        println(zeroTo1.next())
        println(zeroTo1.hasNext)
        println(zeroTo1.next())
        println(zeroTo1.hasNext)
        println(zeroTo1.hasNext)

    def testFilter =
        predicate =
            (x: Int) =>
                println("p(" + x + ")")
                x % 2 == 0

        evens = Iterator.range(0, 10).filter(predicate)
        println(evens.hasNext)
        println(evens.hasNext)
        println(evens.next())
        evens.foreach(println)

    testTakeWhile
    testFilter
