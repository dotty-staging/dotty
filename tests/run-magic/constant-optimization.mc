object Test extends App:
    def testBothReachable(): Unit =
        i = util.Random.nextInt()
        x = if (i % 2 == 0): None else: "good"
        y = if (x == None): "good" else: x + ""
        println(s"testBothReachable: {y}")

    def testOneReachable(): Unit =
        i = 1
        x = if (i != 1): None else: "good"
        y = if (x == None): "good" else: x + ""
        println(s"testOneReachable: {y}")

    def testAllReachable(): Unit =
        i = util.Random.nextInt()

        y =
            match (i % 2):
            case 0: "good"
            case 1: "good"
            case _: "good"

        println(s"testAllReachable: {y}")

    def testOneUnreachable(): Unit =
        i = util.Random.nextInt()
        x = if (i % 2 == 0): 1 else: 2

        y =
            match x:
            case 0: "good"
            case 1: "good"
            case _: "good"

        println(s"testOneUnreachable: {y}")

    def testDefaultUnreachable(): Unit =
        i = util.Random.nextInt()
        x = if (i % 2 == 0): 1 else: 2

        y =
            match x:
            case 1: "good"
            case 2: "good"
            case _: "good"

        println(s"testDefaultUnreachable: {y}")

    testBothReachable()
    testOneReachable()
    testAllReachable()
    testOneUnreachable()
    testDefaultUnreachable()
