object TestExpressions:
    def patmatchScrut: Unit =
        lazy val z1: Option[String] =
            println("forced <z1>")
            Some("lazy z1")

        res =
            match z1:
            case Some(msg): msg
            case `None`: "failed"

        print("lazy val in scrutinee: ")
        if (res == "lazy z1"): println("ok") else: println("failed")

    def patmatchCase: Unit =
        val t: Option[String] = Some("test")

        res =
            match t:
            case Some(msg):
                lazy val z1 =
                    println("forced <z1>")
                    "lazy z1"

                z1
            case `None`: "failed"

        print("lazy val in case: ")
        if (res == "lazy z1"): println("ok") else: println("failed")

    def patmatchPat: Unit =
        lazy val Z1 =
            println("forced <z1>")
            "lazy Z1"

        print("lazy val in case: ")
        val t: Option[String] = Some("lazy Z1")
        match t:
        case Some(Z1): println("ok")
        case `None`: println("failed")

    def ifcond: Unit =
        lazy val z1 =
            println("forced <z1>")
            "lazy z1"

        print("lazy val in if condition: ")
        if (z1 == "lazy z1"): println("ok") else: println("failed")

    lazy val LazyField =
        println("forced LazyField")
        "LazyField"

    def testPatMatchField: Unit =
        print("lazy val in pattern: ")
        val t: Option[String] = Some("LazyField")
        match t:
        case Some(LazyField): println("ok")
        case `None`: println("failed")

    lazy val (x, y) =
        (local:
            print("x")
            "x"
        , local:
            print("y")
            "y"
        )

    def testPatLazyVal: Unit =
        println("lazy val with patterns:")
        print("x and y: ")
        println("(" + x + ", " + y + ")")
        lazy val (x1, y1) =
            (local:
                print("x1")
                "x1"
            , local:
                print("y1")
                "y1"
            )
        print("x1 and y1: ")
        println("(" + x1 + ", " + y1 + ")")

    def test: Unit =
        patmatchScrut
        patmatchCase
        patmatchPat
        ifcond
        testPatMatchField
        testPatLazyVal

object Test extends App:
    TestExpressions.test
