object RichStringTest5 extends RichTest:
    def run: Unit =
        println("\n" + getObjectName + ":")
        println("s1: " + s3.stripMargin("#"))
        println("s2: " + s3.stripMargin("#"))
        println("s3: " + s3.stripMargin("#"))
        println("s4: " + s4.stripMargin("#"))
        println("s5: " + s5.stripMargin("#"))
