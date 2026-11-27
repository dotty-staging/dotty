object Test:
    def main(args: Array[String]): Unit =
        println("a b")
        println(r"a\sb")
        println(f"a b")
        print("heh  \\s\n        |bi   \\s\n        |".stripMargin)
        print(s"heh   \n         |bi    \n         |".stripMargin)
